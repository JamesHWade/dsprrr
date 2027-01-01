# Tests for MIPROv2 teleprompter

mipro_test_metadata <- function(program) {
  result <- optimization_result(program)
  utils::modifyList(
    result$extensions$miprov2,
    list(
      trial_history = result$trials,
      best_config = result$best_params,
      budget_summary = result$budget,
      stop_reason = result$budget$stop_reason,
      error_count = result$budget$total_errors,
      partial = identical(result$status, "partial")
    )
  )
}

test_that("MIPROv2 can be created with defaults", {
  tp <- MIPROv2()
  expect_s3_class(tp, "dsprrr::MIPROv2")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_equal(tp@auto, "light")
  expect_equal(tp@max_bootstrapped_demos, 4L)
  expect_equal(tp@max_labeled_demos, 4L)
  expect_equal(tp@seed, 9L)
  expect_true(tp@track_stats)
})

test_that("MIPROv2 samples repeated candidates once per trial", {
  local_reset_cache()
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  local_cache_openai_backend(calls)
  chat <- cache_real_chat()
  temps <- numeric()
  send <- chat_structured_parts
  local_mocked_bindings(
    chat_structured_parts = function(chat, ...) {
      temps <<- c(temps, chat$get_model_object()@params$temperature)
      send(chat, ...)
    },
    .package = "dsprrr"
  )
  program <- module(
    signature("question -> answer"),
    config = list(params = list(temperature = 0))
  )
  tp <- MIPROv2(
    metric = metric_exact_match(field = "answer"),
    auto = NULL,
    num_candidates = 7L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 0L,
    trial_temperature = 0.6
  )
  train <- data.frame(question = "Ready?", answer = "ok")

  # Seven trials exceed the six distinct instruction variants.
  result <- compile(program, tp, train, .llm = chat)
  expect_equal(calls$n, 7L)
  expect_equal(temps, rep(0.6, 7L))
  expect_equal(result$config$params$temperature, 0)
  expect_equal(program$config$params$temperature, 0)
  expect_null(chat$get_model_object()@params$temperature)
  compile(program, tp, train, .llm = chat)
  expect_equal(calls$n, 7L)
})

test_that("MIPROv2 validates properties", {
  expect_error(
    MIPROv2(auto = "fast"),
    "auto must be NULL"
  )

  expect_error(
    MIPROv2(num_candidates = 0),
    "positive integer"
  )

  task_model <- new_test_chat()
  expect_identical(MIPROv2(task_model = task_model)@task_model, task_model)
  expect_error(MIPROv2(task_model = function(...) NULL), "ellmer Chat")
  expect_error(MIPROv2(task_model = list(chat = identity)), "ellmer Chat")

  expect_identical(MIPROv2(prompt_model = task_model)@prompt_model, task_model)
  expect_equal(MIPROv2(init_temperature = 0.7)@init_temperature, 0.7)
  expect_true(MIPROv2(propose_instructions = TRUE)@propose_instructions)
  expect_error(MIPROv2(prompt_model = list(chat = identity)), "ellmer Chat")
  expect_error(MIPROv2(propose_instructions = "yes"), "TRUE, FALSE, or NULL")
})

test_that("MIPROv2 generates LLM-grounded instruction candidates with prompt_model and falls back cleanly", {
  local_reset_cache()
  prompts_seen <- character()
  proposal_idx <- 0L

  prompt_chat <- new_test_chat(
    chat = function(prompt, ...) {
      prompts_seen <<- c(prompts_seen, prompt)
      if (grepl("Summarize the following task dataset", prompt)) {
        return(
          "Short arithmetic question answering dataset mapping expressions to numeric strings."
        )
      }
      proposal_idx <<- proposal_idx + 1L
      paste0(
        "Grounded instruction variant ",
        proposal_idx,
        ": compute exact arithmetic."
      )
    }
  )

  task_chat <- new_test_chat(
    chat_structured = function(prompt, ...) {
      if (grepl("Grounded instruction variant", prompt)) {
        list(answer = "4")
      } else {
        list(answer = "0")
      }
    }
  )

  sig <- signature(
    "question -> answer",
    instructions = "Answer math questions."
  )
  mod <- module(sig)
  trainset <- data.frame(
    question = c("2+2", "3+1", "1+3"),
    answer = c("4", "4", "4"),
    stringsAsFactors = FALSE
  )

  tp <- MIPROv2(
    metric = metric_exact_match(field = "answer"),
    prompt_model = prompt_chat,
    init_temperature = 0.9,
    auto = NULL,
    num_candidates = 8L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 1L,
    seed = 42L
  )

  compiled <- compile(mod, tp, trainset, .llm = task_chat)
  meta <- mipro_test_metadata(compiled)

  # 1 dataset summary + 7 proposals (exceeds old static cap of 6!)
  expect_length(meta$instruction_candidates, 8L)
  sources <- vapply(meta$instruction_candidates, `[[`, character(1), "source")
  expect_identical(sources[[1L]], "base")
  expect_true(all(sources[-1L] == "llm"))
  expect_true(any(grepl(
    "Short arithmetic question answering dataset",
    prompts_seen
  )))
  expect_true(any(grepl("Sample demonstrations:", prompts_seen)))
  expect_match(
    compiled$signature@instructions,
    "Grounded instruction variant"
  )
  # Caller prompt_chat was never mutated
  expect_length(prompt_chat$get_turns(), 0L)
  expect_null(prompt_chat$get_model_object()@params$temperature)

  # propose_instructions = TRUE without prompt_model uses .llm
  llm_prompts <- 0L
  shared_chat <- new_test_chat(
    chat = function(prompt, ...) {
      llm_prompts <<- llm_prompts + 1L
      paste0("Shared LLM instruction ", llm_prompts)
    },
    chat_structured = function(...) list(answer = "4")
  )
  tp_shared <- MIPROv2(
    metric = metric_exact_match(field = "answer"),
    propose_instructions = TRUE,
    auto = NULL,
    num_candidates = 5L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 0L,
    seed = 7L
  )
  res_shared <- compile(mod, tp_shared, trainset, .llm = shared_chat)
  expect_gte(llm_prompts, 5L)
  expect_identical(
    mipro_test_metadata(res_shared)$instruction_candidates[[2L]]$source,
    "llm"
  )

  # Failing prompt_model falls back cleanly to static tips with warning
  failing_prompt <- new_test_chat(
    chat = function(...) stop("proposer offline")
  )
  tp_fb <- MIPROv2(
    metric = metric_exact_match(field = "answer"),
    prompt_model = failing_prompt,
    auto = NULL,
    num_candidates = 5L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 0L,
    seed = 7L
  )
  res_fb <- suppressWarnings(compile(mod, tp_fb, trainset, .llm = task_chat))
  expect_identical(
    mipro_test_metadata(res_fb)$instruction_candidates[[2L]]$source,
    "static_fallback"
  )
  suppressWarnings(expect_warning(
    dsprrr:::generate_mipro_instruction_candidates_for_signature(
      signature = sig,
      summary_signature = sig,
      trainset = trainset,
      max_candidates = 2L,
      seed = 7L,
      prompt_chat = failing_prompt
    ),
    class = "dsprrr_mipro_proposal_warning"
  ))
})

test_that("MIPROv2 runs end-to-end with auto=light", {
  skip_on_cran()
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )

  mod <- module(sig)

  trainset <- data.frame(
    question = c(
      "What is 2+2?",
      "What is 3+3?",
      "What is 4+4?",
      "What is 5+5?"
    ),
    answer = c("4", "6", "8", "10")
  )

  # Create a mock LLM that returns predictable results based on input
  call_count <- 0L
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      call_count <<- call_count + 1L
      # Extract the question from the prompt and return matching answer
      if (grepl("2\\+2|2 \\+ 2", prompt)) {
        list(answer = "4")
      } else if (grepl("3\\+3|3 \\+ 3", prompt)) {
        list(answer = "6")
      } else if (grepl("4\\+4|4 \\+ 4", prompt)) {
        list(answer = "8")
      } else if (grepl("5\\+5|5 \\+ 5", prompt)) {
        list(answer = "10")
      } else {
        list(answer = "unknown")
      }
    }
  )

  tp <- MIPROv2(
    metric = metric_exact_match(field = "answer"),
    auto = "light",
    max_bootstrapped_demos = 2L,
    max_labeled_demos = 2L,
    seed = 1L
  )

  compiled <- compile(mod, tp, trainset, valset = trainset, .llm = mock_llm)

  expect_true(compiled$config$compiled)
  expect_equal(compiled$config$teleprompter, "MIPROv2")
  expect_true(length(compiled$demos) > 0)

  optimizer <- mipro_test_metadata(compiled)
  expect_true(length(optimizer$demo_candidates) > 0)
  expect_true(length(optimizer$instruction_candidates) > 0)
  expect_s3_class(optimizer$trial_history, "tbl_df")
  expect_true(any(optimizer$trial_history$eval_type == "full"))
  expect_false(optimizer$budget_summary$stopped)
  expect_null(optimizer$stop_reason)
  expect_equal(optimizer$error_count, 0L)
})

test_that("MIPROv2 logs every trial to the optimizer log_dir", {
  log_dir <- local_private_storage_dir()
  tp <- MIPROv2(
    metric = metric_exact_match(field = "answer"),
    auto = NULL,
    num_candidates = 2L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 1L,
    seed = 1L,
    log_dir = log_dir
  )
  # Two trials never reach a scheduled full evaluation, hence the warning.
  expect_warning(
    compiled <- compile(
      module(signature("question -> answer")),
      tp,
      data.frame(question = "Ready?", answer = "ok"),
      .llm = new_test_chat(chat_structured = function(...) list(answer = "ok"))
    ),
    class = "dsprrr_mipro_fallback_warning"
  )

  logged <- read_trials_jsonl(file.path(log_dir, "trials.jsonl"))
  expect_length(logged, 2L)
  expect_identical(nrow(optimization_result(compiled)$trials), 2L)
})

test_that("MIPROv2 tunes nested predictor instructions as graph components", {
  runner <- list(
    execute = function(code, context = list(), ...) {
      list(success = TRUE, result = NULL)
    },
    policy = function() {
      list(
        backend = "test",
        trust = "test-only",
        sandboxed = TRUE,
        persistent = TRUE
      )
    }
  )
  program <- rlm_module("question -> answer", runner = runner)
  action_demos <- list(list(
    inputs = list(state = "prior action state"),
    output = list(reasoning = "inspect", code = "1 + 1")
  ))
  extract_demos <- list(list(
    inputs = list(state = "prior extract state"),
    output = "prior answer"
  ))
  program$generate_action$demos <- action_demos
  program$extract$demos <- extract_demos
  original_action <- program$generate_action$signature@instructions
  original_extract <- program$extract$signature@instructions
  trainset <- data.frame(question = "What is 2 + 2?", answer = "4")
  evaluated <- list()

  testthat::local_mocked_bindings(
    resolve_mipro_settings = function(...) {
      list(
        trials = 4L,
        minibatch_size = 1L,
        full_eval_every = 1L,
        demo_candidates = 1L,
        instruction_candidates = 2L
      )
    },
    optimizer_eval_program = function(
      compiled,
      budget,
      stage,
      unit_id,
      ...
    ) {
      predictors <- dsprrr:::mipro_named_predictors(
        compiled,
        boundaries = "cross"
      )
      tuned <- vapply(
        predictors,
        function(predictor) {
          grepl(
            "Dataset summary:",
            predictor$signature@instructions,
            fixed = TRUE
          )
        },
        logical(1)
      )
      evaluated[[length(evaluated) + 1L]] <<- tuned
      dsprrr:::record_optimizer_outcome(budget, TRUE, stage)
      dsprrr:::optimizer_budget_count_trial(budget, stage, unit_id)
      dsprrr:::optimizer_budget_complete_unit(budget, unit_id)
      dsprrr:::EvalResult(
        mean_score = mean(tuned),
        std_error = 0,
        n_evaluated = 1L,
        n_errors = 0L
      )
    },
    .package = "dsprrr"
  )

  compiled <- compile(
    program,
    MIPROv2(
      metric = function(...) 1,
      auto = NULL,
      num_candidates = 2L,
      max_bootstrapped_demos = 0L,
      seed = 41L
    ),
    trainset
  )

  expect_length(evaluated, 4L)
  expect_setequal(
    vapply(evaluated, paste, character(1), collapse = "/"),
    c("FALSE/FALSE", "TRUE/FALSE", "FALSE/TRUE", "TRUE/TRUE")
  )
  expect_true(any(vapply(evaluated, all, logical(1))))
  expect_match(
    compiled$generate_action$signature@instructions,
    "Dataset summary:",
    fixed = TRUE
  )
  expect_match(
    compiled$extract$signature@instructions,
    "Dataset summary:",
    fixed = TRUE
  )
  expect_identical(
    program$generate_action$signature@instructions,
    original_action
  )
  expect_identical(program$extract$signature@instructions, original_extract)
  expect_identical(
    compiled$signature@instructions,
    program$signature@instructions
  )
  expect_identical(compiled$generate_action$demos, action_demos)
  expect_identical(compiled$extract$demos, extract_demos)
  expect_identical(
    mipro_test_metadata(compiled)$candidate_scope,
    "predictor_components"
  )
  expect_identical(mipro_test_metadata(compiled)$demo_mode, "preserved")
  expect_identical(mipro_test_metadata(compiled)$effective_labeled_demos, 0L)
  expect_identical(
    mipro_test_metadata(compiled)$effective_bootstrapped_demos,
    0L
  )
})

test_that("MIPROv2 fails explicitly without nested predictor evidence", {
  runner <- list(
    execute = function(code, context = list(), ...) {
      list(success = TRUE, result = NULL)
    },
    policy = function() {
      list(
        backend = "test",
        trust = "test-only",
        sandboxed = TRUE,
        persistent = TRUE
      )
    }
  )
  program <- rlm_module("question -> answer", runner = runner)
  trainset <- data.frame(question = "What is 2 + 2?", answer = "4")

  expect_error(
    compile(
      program,
      MIPROv2(
        metric = function(...) 1,
        max_bootstrapped_demos = 1L
      ),
      trainset
    ),
    class = "dsprrr_mipro_graph_bootstrap_unsupported"
  )
})

test_that("MIPROv2 requires metric for compilation", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )

  mod <- module(sig)
  trainset <- data.frame(question = "test", answer = "test")

  tp <- MIPROv2(metric = NULL)
  expect_error(
    compile(mod, tp, trainset),
    "requires a metric"
  )
})

test_that("MIPROv2 print method works", {
  tp <- MIPROv2(
    metric = function(x, y) 1.0,
    auto = "medium",
    max_bootstrapped_demos = 6L,
    seed = 42L
  )

  expect_invisible(print(tp))
  expect_identical(print(tp), tp)
})

test_that("MIPROv2 validates additional properties", {
  expect_error(MIPROv2(max_bootstrapped_demos = -1L), "non-negative")
  expect_error(MIPROv2(max_labeled_demos = -1L), "non-negative")
  expect_error(MIPROv2(num_threads = 0L), "at least 1")
  expect_error(MIPROv2(seed = c(1, 2)), "single numeric")
  expect_error(MIPROv2(track_stats = c(TRUE, FALSE)), "single logical")
  expect_error(MIPROv2(log_dir = 123), "character string")
})

# Tests for resolve_mipro_settings
test_that("resolve_mipro_settings returns correct light settings", {
  settings <- dsprrr:::resolve_mipro_settings("light", NULL, 100)
  expect_equal(settings$trials, 20L)
  expect_equal(settings$minibatch_size, 5L)
  expect_equal(settings$full_eval_every, 5L)
  expect_equal(settings$demo_candidates, 3L)
  expect_equal(settings$instruction_candidates, 5L)
})

test_that("resolve_mipro_settings returns correct medium settings", {
  settings <- dsprrr:::resolve_mipro_settings("medium", NULL, 100)
  expect_equal(settings$trials, 50L)
  expect_equal(settings$minibatch_size, 10L)
  expect_equal(settings$full_eval_every, 10L)
  expect_equal(settings$demo_candidates, 5L)
  expect_equal(settings$instruction_candidates, 8L)
})

test_that("resolve_mipro_settings returns correct heavy settings", {
  settings <- dsprrr:::resolve_mipro_settings("heavy", NULL, 100)
  expect_equal(settings$trials, 100L)
  expect_equal(settings$minibatch_size, 20L)
  expect_equal(settings$full_eval_every, 20L)
  expect_equal(settings$demo_candidates, 7L)
  expect_equal(settings$instruction_candidates, 12L)
})

test_that("resolve_mipro_settings respects num_candidates override", {
  settings <- dsprrr:::resolve_mipro_settings(NULL, 50, 100)
  expect_equal(settings$trials, 50)
  expect_equal(settings$instruction_candidates, 50)
})

test_that("resolve_mipro_settings caps minibatch_size to n_train", {
  settings <- dsprrr:::resolve_mipro_settings("light", NULL, 3)
  expect_equal(settings$minibatch_size, 3L)
})

# Tests for run_discrete_bo
test_that("run_discrete_bo validates inputs", {
  mock_control <- dsprrr:::optimizer_control()

  expect_error(
    dsprrr:::run_discrete_bo(
      candidates = list(),
      eval_fn = function(c, t, i) NULL,
      control = mock_control,
      max_trials = 5,
      minibatch_size = 2,
      full_eval_every = 2
    ),
    "non-empty list"
  )

  expect_error(
    dsprrr:::run_discrete_bo(
      candidates = list(list(id = "a")),
      eval_fn = "not_a_function",
      control = mock_control,
      max_trials = 5,
      minibatch_size = 2,
      full_eval_every = 2
    ),
    "must be a function"
  )

  expect_error(
    dsprrr:::run_discrete_bo(
      candidates = list(list(id = "a")),
      eval_fn = function(c, t, i) NULL,
      control = mock_control,
      max_trials = 0,
      minibatch_size = 2,
      full_eval_every = 2
    ),
    "positive integer"
  )
})

test_that("run_discrete_bo selects best candidate", {
  # Create mock candidates with different scores
  candidates <- list(
    list(id = "good", demos = list("demo1")),
    list(id = "bad", demos = list("demo2"))
  )

  # Mock eval function that returns higher score for "good" candidate
  mock_eval_fn <- function(candidate, eval_type, trial_idx) {
    score <- if (candidate$id == "good") 0.9 else 0.3
    dsprrr:::EvalResult(
      mean_score = score,
      std_error = 0.05,
      n_evaluated = 1L,
      n_errors = 0L
    )
  }

  mock_control <- dsprrr:::optimizer_control()

  result <- dsprrr:::run_discrete_bo(
    candidates = candidates,
    eval_fn = mock_eval_fn,
    control = mock_control,
    max_trials = 10,
    minibatch_size = 1,
    full_eval_every = 5,
    seed = 42,
    track_stats = TRUE
  )

  expect_equal(result$best_candidate$id, "good")
  expect_s3_class(result$trial_history, "tbl_df")
  expect_true(nrow(result$trial_history) == 10)
})

test_that("run_discrete_bo does not descend past a completed resume cursor", {
  candidates <- list(list(id = "candidate"))
  resume_state <- dsprrr:::discrete_bo_restore_state(NULL, candidates)
  resume_state$next_trial <- 3L
  calls <- integer()

  result <- dsprrr:::run_discrete_bo(
    candidates = candidates,
    eval_fn = function(candidate, eval_type, trial_idx) {
      calls <<- c(calls, trial_idx)
      dsprrr:::EvalResult(mean_score = 1, n_evaluated = 1L)
    },
    control = dsprrr:::optimizer_control(),
    max_trials = 2L,
    minibatch_size = 1L,
    full_eval_every = 2L,
    resume_state = resume_state
  )

  expect_identical(calls, integer())
  expect_identical(result$resume_state$next_trial, 3L)
  expect_identical(result$complete, TRUE)
  expect_identical(result$budget_summary$trials, 0L)
})

test_that("run_discrete_bo respects error limit", {
  candidates <- list(list(id = "test"))

  # Mock eval function that always fails
  failing_eval_fn <- function(candidate, eval_type, trial_idx) {
    stop("Simulated failure")
  }

  mock_control <- dsprrr:::optimizer_control(max_errors = 3L)

  result <- expect_test_warnings(
    dsprrr:::run_discrete_bo(
      candidates = candidates,
      eval_fn = failing_eval_fn,
      control = mock_control,
      max_trials = 10,
      minibatch_size = 1,
      full_eval_every = 5
    ),
    "Evaluation failed for trial"
  )

  expect_null(result$best_candidate)
  expect_equal(nrow(result$trial_history), 3L)
  expect_equal(result$error_count, 3L)
  expect_true(result$budget_summary$stopped)
  expect_s3_class(result$stop_reason, "dsprrr_optimizer_stop_reason")
  expect_identical(result$stop_reason$stage, "discrete_bo_minibatch")
  expect_equal(result$stop_reason$observed, 3L)
})

test_that("run_discrete_bo keeps the best partial candidate at exhaustion", {
  candidates <- list(list(id = "best"))
  eval_fn <- function(candidate, eval_type, trial_idx) {
    if (trial_idx > 1L) {
      stop("later evaluation failed")
    }

    dsprrr:::EvalResult(
      mean_score = 0.8,
      n_evaluated = 1L,
      n_errors = 0L
    )
  }

  result <- expect_test_warnings(
    dsprrr:::run_discrete_bo(
      candidates = candidates,
      eval_fn = eval_fn,
      control = dsprrr:::optimizer_control(max_errors = 2L),
      max_trials = 10L,
      minibatch_size = 1L,
      full_eval_every = 1L
    ),
    "Evaluation failed for trial"
  )

  expect_identical(result$best_candidate$id, "best")
  expect_equal(nrow(result$trial_history), 3L)
  expect_equal(result$error_count, 2L)
  expect_equal(result$budget_summary$attempts, 3L)
  expect_equal(result$budget_summary$successes, 1L)
  expect_equal(result$stop_reason$observed, 2L)
})

test_that("run_discrete_bo counts ordered EvalResult row errors", {
  candidates <- list(list(id = "partial"))
  eval_fn <- function(candidate, eval_type, trial_idx) {
    dsprrr:::EvalResult(
      examples = data.frame(error = c("first", "second")),
      mean_score = 0.6,
      n_evaluated = 0L,
      n_errors = 2L
    )
  }

  result <- dsprrr:::run_discrete_bo(
    candidates = candidates,
    eval_fn = eval_fn,
    control = dsprrr:::optimizer_control(max_errors = 2L),
    max_trials = 10L,
    minibatch_size = 1L,
    full_eval_every = 1L
  )

  expect_identical(result$best_candidate$id, "partial")
  expect_equal(nrow(result$trial_history), 1L)
  expect_equal(result$error_count, 2L)
  expect_true(result$budget_summary$stopped)
  expect_identical(result$stop_reason$condition_class, "simpleError")
})

test_that("run_discrete_bo lets max_errors zero attempt once", {
  calls <- 0L
  result <- expect_test_warnings(
    dsprrr:::run_discrete_bo(
      candidates = list(list(id = "candidate")),
      eval_fn = function(candidate, eval_type, trial_idx) {
        calls <<- calls + 1L
        stop("first failure")
      },
      control = dsprrr:::optimizer_control(max_errors = 0L),
      max_trials = 10L,
      minibatch_size = 1L,
      full_eval_every = 10L
    ),
    "Evaluation failed for trial"
  )

  expect_equal(calls, 1L)
  expect_equal(result$error_count, 1L)
  expect_equal(result$stop_reason$limit, 0L)
  expect_equal(result$stop_reason$observed, 1L)
})

test_that("run_discrete_bo keeps authentication and configuration fatal", {
  run_failure <- function(eval_fn) {
    dsprrr:::run_discrete_bo(
      candidates = list(list(id = "candidate")),
      eval_fn = eval_fn,
      control = dsprrr:::optimizer_control(max_errors = 2L),
      max_trials = 2L,
      minibatch_size = 1L,
      full_eval_every = 1L
    )
  }

  expect_error(
    run_failure(function(...) stop("Unauthorized API key")),
    class = "dsprrr_mipro_auth_error"
  )
  expect_error(
    run_failure(function(...) {
      cli::cli_abort(
        "Invalid optimizer configuration",
        class = "dsprrr_test_config_error"
      )
    }),
    class = "dsprrr_test_config_error"
  )
})

test_that("MIPROv2 propagates a typed budget stop into metadata", {
  budget <- dsprrr:::new_optimizer_budget(
    dsprrr:::optimizer_control(max_errors = 1L)
  )
  dsprrr:::record_optimizer_outcome(
    budget,
    FALSE,
    "discrete_bo_minibatch",
    simpleError("evaluation failed")
  )
  budget_summary <- dsprrr:::optimizer_budget_summary(budget)

  testthat::local_mocked_bindings(
    generate_mipro_demo_candidates = function(...) {
      list(
        candidates = list(list(
          id = "demo",
          demos = list(),
          params = list(id = "demo")
        )),
        state = NULL,
        complete = TRUE,
        budget = budget
      )
    },
    generate_mipro_instruction_candidates = function(...) {
      list(list(
        id = "instruction",
        instructions = "Use the input.",
        params = list(id = "instruction")
      ))
    },
    run_discrete_bo = function(candidates, ...) {
      list(
        best_candidate = candidates[[1L]],
        trial_history = tibble::tibble(),
        candidate_stats = list(),
        budget_summary = budget_summary,
        stop_reason = budget_summary$stop_reason,
        error_count = budget_summary$total_errors
      )
    },
    .package = "dsprrr"
  )

  program <- module(signature("question -> answer"))
  teleprompter <- MIPROv2(metric = function(...) 1)
  compiled <- dsprrr:::compile_mipro(
    teleprompter,
    program,
    data.frame(question = "test", answer = "test")
  )

  metadata <- mipro_test_metadata(compiled)
  expect_identical(metadata$budget_summary, budget_summary)
  expect_identical(metadata$stop_reason, budget_summary$stop_reason)
  expect_equal(metadata$error_count, 1L)
})

test_that("MIPROv2 propagates num_threads into optimizer control", {
  observed_control <- NULL

  testthat::local_mocked_bindings(
    generate_mipro_demo_candidates = function(..., control, budget) {
      observed_control <<- control
      list(
        candidates = list(),
        state = NULL,
        complete = FALSE,
        budget = budget
      )
    },
    .package = "dsprrr"
  )

  program <- module(signature("question -> answer"))
  teleprompter <- MIPROv2(
    metric = function(...) 1,
    num_threads = 3L
  )

  dsprrr:::compile_mipro(
    teleprompter,
    program,
    data.frame(question = "test", answer = "test")
  )

  expect_identical(observed_control@num_threads, 3L)
})

test_that("run_discrete_bo UCB explores untried candidates first", {
  candidates <- list(
    list(id = "a"),
    list(id = "b"),
    list(id = "c")
  )

  visited <- character()

  # Track which candidates are visited
  tracking_eval_fn <- function(candidate, eval_type, trial_idx) {
    visited <<- c(visited, candidate$id)
    dsprrr:::EvalResult(
      mean_score = 0.5,
      std_error = 0.1,
      n_evaluated = 1L,
      n_errors = 0L
    )
  }

  mock_control <- dsprrr:::optimizer_control()

  result <- expect_test_warnings(
    dsprrr:::run_discrete_bo(
      candidates = candidates,
      eval_fn = tracking_eval_fn,
      control = mock_control,
      max_trials = 3,
      minibatch_size = 1,
      full_eval_every = 10,
      seed = 123
    ),
    "No candidate received full evaluation"
  )

  # First 3 trials should visit all candidates (exploration)
  expect_true(all(c("a", "b", "c") %in% visited[1:3]))
})

test_that("scheduled full evaluations validate the strongest minibatch result", {
  candidates <- list(
    list(id = "a"),
    list(id = "b"),
    list(id = "c")
  )
  minibatch_scores <- c(a = 0.9, b = 0.8, c = 0.1)
  full_scores <- c(a = 0.95, b = 0.8, c = 0.1)
  eval_fn <- function(candidate, eval_type, trial_idx) {
    score <- if (eval_type == "full") {
      full_scores[[candidate$id]]
    } else {
      minibatch_scores[[candidate$id]]
    }
    dsprrr:::EvalResult(mean_score = score, n_evaluated = 1L)
  }

  result <- dsprrr:::run_discrete_bo(
    candidates = candidates,
    eval_fn = eval_fn,
    control = dsprrr:::optimizer_control(),
    max_trials = 6L,
    minibatch_size = 1L,
    full_eval_every = 3L,
    seed = 1L
  )

  history <- result$trial_history
  expect_identical(
    history$candidate_id[history$eval_type == "full"],
    c("a", "b")
  )
  expect_identical(result$best_candidate$id, "a")
  expect_equal(result$best_score, 0.95)
})

test_that("full-only schedules continue exploring untried candidates", {
  candidates <- lapply(c("a", "b", "c"), function(id) list(id = id))
  visited <- character()
  result <- dsprrr:::run_discrete_bo(
    candidates = candidates,
    eval_fn = function(candidate, eval_type, trial_idx) {
      visited <<- c(visited, candidate$id)
      dsprrr:::EvalResult(mean_score = 1, n_evaluated = 1L)
    },
    control = dsprrr:::optimizer_control(),
    max_trials = 3L,
    minibatch_size = 1L,
    full_eval_every = 1L,
    seed = 1L
  )

  expect_length(unique(visited), 3L)
  expect_true(all(result$trial_history$eval_type == "full"))
})

test_that("failed full evaluations remain eligible for retry", {
  candidates <- list(list(id = "a"), list(id = "b"))
  full_attempts <- integer()
  result <- expect_test_warnings(
    dsprrr:::run_discrete_bo(
      candidates = candidates,
      eval_fn = function(candidate, eval_type, trial_idx) {
        if (eval_type == "full") {
          full_attempts <<- c(full_attempts, trial_idx)
          if (trial_idx == 2L) {
            stop("transient full-evaluation failure")
          }
        }
        dsprrr:::EvalResult(
          mean_score = if (candidate$id == "a") 0.9 else 0.1,
          n_evaluated = 1L
        )
      },
      control = dsprrr:::optimizer_control(),
      max_trials = 4L,
      minibatch_size = 1L,
      full_eval_every = 2L,
      seed = 1L
    ),
    "Evaluation failed for trial"
  )

  expect_identical(full_attempts, c(2L, 4L))
  expect_true(result$candidate_stats[[1L]]$full_evaluated)
})

test_that("resumed search skips confirmed candidates and retries missing scores", {
  candidates <- list(list(id = "a"), list(id = "b"))
  evaluate <- function(candidate, eval_type, trial_idx) {
    score <- if (trial_idx == 4L) {
      NA_real_
    } else if (candidate$id == "a") {
      1
    } else {
      0.5
    }
    dsprrr:::EvalResult(mean_score = score, n_evaluated = 1L)
  }
  search <- function(max_trials, resume_state = NULL, on_progress = NULL) {
    dsprrr:::run_discrete_bo(
      candidates,
      evaluate,
      dsprrr:::optimizer_control(),
      max_trials = max_trials,
      minibatch_size = 1L,
      full_eval_every = 2L,
      seed = 1L,
      resume_state = resume_state,
      on_progress = on_progress
    )
  }

  # Capture the checkpoint after scoring but before the history append.
  applied <- NULL
  capture <- function(state, ...) {
    active <- state$active_trial
    if (isTRUE(active$result_applied) && active$eval_type == "full") {
      applied <<- state
    }
  }
  completed <- search(2L, on_progress = capture)$resume_state
  expect_true(applied$active_trial$result_applied)
  expect_length(applied$trial_history, 1L)
  uninterrupted <- search(6L)

  for (checkpoint in list(applied, completed)) {
    checkpoint$stats <- lapply(checkpoint$stats, function(stat) {
      stat$full_evaluated <- NULL
      stat$n_scored <- NULL
      stat
    })
    resumed <- search(6L, checkpoint)
    expect_identical(resumed$trial_history, uninterrupted$trial_history)
    expect_identical(resumed$candidate_stats, uninterrupted$candidate_stats)
    expect_identical(
      resumed$trial_history$candidate_id[c(2, 4, 6)],
      c("a", "b", "b")
    )
  }
})

test_that("legacy score history counts only usable scores", {
  scores <- c(1, NA_real_, 0.6, 0.2)
  applied <- NULL
  search <- function(max_trials, resume_state = NULL) {
    dsprrr:::run_discrete_bo(
      candidates = list(list(id = "a")),
      eval_fn = function(candidate, eval_type, trial_idx) {
        dsprrr:::EvalResult(mean_score = scores[[trial_idx]], n_evaluated = 1L)
      },
      control = dsprrr:::optimizer_control(),
      max_trials = max_trials,
      minibatch_size = 1L,
      full_eval_every = 2L,
      track_stats = FALSE,
      resume_state = resume_state,
      on_progress = function(state, ...) {
        active <- state$active_trial
        if (isTRUE(active$result_applied) && active$trial_index == 3L) {
          applied <<- state
        }
      }
    )
  }

  expect_warning(first <- search(3L), class = "dsprrr_mipro_fallback_warning")
  completed <- first$resume_state
  expect_true(applied$active_trial$result_applied)
  for (checkpoint in list(completed, applied)) {
    # In the old format, the NA erased the running mean after trial two.
    checkpoint$stats[[1L]] <- list(
      id = "a",
      count = 3L,
      mean_score = 0.6,
      last_score = 0.6
    )
    stat <- search(4L, checkpoint)$candidate_stats[[1L]]
    expect_equal(stat$mean_score, 0.6)
    expect_identical(stat$n_scored, 3L)
    expect_identical(stat$count, 4L)
  }
})

test_that("MIPRO records the full-evaluation selection outcome", {
  candidates <- list(list(
    id = "candidate",
    params = list(style = "selected")
  ))
  result <- dsprrr:::run_discrete_bo(
    candidates = candidates,
    eval_fn = function(candidate, eval_type, trial_idx) {
      dsprrr:::EvalResult(
        mean_score = if (eval_type == "full") 0.8 else 0.99,
        n_evaluated = 1L,
        n_errors = 0L
      )
    },
    control = dsprrr:::optimizer_control(),
    max_trials = 2L,
    minibatch_size = 1L,
    full_eval_every = 2L
  )

  expect_equal(result$best_score, 0.8)
  expect_identical(result$best_trial, 2L)
  expect_gt(max(result$trial_history$mean_score), result$best_score)

  compiled <- dsprrr:::mipro_finalize_program(
    module(signature("question -> answer")),
    settings = list(auto = "light", trials = 2L, full_eval_every = 2L),
    minibatch_size = 1L,
    demo_candidates = list(),
    instruction_candidates = list(),
    bo_result = result
  )
  optimization <- optimization_result(compiled)
  expect_equal(optimization$best_score, 0.8)
  expect_identical(optimization$best_trial, 2L)
})

test_that("MIPROv2 checkpoints and resumes unfinished LLM instruction proposals cleanly", {
  sig <- signature(
    "question -> answer",
    instructions = "Answer the math question."
  )
  trainset <- data.frame(
    question = c("1+1", "2+2"),
    answer = c("2", "4"),
    stringsAsFactors = FALSE
  )
  metric <- function(pred, expected) {
    as.numeric(identical(pred$answer, expected$answer))
  }

  make_task_chat <- function() {
    ch <- new_test_chat(
      chat_structured = function(prompt, ...) {
        if (grepl("1\\+1", prompt)) list(answer = "2") else list(answer = "4")
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_task_chat()
    })
    ch
  }

  seen_prompts <- character()
  make_prompt_chat <- function() {
    ch <- new_test_chat(
      chat = function(prompt, ...) {
        seen_prompts <<- c(seen_prompts, prompt)
        if (grepl("Summarize the following task dataset", prompt)) {
          "Summary: concise arithmetic addition tasks."
        } else {
          m <- regmatches(
            prompt,
            regexpr("Guidance tip for candidate [0-9]+: [^\n]+", prompt)
          )
          paste("LLM proposal ->", m)
        }
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_prompt_chat()
    })
    ch
  }

  ckpt_dir <- local_private_storage_dir()
  ckpt_path <- file.path(ckpt_dir, "mipro_prop.rds")

  task_chat <- make_task_chat()
  prompt_chat <- make_prompt_chat()
  registry <- list(task_chat = task_chat, prompt_chat = prompt_chat)

  tp <- MIPROv2(
    metric = metric,
    auto = NULL,
    num_candidates = 5L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 1L,
    prompt_model = prompt_chat,
    propose_instructions = TRUE,
    seed = 77L
  )

  # Uninterrupted reference (5 instruction candidates = base + 4 LLM proposals)
  seen_prompts <- character()
  mod_full <- compile(
    module(sig),
    tp,
    trainset,
    .llm = task_chat
  )
  full_meta <- mipro_test_metadata(mod_full)
  full_sources <- vapply(
    full_meta$instruction_candidates,
    `[[`,
    character(1),
    "source"
  )
  expect_identical(full_sources, c("base", "llm", "llm", "llm", "llm"))
  expect_length(seen_prompts, 5L)

  # Cap at 2 provider calls so dataset summary (1) + proposal 1 (1) finish,
  # stopping BEFORE proposals 2..4 (no static tips substituted!).
  seen_prompts <- character()
  mod_partial <- compile(
    module(sig),
    tp,
    trainset,
    .llm = task_chat,
    control = optimizer_control(
      max_provider_calls = 2L,
      checkpoint_path = ckpt_path,
      checkpoint_registry = registry
    )
  )
  expect_identical(length(seen_prompts), 2L)
  expect_match(seen_prompts[[1L]], "Summarize the following task dataset")
  expect_match(seen_prompts[[2L]], "Guidance tip for candidate 1:")

  ckpt_saved <- readRDS(ckpt_path)$progress
  expect_identical(ckpt_saved$phase, "instruction_candidates")
  expect_length(ckpt_saved$search_state$instruction_candidates, 0L)
  expect_true(isTRUE(
    ckpt_saved$search_state$instruction_generation$summary_done
  ))
  expect_identical(
    ckpt_saved$search_state$instruction_generation$next_proposal,
    2L
  )

  # Resume with larger budget: must NOT re-run summary or proposal 1,
  # must run proposals 2..4 and match the uninterrupted instruction candidate space.
  # Seven calls cover the five proposal calls and the first two-row trial.
  expect_warning(
    mod_resumed <- compile(
      module(sig),
      tp,
      trainset,
      .llm = task_chat,
      control = optimizer_control(
        max_provider_calls = 7L,
        checkpoint_path = ckpt_path,
        checkpoint_registry = registry,
        resume = TRUE
      )
    ),
    class = "dsprrr_mipro_fallback_warning"
  )
  expect_identical(length(seen_prompts), 5L)
  expect_match(seen_prompts[[3L]], "Guidance tip for candidate 2:")
  expect_match(seen_prompts[[5L]], "Guidance tip for candidate 4:")

  resumed_meta <- mipro_test_metadata(mod_resumed)
  expect_identical(
    resumed_meta$instruction_candidates,
    full_meta$instruction_candidates
  )
})

test_that("MIPROv2 strips Markdown fences from LLM proposer responses", {
  make_fenced_chat <- function() {
    ch <- new_test_chat(
      chat = function(prompt, ...) {
        if (grepl("Summarize the following task dataset", prompt)) {
          "```markdown\nClean dataset summary.\n```"
        } else {
          "```text\nAnswer with the exact digit.\n```"
        }
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_fenced_chat()
    })
    ch
  }
  prompt_chat <- make_fenced_chat()

  res <- dsprrr:::mipro_prompt_chat_call(
    prompt_chat,
    "Summarize the following task dataset"
  )
  expect_identical(res$status, "ok")
  expect_identical(res$value, "Clean dataset summary.")

  res_prop <- dsprrr:::mipro_prompt_chat_call(
    prompt_chat,
    "Propose instruction"
  )
  expect_identical(res_prop$status, "ok")
  expect_identical(res_prop$value, "Answer with the exact digit.")
})

test_that("MIPROv2 component instruction proposals include predictor-local demonstrations", {
  step1 <- module(
    signature("raw -> normalized", instructions = "Normalize raw text."),
    demos = list(list(
      inputs = list(raw = "  Foo  "),
      output = list(normalized = "foo")
    ))
  )
  step2 <- module(
    signature("normalized -> tag", instructions = "Tag normalized text."),
    demos = list(list(
      inputs = list(normalized = "foo"),
      output = list(tag = "alpha-tag")
    ))
  )
  pipe <- pipeline(step1, step2)
  trainset <- tibble::tibble(raw = c("A", "B"), tag = c("t1", "t2"))

  seen_prompts <- character()
  make_prompt_chat <- function() {
    ch <- new_test_chat(
      chat = function(prompt, ...) {
        seen_prompts <<- c(seen_prompts, prompt)
        if (grepl("Summarize the following task dataset", prompt)) {
          "Two-stage text normalization and tagging."
        } else {
          paste("Improved instruction", length(seen_prompts))
        }
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_prompt_chat()
    })
    ch
  }

  tp <- MIPROv2(
    metric = metric_exact_match(field = "tag"),
    auto = NULL,
    num_candidates = 2L,
    prompt_model = make_prompt_chat(),
    propose_instructions = TRUE,
    seed = 11L
  )

  dsprrr:::generate_mipro_component_instruction_candidates(
    program = pipe,
    trainset = trainset,
    teleprompter = tp,
    max_candidates = 2L
  )

  proposal_prompts <- seen_prompts[grepl(
    "Sample demonstrations:",
    seen_prompts
  )]
  expect_true(any(grepl("Foo", proposal_prompts, fixed = TRUE)))
  expect_true(any(grepl("alpha-tag", proposal_prompts, fixed = TRUE)))
})

test_that("MIPROv2 checkpoint identity detects prompt Chat system_prompt and parameter changes", {
  sig <- signature("x -> y", instructions = "Echo x.")
  trainset <- tibble::tibble(x = c("a", "b"), y = c("a", "b"))
  metric <- function(pred, row) {
    as.numeric(identical(pred$y, row$y))
  }

  make_task_chat <- function() {
    ch <- new_test_chat(
      chat_structured = function(prompt, ...) list(y = "a")
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_task_chat()
    })
    ch
  }

  make_prompt_chat <- function(sys_prompt, temp = 0.7) {
    ch <- new_test_chat(
      system_prompt = sys_prompt,
      chat = function(prompt, ...) {
        if (grepl("Summarize the following task dataset", prompt)) {
          paste("Summary under", sys_prompt)
        } else {
          paste("Instruction under", sys_prompt)
        }
      }
    )
    dsprrr:::ellmer_chat_set_runtime_params(ch, list(temperature = temp))
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_prompt_chat(sys_prompt = sys_prompt, temp = temp)
    })
    ch
  }

  ckpt_dir <- local_private_storage_dir()
  ckpt_path <- file.path(ckpt_dir, "mipro_prompt_cfg.rds")

  task_chat <- make_task_chat()
  p1 <- make_prompt_chat("System A", temp = 0.2)
  p2 <- make_prompt_chat("System B", temp = 0.2)
  p3 <- make_prompt_chat("System A", temp = 0.9)

  tp1 <- MIPROv2(
    metric = metric,
    auto = NULL,
    num_candidates = 2L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 1L,
    prompt_model = p1,
    propose_instructions = TRUE,
    init_temperature = NULL,
    seed = 5L
  )

  compile(
    module(sig),
    tp1,
    trainset,
    .llm = task_chat,
    control = optimizer_control(
      max_provider_calls = 2L,
      checkpoint_path = ckpt_path,
      checkpoint_registry = list(task_chat = task_chat, prompt_chat = p1)
    )
  )

  # Same provider/model/registry ID, different prompt Chat system_prompt -> reject mismatch
  tp2 <- MIPROv2(
    metric = metric,
    auto = NULL,
    num_candidates = 2L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 1L,
    prompt_model = p2,
    propose_instructions = TRUE,
    init_temperature = NULL,
    seed = 5L
  )

  expect_error(
    compile(
      module(sig),
      tp2,
      trainset,
      .llm = task_chat,
      control = optimizer_control(
        checkpoint_path = ckpt_path,
        checkpoint_registry = list(task_chat = task_chat, prompt_chat = p2),
        resume = TRUE
      )
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )

  # Same system_prompt, different temperature with init_temperature = NULL -> reject mismatch
  tp3 <- MIPROv2(
    metric = metric,
    auto = NULL,
    num_candidates = 2L,
    max_bootstrapped_demos = 0L,
    max_labeled_demos = 1L,
    prompt_model = p3,
    propose_instructions = TRUE,
    init_temperature = NULL,
    seed = 5L
  )

  expect_error(
    compile(
      module(sig),
      tp3,
      trainset,
      .llm = task_chat,
      control = optimizer_control(
        checkpoint_path = ckpt_path,
        checkpoint_registry = list(task_chat = task_chat, prompt_chat = p3),
        resume = TRUE
      )
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
})
