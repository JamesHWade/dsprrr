# Tests for SIMBA teleprompter

simba_test_metadata <- function(program) {
  result <- optimization_result(program)
  utils::modifyList(
    result$extensions$simba,
    list(
      best_score = result$best_score,
      budget_summary = result$budget,
      stop_reason = result$budget$stop_reason,
      error_count = result$budget$total_errors,
      partial = identical(result$status, "partial")
    )
  )
}

new_simba_prompt_chat <- function(chat) {
  new_test_chat(chat = chat)
}

test_that("SIMBA can be created with defaults", {
  tp <- SIMBA()
  expect_s3_class(tp, "dsprrr::SIMBA")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_equal(tp@bsize, 32L)
  expect_equal(tp@num_candidates, 6L)
  expect_equal(tp@max_steps, 8L)
  expect_equal(tp@max_demos, 4L)
  expect_null(tp@prompt_model)
  expect_null(tp@variability_temperature)
  expect_equal(tp@seed, 0L)
  expect_null(tp@log_dir)
  expect_equal(tp@patience, 3L)
  expect_null(tp@metric)
})

test_that("SIMBA can be created with custom parameters", {
  metric_fn <- function(pred, exp) as.numeric(pred == exp)
  prompt_model <- new_simba_prompt_chat(function(...) "rule")

  tp <- SIMBA(
    metric = metric_fn,
    metric_threshold = 0.5,
    max_errors = 10L,
    bsize = 8L,
    num_candidates = 3L,
    max_steps = 2L,
    max_demos = 1L,
    prompt_model = prompt_model,
    seed = 42L,
    log_dir = tempdir(),
    patience = 4L
  )

  expect_identical(tp@metric, metric_fn)
  expect_equal(tp@metric_threshold, 0.5)
  expect_equal(tp@max_errors, 10L)
  expect_equal(tp@bsize, 8L)
  expect_equal(tp@num_candidates, 3L)
  expect_equal(tp@max_steps, 2L)
  expect_equal(tp@max_demos, 1L)
  expect_true(identical(tp@prompt_model, prompt_model))
  expect_equal(tp@seed, 42L)
  expect_equal(tp@log_dir, tempdir())
  expect_equal(tp@patience, 4L)
})

test_that("SIMBA validates properties", {
  expect_error(
    SIMBA(bsize = 0L),
    "at least 1"
  )

  expect_error(
    SIMBA(num_candidates = 0L),
    "at least 1"
  )

  expect_error(
    SIMBA(max_steps = 0L),
    "at least 1"
  )

  expect_error(
    SIMBA(max_demos = -1L),
    "non-negative"
  )

  expect_error(
    SIMBA(patience = 0L),
    "positive integer"
  )

  expect_error(
    SIMBA(variability_temperature = Inf),
    "finite non-negative"
  )

  expect_error(
    SIMBA(seed = c(1, 2)),
    "single numeric"
  )

  expect_error(
    SIMBA(log_dir = 123),
    "character string"
  )
})

test_that("SIMBA requires metric for compilation", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c("What is 2+2?", "What is 3+3?"),
    answer = c("4", "6")
  )

  tp <- SIMBA()
  expect_error(
    compile(mod, tp, trainset),
    "requires a metric"
  )
})

test_that("SIMBA compile returns unmodified program for empty trainset", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  empty_trainset <- data.frame(question = character(), answer = character())
  tp <- SIMBA(metric = function(pred, exp) 1.0)

  expect_warning(
    result <- compile(mod, tp, empty_trainset),
    "Empty trainset"
  )
  expect_identical(result, mod)
})

test_that("generate_simba_rule handles Chat objects", {
  prompt_model <- new_simba_prompt_chat(
    function(prompt) "Generated rule from Chat object"
  )

  hard_examples <- data.frame(
    question = "What is 2+2?",
    answer = "4"
  )

  result <- dsprrr:::generate_simba_rule(
    prompt_model,
    hard_examples,
    input_names = "question",
    output_col = "answer"
  )

  expect_equal(result, "Generated rule from Chat object")
})

test_that("SIMBA rejects non-Chat prompt models", {
  expect_error(
    SIMBA(prompt_model = function(prompt) "rule"),
    "NULL or an ellmer Chat R6 object"
  )
  expect_error(
    SIMBA(prompt_model = list(chat = function(prompt) "rule")),
    "NULL or an ellmer Chat R6 object"
  )
  expect_error(
    SIMBA(
      prompt_model = list(
        chat_structured = function(prompt, type) "rule"
      )
    ),
    "NULL or an ellmer Chat R6 object"
  )
})

test_that("generate_simba_rule falls back when prompt_model is NULL", {
  hard_examples <- data.frame(
    question = "What is 2+2?",
    answer = "4"
  )

  result <- dsprrr:::generate_simba_rule(
    NULL,
    hard_examples,
    input_names = "question",
    output_col = "answer"
  )

  expect_match(result, "SIMBA rule:")
})

test_that("generate_simba_rule falls back when its Chat fails", {
  prompt_model <- new_simba_prompt_chat(
    function(prompt) stop("provider unavailable")
  )
  hard_examples <- data.frame(
    question = "What is 2+2?",
    answer = "4"
  )

  expect_warning(
    result <- dsprrr:::generate_simba_rule(
      prompt_model,
      hard_examples,
      input_names = "question",
      output_col = "answer"
    ),
    class = "dsprrr_simba_rule_warning"
  )

  expect_match(result, "SIMBA rule:")
})

test_that("SIMBA compile applies rules and demos when improved", {
  # Track call count to simulate improvement after rule is applied
  call_count <- 0L

  # Mock LLM that returns wrong answers initially, correct after SIMBA_RULE
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      call_count <<- call_count + 1L
      # Check if SIMBA_RULE has been applied by looking at the prompt
      if (grepl("SIMBA_RULE", prompt, fixed = TRUE)) {
        # After rule is applied, return correct answers
        if (grepl("2\\+2", prompt)) {
          return("4")
        } else if (grepl("3\\+3", prompt)) {
          return("6")
        }
      }
      # Before rule, return wrong answer
      "wrong"
    }
  )

  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )

  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c("What is 2+2?", "What is 3+3?"),
    answer = c("4", "6")
  )

  metric_fn <- function(pred, row) {
    if (is.null(pred) || is.null(row$answer)) {
      return(0)
    }
    as.numeric(pred == row$answer)
  }

  prompt_model <- new_simba_prompt_chat(
    function(prompt, ...) "SIMBA_RULE"
  )

  tp <- SIMBA(
    metric = metric_fn,
    bsize = 2L,
    num_candidates = 2L,
    max_steps = 2L,
    max_demos = 2L,
    prompt_model = prompt_model,
    seed = 1L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_true(result$config$compiled)
  expect_equal(result$config$teleprompter, "SIMBA")
  expect_true(grepl("SIMBA_RULE", result$signature@instructions, fixed = TRUE))
  expect_true(length(result$demos) > 0)
  expect_true("SIMBA_RULE" %in% simba_test_metadata(result)$rules)
})

test_that("SIMBA samples independent cached responses within and across steps", {
  local_reset_cache()
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  local_cache_openai_backend(calls, function(n) {
    list(answer = if (n %% 2L == 1L) "yes" else "no")
  })
  chat <- cache_real_chat()
  program <- module(signature("question -> answer"))
  sample_step <- function(step) {
    simba_variability(
      program,
      data.frame(question = "Ready?", answer = "yes"),
      output_col = "answer",
      metric = metric_exact_match(field = "answer"),
      num_candidates = 2L,
      .llm = chat,
      unit_prefix = paste0("simba:step:", step, ":variability")
    )
  }

  first <- sample_step(1L)
  expect_equal(calls$n, 2L)
  expect_equal(first$variability, 0.5)
  expect_equal(first$mean_score, 0.5)
  expect_equal(first$difficulty, 1)
  expect_identical(sample_step(1L), first)
  expect_equal(calls$n, 2L)
  expect_identical(sample_step(2L), first)
  expect_equal(calls$n, 4L)
})

test_that("SIMBA applies variability temperature only while mining hard rows", {
  local_reset_cache()
  temps <- numeric()
  chat <- new_test_chat(chat_structured = function(...) list(answer = "wrong"))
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
  tp <- SIMBA(
    metric = metric_exact_match(field = "answer"),
    num_candidates = 2L,
    max_steps = 1L,
    variability_temperature = 0.8
  )
  result <- compile(
    program,
    tp,
    data.frame(question = "Ready?", answer = "yes"),
    .llm = chat
  )
  expect_equal(temps, c(0, 0.8, 0.8, 0))
  expect_equal(program$config$params$temperature, 0)
  expect_equal(result$config$params$temperature, 0)
  expect_null(chat$get_model_object()@params$temperature)
})

test_that("SIMBA recovers after a plateau and logs only improving steps", {
  eval_calls <- 0L
  minibatches <- list()

  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, ...) {
      eval_calls <<- eval_calls + 1L
      if (eval_calls %in% c(2L, 4L)) {
        minibatches[[length(minibatches) + 1L]] <<- dataset$question
      }

      score <- if (eval_calls == 5L) 1 else 0
      n_rows <- nrow(dataset)
      dsprrr:::EvalResult(
        examples = data.frame(
          row_id = seq_len(n_rows),
          score = rep(score, n_rows),
          error = rep(NA_character_, n_rows),
          predicted = rep("wrong", n_rows),
          feedback = rep(NA_character_, n_rows)
        ),
        mean_score = score,
        n_evaluated = n_rows,
        n_errors = 0L,
        metric_calls = n_rows
      )
    },
    .package = "dsprrr"
  )

  trainset <- data.frame(
    question = paste0("q", seq_len(10L)),
    answer = paste0("a", seq_len(10L))
  )
  log_dir <- local_private_storage_dir()
  result <- dsprrr:::compile_simba(
    SIMBA(
      metric = function(...) 1,
      bsize = 1L,
      num_candidates = 1L,
      max_steps = 6L,
      max_demos = 0L,
      seed = 0L,
      patience = 2L,
      log_dir = log_dir
    ),
    module(signature("question -> answer", instructions = "Baseline")),
    trainset
  )
  optimization <- optimization_result(result)

  expect_equal(eval_calls, 9L)
  expect_length(minibatches, 2L)
  expect_length(unique(unlist(minibatches)), 2L)
  expect_equal(optimization$trials$step, 0:4)
  expect_equal(optimization$trials$score, c(0, 0, 1, 0, 0))
  expect_equal(optimization$best_score, 1)
  expect_equal(optimization$extensions$simba$patience, 2L)
  expect_match(result$signature@instructions, "SIMBA rule:")
  trials <- dsprrr:::read_trials_jsonl(file.path(log_dir, "trials.jsonl"))
  expect_length(trials, 1L)
  expect_equal(trials[[1L]]@params$step, 2L)
})

test_that("SIMBA returns empty variability diagnostics when its budget stops", {
  program <- module(
    signature("question -> answer", instructions = "Baseline")
  )
  minibatch <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )
  budget <- dsprrr:::new_optimizer_budget(
    dsprrr:::optimizer_control(max_metric_calls = 0L)
  )

  variability <- dsprrr:::simba_variability(
    program,
    minibatch,
    output_col = "answer",
    metric = function(...) 1,
    num_candidates = 1L,
    control = dsprrr:::optimizer_control(max_metric_calls = 0L),
    budget = budget
  )

  expect_s3_class(variability, "tbl_df")
  expect_identical(
    names(variability),
    c("row_id", "variability", "mean_score", "difficulty")
  )
  expect_equal(nrow(variability), 0L)
  expect_identical(
    dsprrr:::optimizer_budget_summary(budget)$stop_reason$code,
    "max_metric_calls"
  )

  testthat::local_mocked_bindings(
    optimizer_eval_candidate = function(...) dsprrr:::EvalResult(),
    .package = "dsprrr"
  )
  expect_error(
    dsprrr:::simba_variability(
      program,
      minibatch,
      output_col = "answer",
      metric = function(...) 1,
      num_candidates = 1L
    ),
    class = "dsprrr_simba_all_candidates_failed"
  )
})

test_that("SIMBA preserves and reports a complete baseline over a biased partial", {
  eval_calls <- 0L
  log_dir <- local_private_storage_dir()

  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, ...) {
      eval_calls <<- eval_calls + 1L
      score <- if (
        grepl(
          "SIMBA rule:",
          program$signature@instructions,
          fixed = TRUE
        )
      ) {
        1
      } else {
        0.5
      }
      dsprrr:::EvalResult(
        examples = data.frame(
          score = score,
          error = NA_character_,
          predicted = "answer",
          feedback = NA_character_
        ),
        mean_score = score,
        n_evaluated = 1L,
        n_errors = 0L,
        metric_calls = 1L
      )
    },
    .package = "dsprrr"
  )

  result <- dsprrr:::compile_simba(
    SIMBA(
      metric = function(...) 1,
      bsize = 2L,
      num_candidates = 1L,
      max_steps = 1L,
      max_demos = 0L,
      seed = 1L
    ),
    module(
      signature("question -> answer", instructions = "Baseline")
    ),
    data.frame(
      question = c("q1", "q2"),
      answer = c("a1", "a2")
    ),
    control = dsprrr:::optimizer_control(
      max_metric_calls = 5L,
      log_dir = log_dir
    )
  )
  optimizer <- simba_test_metadata(result)

  expect_equal(eval_calls, 5L)
  expect_identical(optimization_result(result)$best_trial, 1L)
  expect_identical(result$signature@instructions, "Baseline")
  expect_equal(optimizer$best_score, 0.5)
  expect_true(optimizer$best_complete)
  expect_true(optimizer$partial)
  expect_identical(optimizer$stop_reason$code, "max_metric_calls")
  expect_true("simba:baseline" %in% optimizer$budget_summary$completed_units)
  expect_false(
    "simba:step:1:candidate" %in% optimizer$budget_summary$completed_units
  )
  trials_path <- file.path(log_dir, "trials.jsonl")
  expect_length(dsprrr:::read_trials_jsonl(trials_path), 0L)
})

test_that("SIMBA checks unregistered Chat settings and history before resume", {
  local_reset_cache()
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  local_cache_openai_backend(calls)
  path <- file.path(local_private_storage_dir(), "simba.rds")
  program <- module(signature("question -> answer"))
  data <- data.frame(question = c("q1", "q2", "q3"), answer = "ok")
  chat <- function(
    prompt = "private instruction",
    history = "private context",
    temp = 0.4
  ) {
    llm <- cache_real_chat(
      initial_turns = list(
        ellmer::UserTurn(history),
        ellmer::AssistantTurn("OK")
      ),
      system_prompt = prompt
    )
    ellmer_chat_set_runtime_params(llm, list(temperature = temp))
    llm
  }
  fit <- function(task = chat(), prompt = chat(), resume = TRUE) {
    compile(
      program,
      SIMBA(
        metric = metric_exact_match(field = "answer"),
        prompt_model = prompt
      ),
      data,
      .llm = task,
      control = optimizer_control(
        checkpoint_path = path,
        resume = resume,
        max_metric_calls = if (resume) 2L else 1L
      )
    )
  }
  first <- fit(resume = FALSE)
  expect_identical(optimization_result(first)$status, "partial")
  expect_identical(calls$n, 1L)
  cfg <- optimizer_checkpoint_read(path)$compatibility$config
  expect_false(any(grepl(
    "private instruction|private context|dummy-key",
    unlist(cfg)
  )))

  for (changed in list(
    chat(prompt = "changed"),
    chat(history = "changed"),
    chat(temp = 0.9)
  )) {
    expect_error(
      fit(task = changed),
      class = "dsprrr_optimizer_checkpoint_incompatible"
    )
  }
  expect_error(
    fit(prompt = chat(temp = 0.9)),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  expect_error(
    fit(task = new_test_chat()),
    class = "dsprrr_optimizer_checkpoint_fingerprint_error"
  )
  expect_identical(calls$n, 1L)
  resumed <- fit()
  expect_identical(optimization_result(resumed)$budget$metric_calls, 2L)
  expect_identical(calls$n, 2L)
})

test_that("SIMBA checkpoint resumes across baseline, variability, rule, and candidate rows with exact parity", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  make_chats <- function() {
    task_calls <- new.env(parent = emptyenv())
    task_calls$n <- 0L
    rule_calls <- new.env(parent = emptyenv())
    rule_calls$n <- 0L

    task_chat <- new_test_chat(
      chat_structured = function(prompt, type, ...) {
        task_calls$n <- task_calls$n + 1L
        task_calls$prompts <- c(task_calls$prompts, prompt)
        if (grepl("Always reply yes", prompt, fixed = TRUE)) {
          list(answer = "yes")
        } else {
          list(answer = "no")
        }
      }
    )
    prompt_chat <- new_test_chat(
      chat = function(prompt, ...) {
        rule_calls$n <- rule_calls$n + 1L
        rule_calls$prompts <- c(rule_calls$prompts, prompt)
        "Always reply yes"
      }
    )
    list(
      task_chat = task_chat,
      prompt_chat = prompt_chat,
      task_calls = task_calls,
      rule_calls = rule_calls
    )
  }

  dataset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("yes", "yes", "yes")
  )
  program <- module(signature("question -> answer", instructions = "Baseline"))

  # Uninterrupted checkpointed run
  full_path <- withr::local_tempfile(fileext = ".rds")
  unlink(full_path)
  full_chats <- make_chats()
  full_registry <- list(
    task_chat = full_chats$task_chat,
    prompt_chat = full_chats$prompt_chat
  )
  make_optimizer <- function(chats) {
    SIMBA(
      metric = metric_exact_match(field = "answer"),
      bsize = 2L,
      num_candidates = 2L,
      max_steps = 1L,
      max_demos = 1L,
      prompt_model = chats$prompt_chat,
      seed = 17L
    )
  }
  full_compiled <- compile(
    program,
    make_optimizer(full_chats),
    dataset,
    .llm = full_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = full_path,
      checkpoint_registry = full_registry
    )
  )
  full_res <- optimization_result(full_compiled)
  expect_identical(full_res$status, "completed")
  expect_equal(full_res$best_score, 1)
  expect_true(grepl(
    "Always reply yes",
    full_compiled$signature@instructions,
    fixed = TRUE
  ))
  expect_length(full_compiled$demos, 1L)

  plain_chats <- make_chats()
  plain <- compile(
    program,
    make_optimizer(plain_chats),
    dataset,
    .llm = plain_chats$task_chat
  )
  plain_res <- optimization_result(plain)
  expect_identical(
    plain$signature@instructions,
    full_compiled$signature@instructions
  )
  expect_identical(
    plain_chats$task_calls$prompts,
    full_chats$task_calls$prompts
  )
  expect_identical(
    plain_chats$rule_calls$prompts,
    full_chats$rule_calls$prompts
  )
  expect_identical(plain_res$trials, full_res$trials)
  expect_identical(plain_res$best_trial, full_res$best_trial)
  expect_identical(plain_res$best_params, full_res$best_params)
  expect_identical(plain_res$lineage, full_res$lineage)
  counts <- c("metric_calls", "provider_calls", "total_cost")
  expect_identical(plain_res$budget[counts], full_res$budget[counts])

  # Multi-stage interrupted & resumed run
  res_path <- withr::local_tempfile(fileext = ".rds")
  unlink(res_path)
  res_chats <- make_chats()
  res_registry <- list(
    task_chat = res_chats$task_chat,
    prompt_chat = res_chats$prompt_chat
  )
  tp_res <- make_optimizer(res_chats)

  # Stage 1: stop mid-baseline (1 of 3 rows)
  p1 <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      max_metric_calls = 1L
    )
  )
  expect_identical(optimization_result(p1)$status, "partial")
  expect_identical(res_chats$task_calls$n, 1L)
  expect_identical(res_chats$rule_calls$n, 0L)

  # Stage 2: resume through baseline (3) + variability candidate 1 (2) + 1 row of candidate 2 (6 total)
  p2 <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE,
      max_metric_calls = 6L
    )
  )
  expect_identical(optimization_result(p2)$status, "partial")
  expect_identical(res_chats$task_calls$n, 6L)
  expect_identical(res_chats$rule_calls$n, 0L)

  # Stage 3: resume through variability (7) + rule generation (1) + 1 row of candidate eval (8 metric calls)
  p3 <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE,
      max_metric_calls = 8L
    )
  )
  expect_identical(optimization_result(p3)$status, "partial")
  expect_identical(res_chats$rule_calls$n, 1L)
  expect_identical(res_chats$task_calls$n, 8L)
  partial <- optimization_result(p3)
  expect_identical(partial$trials$complete, c(TRUE, FALSE))
  expect_equal(partial$trials$score, c(0, 1))
  expect_identical(partial$best_trial, 1L)
  expect_identical(p3$signature@instructions, "Baseline")

  ordinary_chats <- make_chats()
  ordinary <- compile(
    program,
    make_optimizer(ordinary_chats),
    dataset,
    .llm = ordinary_chats$task_chat,
    control = optimizer_control(max_metric_calls = 8L)
  )
  expect_identical(optimization_result(ordinary)$best_trial, partial$best_trial)
  expect_identical(optimization_result(ordinary)$trials, partial$trials)

  # A second stop updates the same candidate without scoring any row twice.
  p4 <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE,
      max_metric_calls = 9L
    )
  )
  expect_identical(optimization_result(p4)$trials, partial$trials)
  expect_identical(res_chats$task_calls$n, 9L)

  # Stage 4: raise limits and finish
  resumed <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE,
      max_metric_calls = 100L
    )
  )
  resumed_res <- optimization_result(resumed)
  expect_identical(resumed_res$status, "completed")
  expect_identical(
    resumed$signature@instructions,
    full_compiled$signature@instructions
  )
  expect_identical(resumed$demos, full_compiled$demos)
  expect_identical(resumed_res$best_score, full_res$best_score)
  expect_identical(resumed_res$trials, full_res$trials)
  expect_identical(resumed_res$lineage, full_res$lineage)
  expect_identical(resumed_res$budget[counts], full_res$budget[counts])
  expect_identical(resumed_res$trials$trial_id, c(1L, 2L))
  expect_identical(resumed_res$trials$complete, c(TRUE, TRUE))
  expect_identical(resumed_res$best_trial, 2L)
  expect_identical(res_chats$task_calls$n, full_chats$task_calls$n)
  expect_identical(res_chats$rule_calls$n, full_chats$rule_calls$n)
  expect_identical(res_chats$task_calls$prompts, full_chats$task_calls$prompts)
  expect_identical(res_chats$rule_calls$prompts, full_chats$rule_calls$prompts)

  # Completed checkpoint returns immediately without repeating calls
  before_task <- res_chats$task_calls$n
  before_rule <- res_chats$rule_calls$n
  cached <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE
    )
  )
  expect_identical(res_chats$task_calls$n, before_task)
  expect_identical(res_chats$rule_calls$n, before_rule)
  expect_identical(
    cached$signature@instructions,
    full_compiled$signature@instructions
  )
  # Resuming a completed checkpoint reconstructs full optimization_result() metadata
  expect_identical(
    optimization_result(cached)$best_params,
    optimization_result(resumed)$best_params
  )
  expect_identical(
    optimization_result(cached)$trials,
    optimization_result(resumed)$trials
  )
  expect_identical(
    optimization_result(cached)$extensions$simba$rules,
    optimization_result(resumed)$extensions$simba$rules
  )
  expect_identical(
    optimization_result(cached)$extensions$simba$demos,
    optimization_result(resumed)$extensions$simba$demos
  )

  # Fingerprint mismatch rejected cleanly
  tp_bad <- SIMBA(
    metric = metric_exact_match(field = "answer"),
    bsize = 3L,
    num_candidates = 2L,
    max_steps = 1L,
    max_demos = 1L,
    prompt_model = res_chats$prompt_chat,
    seed = 17L
  )
  expect_error(
    compile(
      program,
      tp_bad,
      dataset,
      .llm = res_chats$task_chat,
      control = optimizer_control(
        checkpoint_path = res_path,
        checkpoint_registry = res_registry,
        resume = TRUE
      )
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
})

test_that("checkpointed SIMBA promotes completed step improvement at budget boundary and restores rule history on resume", {
  dir <- local_private_storage_dir()
  path <- file.path(dir, "simba-boundary-history.rds")

  dataset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("yes", "yes", "yes"),
    stringsAsFactors = FALSE
  )
  program <- module(signature("question -> answer", instructions = "Baseline"))

  make_task_chat <- function() {
    ch <- new_test_chat(
      chat_structured = function(prompt, ...) {
        has_r2 <- grepl("Rule two", prompt, fixed = TRUE)
        has_r1 <- grepl("Rule one", prompt, fixed = TRUE)
        if (has_r2) {
          list(answer = "yes")
        } else if (has_r1) {
          if (grepl("q1|q2", prompt)) {
            list(answer = "yes")
          } else {
            list(answer = "no")
          }
        } else {
          list(answer = "no")
        }
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_task_chat()
    })
    ch
  }

  seen_turn_counts <- integer()
  make_prompt_chat <- function() {
    ch <- new_test_chat()
    override_test_chat_method(ch, "chat", function(prompt, ...) {
      prior_n <- length(ch$get_turns())
      seen_turn_counts <<- c(seen_turn_counts, prior_n)
      if (prior_n == 0L) "Rule one" else "Rule two"
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_prompt_chat()
    })
    ch
  }

  # Process 1: baseline (3) + variability (2*2 = 4) + candidate (3) = 10 metric calls.
  # Budget stops right after step 1 candidate finishes!
  task1 <- make_task_chat()
  prompt1 <- make_prompt_chat()
  metric <- metric_exact_match(field = "answer")
  reg1 <- list(task = task1, prompt = prompt1, metric = metric)
  tp1 <- SIMBA(
    metric = metric,
    bsize = 2L,
    num_candidates = 2L,
    max_steps = 2L,
    max_demos = 0L,
    prompt_model = prompt1,
    seed = 23L
  )

  p1 <- compile(
    program,
    tp1,
    dataset,
    .llm = task1,
    control = optimizer_control(
      max_metric_calls = 10L,
      checkpoint_path = path,
      checkpoint_registry = reg1
    )
  )
  # Completed step 1 improvement MUST be returned immediately (not withheld!)
  expect_identical(optimization_result(p1)$status, "partial")
  expect_true(grepl("Rule one", p1$signature@instructions, fixed = TRUE))
  expect_equal(optimization_result(p1)$best_score, 2 / 3, tolerance = 1e-12)
  expect_identical(seen_turn_counts, 0L)

  # Process 2 (fresh prompt_model with 0 turns): must restore step 1's rule turns
  # so step 2 sees prior_n == 2L and generates "Rule two".
  task2 <- make_task_chat()
  prompt2 <- make_prompt_chat()
  reg2 <- list(task = task2, prompt = prompt2, metric = metric)
  tp2 <- SIMBA(
    metric = metric,
    bsize = 2L,
    num_candidates = 2L,
    max_steps = 2L,
    max_demos = 0L,
    prompt_model = prompt2,
    seed = 23L
  )
  resumed <- compile(
    program,
    tp2,
    dataset,
    .llm = task2,
    control = optimizer_control(
      max_metric_calls = 100L,
      checkpoint_path = path,
      checkpoint_registry = reg2,
      resume = TRUE
    )
  )
  expect_identical(optimization_result(resumed)$status, "completed")
  expect_identical(seen_turn_counts, c(0L, 2L))
  expect_true(grepl("Rule two", resumed$signature@instructions, fixed = TRUE))
  expect_equal(optimization_result(resumed)$best_score, 1)
})

test_that("checkpointed SIMBA trial logs preserve winning evaluation statistics", {
  dir <- local_private_storage_dir()
  ckpt_path <- file.path(dir, "simba-trial-log.rds")
  log_dir <- file.path(dir, "logs")

  dataset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("yes", "yes", "yes"),
    stringsAsFactors = FALSE
  )
  program <- module(signature("question -> answer", instructions = "Baseline"))

  make_chat <- function() {
    ch <- new_test_chat(
      chat_structured = function(prompt, ...) {
        if (grepl("Always say yes", prompt, fixed = TRUE)) {
          list(answer = "yes")
        } else {
          list(answer = "no")
        }
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) make_chat())
    ch
  }
  prompt_chat <- new_test_chat(chat = function(...) "Always say yes")
  task_chat <- make_chat()
  metric <- metric_exact_match(field = "answer")
  reg <- list(task = task_chat, prompt = prompt_chat, metric = metric)

  tp <- SIMBA(
    metric = metric,
    bsize = 2L,
    num_candidates = 2L,
    max_steps = 1L,
    max_demos = 0L,
    prompt_model = prompt_chat,
    seed = 31L
  )

  compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    control = optimizer_control(
      checkpoint_path = ckpt_path,
      checkpoint_registry = reg,
      log_dir = log_dir
    )
  )

  journal_path <- file.path(log_dir, "trials.jsonl")
  expect_true(file.exists(journal_path))
  logged <- read_trials_jsonl(journal_path)
  expect_length(logged, 1L)
  expect_identical(logged[[1L]]@metric_summary$n_evaluated, 3L)
  expect_identical(logged[[1L]]@metric_summary$n_errors, 0L)
  expect_equal(logged[[1L]]@metric_summary$mean_score, 1)
  expect_identical(logged[[1L]]@cost_summary$metric_calls, 3L)
  expect_identical(logged[[1L]]@cost_summary$provider_calls, 3L)
})

test_that("checkpointed SIMBA retains partial baseline score and trial when budget expires mid-baseline", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  dir <- local_private_storage_dir()
  ckpt_path <- file.path(dir, "simba-partial-baseline.rds")

  program <- module(signature("question -> answer"))
  dataset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("yes", "no", "no"),
    stringsAsFactors = FALSE
  )

  eval_calls <- 0L
  make_chat <- function() {
    ch <- new_test_chat(
      chat_structured = function(prompt, ...) {
        eval_calls <<- eval_calls + 1L
        list(answer = "yes")
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) make_chat())
    ch
  }
  task_chat <- make_chat()
  metric <- metric_exact_match(field = "answer")
  reg <- list(task = task_chat, metric = metric)

  tp <- SIMBA(
    metric = metric,
    bsize = 2L,
    num_candidates = 2L,
    max_steps = 1L,
    max_demos = 0L,
    seed = 41L
  )

  # Interrupt after 1 of 3 baseline rows (row 1 scores 1)
  partial <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    control = optimizer_control(
      checkpoint_path = ckpt_path,
      checkpoint_registry = reg,
      max_metric_calls = 1L
    )
  )
  partial_res <- optimization_result(partial)
  expect_identical(partial_res$status, "partial")
  expect_equal(partial_res$baseline_score, 1)
  expect_equal(partial_res$best_score, 1)
  expect_false(isTRUE(partial_res$extensions$simba$best_complete))
  expect_identical(nrow(partial_res$trials), 1L)
  expect_equal(partial_res$trials$score[[1L]], 1)
  expect_false(isTRUE(partial_res$trials$complete[[1L]]))
  saved <- optimizer_checkpoint_read(ckpt_path)$progress$search_state
  expect_identical(saved$phase, "baseline")

  # Resuming completes remaining 2 baseline rows without repeating row 1
  resumed <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    control = optimizer_control(
      checkpoint_path = ckpt_path,
      checkpoint_registry = reg,
      resume = TRUE,
      max_metric_calls = 3L
    )
  )
  expect_identical(eval_calls, 3L)
  resumed_res <- optimization_result(resumed)
  expect_equal(resumed_res$baseline_score, 1 / 3)
  expect_equal(resumed_res$best_score, 1 / 3)
  expect_true(isTRUE(resumed_res$extensions$simba$best_complete))
  expect_identical(nrow(resumed_res$trials), 1L)
  expect_true(isTRUE(resumed_res$trials$complete[[1L]]))
})
