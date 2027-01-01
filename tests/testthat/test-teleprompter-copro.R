# Tests for COPRO teleprompter

copro_test_metadata <- function(program) {
  result <- optimization_result(program)
  utils::modifyList(
    result$extensions$copro,
    list(
      final_score = result$best_score,
      baseline_score = result$baseline_score,
      budget_summary = result$budget,
      stop_reason = result$budget$stop_reason,
      error_count = result$budget$total_errors,
      partial = identical(result$status, "partial")
    )
  )
}

new_copro_prompt_chat <- function(chat) {
  new_test_chat(chat = chat)
}

test_that("COPRO can be created with defaults", {
  tp <- COPRO()
  expect_s3_class(tp, "dsprrr::COPRO")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_equal(tp@breadth, 10L)
  expect_equal(tp@depth, 3L)
  expect_equal(tp@init_temperature, 1.4)
  expect_true(tp@track_stats)
  expect_null(tp@prompt_model)
  expect_equal(tp@seed, 0L)
  expect_null(tp@log_dir)
  expect_null(tp@metric)
})

test_that("COPRO can be created with custom parameters", {
  metric_fn <- function(pred, exp) as.numeric(pred == exp)
  prompt_model <- new_copro_prompt_chat(function(...) "new instruction")

  tp <- COPRO(
    metric = metric_fn,
    metric_threshold = 0.5,
    max_errors = 10L,
    prompt_model = prompt_model,
    breadth = 5L,
    depth = 2L,
    init_temperature = 1.0,
    track_stats = FALSE,
    seed = 42L,
    log_dir = tempdir()
  )

  expect_identical(tp@metric, metric_fn)
  expect_equal(tp@metric_threshold, 0.5)
  expect_equal(tp@max_errors, 10L)
  expect_true(identical(tp@prompt_model, prompt_model))
  expect_equal(tp@breadth, 5L)
  expect_equal(tp@depth, 2L)
  expect_equal(tp@init_temperature, 1.0)
  expect_false(tp@track_stats)
  expect_equal(tp@seed, 42L)
  expect_equal(tp@log_dir, tempdir())
})

test_that("COPRO validates properties", {
  expect_error(
    COPRO(breadth = 0L),
    "at least 1"
  )

  expect_error(
    COPRO(depth = 0L),
    "at least 1"
  )

  expect_error(
    COPRO(init_temperature = -1),
    "finite non-negative"
  )

  expect_error(
    COPRO(init_temperature = c(1, 2)),
    "finite non-negative"
  )

  expect_null(COPRO(init_temperature = NULL)@init_temperature)
  expect_equal(COPRO(init_temperature = 0)@init_temperature, 0)

  expect_error(
    COPRO(track_stats = c(TRUE, FALSE)),
    "single logical"
  )

  expect_error(
    COPRO(seed = c(1, 2)),
    "single numeric"
  )

  expect_error(
    COPRO(log_dir = 123),
    "character string"
  )
})

test_that("COPRO requires metric for compilation", {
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

  tp <- COPRO()
  expect_error(
    compile(mod, tp, trainset),
    "requires a metric"
  )
})

test_that("COPRO compile returns unmodified program for empty trainset", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  empty_trainset <- data.frame(question = character(), answer = character())
  tp <- COPRO(metric = function(pred, exp) 1.0)

  expect_warning(
    result <- compile(mod, tp, empty_trainset),
    "Empty trainset"
  )
  expect_identical(result, mod)
})

test_that("generate_single_copro_candidate handles Chat objects", {
  prompt_model <- new_copro_prompt_chat(
    function(prompt) "New improved instruction from Chat object"
  )

  result <- dsprrr:::generate_single_copro_candidate(
    "Generate new instruction",
    prompt_model = prompt_model
  )

  expect_equal(result, "New improved instruction from Chat object")
})

test_that("COPRO applies temperature to isolated generation chats", {
  branches <- list()
  prompt_model <- new_test_chat(
    model = "test-model",
    turns = list("caller history"),
    chat = function(...) "candidate"
  )
  original_clone <- prompt_model$clone
  override_test_chat_method(
    prompt_model,
    "clone",
    function(deep = TRUE) {
      branch <- original_clone(deep = deep)
      branches[[length(branches) + 1L]] <<- branch
      branch$chat_impl <- local({
        current <- branch
        function(prompt) {
          current$turns <- c(current$turns, list(prompt))
          "candidate"
        }
      })
      branch
    }
  )

  budget <- dsprrr:::new_optimizer_budget(
    dsprrr:::optimizer_control(max_errors = 2L)
  )
  candidates <- dsprrr:::generate_copro_candidates(
    current_instructions = "Original",
    failed_examples = list(),
    input_names = "question",
    output_col = "answer",
    breadth = 2L,
    prompt_model = prompt_model,
    temperature = 0.7,
    budget = budget
  )

  expect_identical(candidates, list("candidate"))
  expect_length(branches, 2L)
  expect_identical(prompt_model$get_turns(), list("caller history"))
  expect_equal(
    vapply(branches, function(x) length(x$get_turns()), integer(1)),
    c(1L, 1L)
  )
  expect_length(unique(vapply(branches, rlang::obj_address, character(1))), 2L)
  expect_equal(
    vapply(
      branches,
      function(x) dsprrr:::ellmer_chat_model_values(x)$params$temperature,
      numeric(1)
    ),
    c(0.7, 0.7)
  )
  expect_length(dsprrr:::ellmer_chat_model_values(prompt_model)$params, 0L)

  summary <- dsprrr:::optimizer_budget_summary(budget)
  expect_equal(summary$provider_calls, 2L)
  expect_equal(summary$attempts, 2L)
})

test_that("COPRO preserves prompt_model precedence and supports a NULL temperature", {
  prompt_model <- new_copro_prompt_chat(function(...) "from prompt model")
  fallback_model <- new_copro_prompt_chat(function(...) "from fallback")

  candidates <- dsprrr:::generate_copro_candidates(
    current_instructions = "Original",
    failed_examples = list(),
    input_names = "question",
    output_col = "answer",
    breadth = 1L,
    prompt_model = prompt_model,
    .llm = fallback_model,
    temperature = NULL
  )

  expect_identical(candidates, list("from prompt model"))
  branch <- dsprrr:::copro_generation_chat(
    prompt_model,
    temperature = NULL,
    arg = "prompt_model"
  )
  expect_null(dsprrr:::ellmer_chat_model_values(branch)$params$temperature)
})

test_that("generate_single_copro_candidate returns NULL when no model", {
  expect_warning(
    result <- dsprrr:::generate_single_copro_candidate(
      "Generate new instruction",
      prompt_model = NULL,
      .llm = NULL
    ),
    "No prompt_model or .llm"
  )

  expect_null(result)
})

test_that("COPRO records a failed budget outcome when no generation model exists", {
  budget <- dsprrr:::new_optimizer_budget(
    dsprrr:::optimizer_control(max_errors = 1L)
  )

  expect_warning(
    candidates <- dsprrr:::generate_copro_candidates(
      current_instructions = "Original",
      failed_examples = list(),
      input_names = "question",
      output_col = "answer",
      breadth = 1L,
      prompt_model = NULL,
      .llm = NULL,
      budget = budget
    ),
    "No prompt_model or .llm"
  )

  expect_length(candidates, 0L)
  summary <- dsprrr:::optimizer_budget_summary(budget)
  expect_equal(summary$attempts, 1L)
  expect_equal(summary$total_errors, 1L)
})

test_that("format_copro_failed_examples handles empty list", {
  result <- dsprrr:::format_copro_failed_examples(
    list(),
    c("question"),
    "answer"
  )

  expect_equal(result, "")
})

test_that("format_copro_failed_examples formats examples correctly", {
  failed_examples <- list(
    list(
      inputs = list(question = "What is 2+2?"),
      expected = "4",
      predicted = "5",
      score = 0
    ),
    list(
      inputs = list(question = "What is 3+3?"),
      expected = "6",
      predicted = "7",
      score = 0
    )
  )

  result <- dsprrr:::format_copro_failed_examples(
    failed_examples,
    c("question"),
    "answer",
    max_examples = 2L
  )

  expect_match(result, "Example 1")
  expect_match(result, "Example 2")
  expect_match(result, "2\\+2")
  expect_match(result, "Expected: 4")
  expect_match(result, "Got: 5")
})

test_that("format_copro_failed_examples respects max_examples", {
  failed_examples <- list(
    list(inputs = list(q = "1"), expected = "a", predicted = "b", score = 0),
    list(inputs = list(q = "2"), expected = "c", predicted = "d", score = 0),
    list(inputs = list(q = "3"), expected = "e", predicted = "f", score = 0)
  )

  result <- dsprrr:::format_copro_failed_examples(
    failed_examples,
    c("q"),
    "answer",
    max_examples = 1L
  )

  expect_match(result, "Example 1")
  expect_false(grepl("Example 2", result, fixed = TRUE))
})

test_that("COPRO compile optimizes instructions", {
  # Track call count for different instructions
  call_count <- 0L
  best_instruction_applied <- FALSE

  # Mock LLM that improves with better instructions
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      call_count <<- call_count + 1L
      # Check if improved instruction is in the prompt
      if (grepl("IMPROVED", prompt, fixed = TRUE)) {
        best_instruction_applied <<- TRUE
        return("4")
      }
      # Deterministic baseline behavior; batch branches must not share RNG state.
      if (grepl("2\\+2", prompt)) {
        return("wrong")
      }
      "wrong"
    },
    chat = function(prompt) {
      # This is used for instruction generation
      "IMPROVED instruction for math problems"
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

  tp <- COPRO(
    metric = metric_fn,
    breadth = 2L,
    depth = 1L,
    track_stats = TRUE,
    seed = 1L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_true(result$config$compiled)
  expect_equal(result$config$teleprompter, "COPRO")
  expect_equal(
    result$signature@instructions,
    "IMPROVED instruction for math problems"
  )
  expect_equal(mod$signature@instructions, "Answer the question")
  expect_gt(length(copro_test_metadata(result)$history), 1L)

  restored <- restore_module_config(program_artifact(result))
  expect_equal(
    optimization_result(restored)$best_params,
    optimization_result(result)$best_params
  )
})

test_that("COPRO tracks instruction history when track_stats is TRUE", {
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      "4"
    },
    chat = function(prompt) {
      paste("Instruction version", sample.int(100, 1))
    }
  )

  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )

  mod <- module(signature = sig)

  trainset <- data.frame(
    question = "What is 2+2?",
    answer = "4"
  )

  metric_fn <- function(pred, row) 1.0

  tp <- COPRO(
    metric = metric_fn,
    breadth = 2L,
    depth = 1L,
    track_stats = TRUE,
    seed = 42L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  # Should have history recorded
  expect_true(length(copro_test_metadata(result)$history) > 0)

  # First entry should be the baseline
  baseline <- copro_test_metadata(result)$history[[1]]
  expect_equal(baseline$iteration, 0L)
  expect_equal(baseline$instructions, "Answer the question")
})

test_that("COPRO print method works", {
  tp <- COPRO(
    metric = function(x, y) 1,
    breadth = 5L,
    depth = 2L,
    init_temperature = 1.2,
    seed = 42L
  )

  output <- capture.output(
    {
      expect_invisible(print(tp))
      expect_identical(print(tp), tp)
    },
    type = "message"
  )
  expect_contains(
    output,
    c(
      "breadth: 5",
      "depth: 2",
      "init_temperature: 1.2",
      "seed: 42"
    )
  )
})

test_that("COPRO rejects non-Chat prompt models", {
  expect_error(
    COPRO(prompt_model = function(prompt) "instruction"),
    "NULL or an ellmer Chat R6 object"
  )
  expect_error(
    COPRO(prompt_model = list(chat = function(prompt) "instruction")),
    "NULL or an ellmer Chat R6 object"
  )
  expect_error(
    COPRO(
      prompt_model = list(
        chat_structured = function(prompt, type) "instruction"
      )
    ),
    "NULL or an ellmer Chat R6 object"
  )
})

test_that("generate_copro_candidates deduplicates results", {
  # Create a prompt model that returns duplicates
  call_count <- 0L
  prompt_model <- new_copro_prompt_chat(
    function(prompt) {
      call_count <<- call_count + 1L
      # Return same instruction every time
      "Same instruction"
    }
  )

  candidates <- dsprrr:::generate_copro_candidates(
    current_instructions = "Original",
    failed_examples = list(),
    input_names = "question",
    output_col = "answer",
    breadth = 5L,
    prompt_model = prompt_model
  )

  # Should have deduplicated to just 1 unique instruction
  expect_equal(length(candidates), 1)
  expect_equal(candidates[[1]], "Same instruction")
})

test_that("COPRO generation budget follows requested candidate order", {
  calls <- 0L
  prompt_model <- new_copro_prompt_chat(
    function(prompt) {
      calls <<- calls + 1L
      if (calls == 1L) {
        return(NULL)
      }
      if (calls == 2L) {
        return("usable instruction")
      }
      stop("generation failed")
    }
  )
  budget <- dsprrr:::new_optimizer_budget(
    dsprrr:::optimizer_control(max_errors = 2L)
  )

  candidates <- expect_test_warnings(
    dsprrr:::generate_copro_candidates(
      current_instructions = "Original",
      failed_examples = list(),
      input_names = "question",
      output_col = "answer",
      breadth = 3L,
      prompt_model = prompt_model,
      budget = budget
    ),
    "COPRO instruction generation failed"
  )
  summary <- dsprrr:::optimizer_budget_summary(budget)

  expect_equal(calls, 3L)
  expect_identical(candidates, list("usable instruction"))
  expect_equal(summary$attempts, 3L)
  expect_equal(summary$successes, 1L)
  expect_equal(summary$total_errors, 2L)
  expect_equal(summary$consecutive_errors, 1L)
  expect_false(summary$stopped)
})

test_that("COPRO generation max_errors zero stops after its first request", {
  calls <- 0L
  budget <- dsprrr:::new_optimizer_budget(
    dsprrr:::optimizer_control(max_errors = 0L)
  )

  candidates <- dsprrr:::generate_copro_candidates(
    current_instructions = "Original",
    failed_examples = list(),
    input_names = "question",
    output_col = "answer",
    breadth = 3L,
    prompt_model = new_copro_prompt_chat(
      function(prompt) {
        calls <<- calls + 1L
        NULL
      }
    ),
    budget = budget
  )
  summary <- dsprrr:::optimizer_budget_summary(budget)

  expect_equal(calls, 1L)
  expect_length(candidates, 0L)
  expect_equal(summary$attempts, 1L)
  expect_equal(summary$total_errors, 1L)
  expect_true(summary$stopped)
  expect_equal(summary$stop_reason$limit, 0L)
})

test_that("COPRO preserves the best candidate when evaluation exhausts budget", {
  eval_calls <- 0L
  generation_calls <- 0L
  eval_result <- function(mean_score, scores, errors) {
    dsprrr:::EvalResult(
      examples = data.frame(score = scores, error = errors),
      mean_score = mean_score,
      n_evaluated = as.integer(sum(!is.na(scores))),
      n_errors = as.integer(sum(is.na(scores)))
    )
  }

  testthat::local_mocked_bindings(
    identify_failed_examples = function(...) list(),
    eval_program = function(...) {
      eval_calls <<- eval_calls + 1L
      if (eval_calls == 1L) {
        return(eval_result(0.5, 0.5, NA_character_))
      }
      if (eval_calls == 2L) {
        return(eval_result(0.7, 0.7, NA_character_))
      }
      eval_result(
        0.9,
        c(NA_real_, NA_real_),
        c("first failure", "second failure")
      )
    },
    .package = "dsprrr"
  )

  prompt_model <- new_copro_prompt_chat(
    function(prompt) {
      generation_calls <<- generation_calls + 1L
      paste("Instruction", generation_calls)
    }
  )
  teleprompter <- COPRO(
    metric = function(...) 1,
    breadth = 2L,
    depth = 1L,
    max_errors = 2L,
    prompt_model = prompt_model,
    track_stats = TRUE
  )
  result <- dsprrr:::compile_copro(
    teleprompter,
    module(signature("question -> answer")),
    data.frame(question = "q", answer = "a")
  )
  optimizer <- copro_test_metadata(result)

  expect_equal(eval_calls, 3L)
  expect_equal(generation_calls, 2L)
  expect_equal(optimizer$budget_summary$attempts, 6L)
  expect_equal(optimizer$budget_summary$successes, 4L)
  expect_equal(optimizer$error_count, 2L)
  expect_true(optimizer$budget_summary$stopped)
  expect_equal(optimizer$stop_reason$attempts, 6L)
  expect_identical(result$signature@instructions, "Instruction 2")
})

test_that("COPRO retains partial evidence without selecting or logging it", {
  eval_calls <- 0L
  log_dir <- local_private_storage_dir()

  testthat::local_mocked_bindings(
    identify_failed_examples = function(...) list(),
    eval_program = function(program, dataset, ...) {
      eval_calls <<- eval_calls + 1L
      score <- if (
        identical(
          program$signature@instructions,
          "Biased partial candidate"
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

  result <- dsprrr:::compile_copro(
    COPRO(
      metric = function(...) 1,
      prompt_model = new_copro_prompt_chat(
        function(...) "Biased partial candidate"
      ),
      breadth = 1L,
      depth = 1L,
      track_stats = TRUE
    ),
    module(
      signature("question -> answer", instructions = "Baseline")
    ),
    data.frame(
      question = c("q1", "q2"),
      answer = c("a1", "a2")
    ),
    control = dsprrr:::optimizer_control(
      max_metric_calls = 3L,
      log_dir = log_dir
    )
  )
  optimizer <- copro_test_metadata(result)

  expect_equal(eval_calls, 3L)
  expect_identical(result$signature@instructions, "Baseline")
  expect_equal(optimizer$final_score, 0.5)
  expect_true(optimizer$best_complete)
  expect_true(optimizer$baseline_complete)
  expect_true(optimizer$partial)
  expect_identical(optimizer$stop_reason$code, "max_metric_calls")
  expect_true("copro:baseline" %in% optimizer$budget_summary$completed_units)
  expect_false(
    "copro:iteration:1:candidate:1" %in%
      optimizer$budget_summary$completed_units
  )
  expect_length(optimizer$history, 2L)
  expect_equal(optimizer$history[[2]]$score, 1)
  expect_false(optimizer$history[[2]]$complete)
  expect_false(optimizer$history[[2]]$is_best)
  expect_identical(optimization_result(result)$best_trial, 1L)
  trials_path <- file.path(log_dir, "trials.jsonl")
  expect_length(dsprrr:::read_trials_jsonl(trials_path), 0L)
})

test_that("COPRO checkpoint resumes across failure scan, generation, and candidate rows with exact parity", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  make_chats <- function() {
    task_calls <- new.env(parent = emptyenv())
    task_calls$n <- 0L
    gen_calls <- new.env(parent = emptyenv())
    gen_calls$n <- 0L

    task_chat <- new_test_chat(
      chat_structured = function(prompt, type, ...) {
        task_calls$n <- task_calls$n + 1L
        task_calls$prompts <- c(task_calls$prompts, prompt)
        if (grepl("Winning instruction", prompt, fixed = TRUE)) {
          list(answer = "yes")
        } else if (grepl("Partial instruction", prompt, fixed = TRUE)) {
          list(answer = if (grepl("q1", prompt, fixed = TRUE)) "yes" else "no")
        } else {
          list(answer = "no")
        }
      }
    )
    proposals <- c(
      "Partial instruction",
      "Winning instruction",
      "Another candidate",
      "Final candidate"
    )
    prompt_chat <- new_test_chat(
      chat = function(prompt, ...) {
        gen_calls$n <- gen_calls$n + 1L
        gen_calls$prompts <- c(gen_calls$prompts, prompt)
        idx <- ((gen_calls$n - 1L) %% length(proposals)) + 1L
        proposals[[idx]]
      }
    )
    list(
      task_chat = task_chat,
      prompt_chat = prompt_chat,
      task_calls = task_calls,
      gen_calls = gen_calls
    )
  }

  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("yes", "yes")
  )
  program <- module(signature("question -> answer", instructions = "Baseline"))

  # Uninterrupted checkpointed baseline run
  full_path <- withr::local_tempfile(fileext = ".rds")
  unlink(full_path)
  full_chats <- make_chats()
  full_registry <- list(
    task_chat = full_chats$task_chat,
    prompt_chat = full_chats$prompt_chat
  )
  make_optimizer <- function(chats) {
    COPRO(
      metric = metric_exact_match(field = "answer"),
      prompt_model = chats$prompt_chat,
      breadth = 2L,
      depth = 1L,
      seed = 42L,
      init_temperature = NULL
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
  expect_identical(full_compiled$signature@instructions, "Winning instruction")
  expect_equal(full_res$best_score, 1)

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
  expect_identical(plain_chats$gen_calls$prompts, full_chats$gen_calls$prompts)
  expect_identical(plain_res$trials, full_res$trials)
  expect_identical(plain_res$best_trial, full_res$best_trial)
  expect_identical(plain_res$best_params, full_res$best_params)
  expect_identical(plain_res$lineage, full_res$lineage)
  counts <- c("metric_calls", "provider_calls", "total_cost")
  expect_identical(plain_res$budget[counts], full_res$budget[counts])

  # Interrupted & multi-step resumed run using separate chats
  res_path <- withr::local_tempfile(fileext = ".rds")
  unlink(res_path)
  res_chats <- make_chats()
  res_registry <- list(
    task_chat = res_chats$task_chat,
    prompt_chat = res_chats$prompt_chat
  )
  tp_res <- make_optimizer(res_chats)

  # Stage 1: stop mid-failure-scan (1 of 2 rows)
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
  expect_identical(res_chats$gen_calls$n, 0L)

  # Stage 2: resume through failure scan (2) + baseline (2) + 1st generated candidate (provider call 5)
  p2 <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE,
      max_provider_calls = 5L
    )
  )
  expect_identical(optimization_result(p2)$status, "partial")
  expect_identical(res_chats$gen_calls$n, 1L)

  # Stage 3: resume into mid-candidate-1 evaluation (allow 1 more metric call -> 5 total)
  p3 <- compile(
    program,
    tp_res,
    dataset,
    .llm = res_chats$task_chat,
    control = optimizer_control(
      checkpoint_path = res_path,
      checkpoint_registry = res_registry,
      resume = TRUE,
      max_metric_calls = 5L
    )
  )
  expect_identical(optimization_result(p3)$status, "partial")
  expect_identical(res_chats$gen_calls$n, 2L)
  expect_identical(optimization_result(p3)$budget$metric_calls, 5L)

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
  expect_identical(resumed_res$best_trial, full_res$best_trial)
  expect_identical(resumed_res$best_params, full_res$best_params)
  expect_identical(resumed_res$best_score, full_res$best_score)
  expect_identical(resumed_res$trials, full_res$trials)
  expect_identical(resumed_res$lineage, full_res$lineage)
  expect_identical(resumed_res$budget[counts], full_res$budget[counts])
  # Zero repeated LLM calls across all 4 stages!
  expect_identical(res_chats$task_calls$n, full_chats$task_calls$n)
  expect_identical(res_chats$gen_calls$n, full_chats$gen_calls$n)
  expect_identical(res_chats$task_calls$prompts, full_chats$task_calls$prompts)
  expect_identical(res_chats$gen_calls$prompts, full_chats$gen_calls$prompts)

  # Re-resuming a completed checkpoint repeats 0 calls
  before_task <- res_chats$task_calls$n
  before_gen <- res_chats$gen_calls$n
  cached_complete <- compile(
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
  expect_identical(res_chats$gen_calls$n, before_gen)
  expect_identical(
    cached_complete$signature@instructions,
    "Winning instruction"
  )

  # Fingerprint mismatch check (changed breadth rejected cleanly)
  tp_mismatch <- COPRO(
    metric = metric_exact_match(field = "answer"),
    prompt_model = res_chats$prompt_chat,
    breadth = 3L,
    depth = 1L,
    seed = 42L,
    init_temperature = NULL
  )
  expect_error(
    compile(
      program,
      tp_mismatch,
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

  # Evaluation options forwarded via `...` (e.g., epochs) are part of the fingerprint
  expect_error(
    compile(
      program,
      tp_res,
      dataset,
      .llm = res_chats$task_chat,
      control = optimizer_control(
        checkpoint_path = res_path,
        checkpoint_registry = res_registry,
        resume = TRUE
      ),
      epochs = 2L
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
})

test_that("checkpointed COPRO returns best completed improvement when budget stops mid-path", {
  dir <- local_private_storage_dir()
  path <- file.path(dir, "copro-mid-path-best.rds")

  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2"),
    stringsAsFactors = FALSE
  )
  program <- module(signature("question -> answer", instructions = "Baseline"))

  make_chats <- function() {
    gen_n <- 0L
    make_task <- function() {
      ch <- new_test_chat(
        chat_structured = function(prompt, ...) {
          is_winner <- grepl("Better candidate", prompt, fixed = TRUE)
          if (is_winner) {
            if (grepl("q1", prompt, fixed = TRUE)) {
              list(answer = "a1")
            } else {
              list(answer = "a2")
            }
          } else {
            list(answer = "wrong")
          }
        }
      )
      override_test_chat_method(ch, "clone", function(deep = TRUE) make_task())
      ch
    }

    make_prompt <- function() {
      ch <- new_test_chat(
        chat = function(...) {
          gen_n <<- gen_n + 1L
          if (gen_n == 1L) "Better candidate" else "Worse candidate"
        }
      )
      override_test_chat_method(ch, "clone", function(deep = TRUE) {
        make_prompt()
      })
      ch
    }
    list(task = make_task(), prompt = make_prompt())
  }

  chats <- make_chats()
  metric <- metric_exact_match(field = "answer")
  registry <- list(task = chats$task, prompt = chats$prompt, metric = metric)
  tp <- COPRO(
    metric = metric,
    prompt_model = chats$prompt,
    breadth = 2L,
    depth = 1L,
    seed = 12L,
    init_temperature = NULL
  )

  # failure_scan (2 metric calls) + baseline (2) + candidate 1 (2) = 6 metric calls.
  # Budget stops right after candidate 1 ("Better candidate", score = 1.0) finishes,
  # BEFORE candidate 2 ("Worse candidate") is evaluated.
  partial <- compile(
    program,
    tp,
    dataset,
    .llm = chats$task,
    control = optimizer_control(
      max_metric_calls = 6L,
      checkpoint_path = path,
      checkpoint_registry = registry
    )
  )
  expect_identical(optimization_result(partial)$status, "partial")
  expect_identical(partial$signature@instructions, "Better candidate")
  expect_identical(optimization_result(partial)$best_params$candidate, 1L)
  expect_equal(optimization_result(partial)$best_score, 1)

  # Cursor is preserved at candidate 2 so resuming finishes candidate 2 cleanly
  saved <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(saved$candidate_index, 2L)

  resumed <- compile(
    program,
    tp,
    dataset,
    .llm = chats$task,
    control = optimizer_control(
      max_metric_calls = 100L,
      checkpoint_path = path,
      checkpoint_registry = registry,
      resume = TRUE
    )
  )
  expect_identical(optimization_result(resumed)$status, "completed")
  expect_identical(resumed$signature@instructions, "Better candidate")
  expect_equal(optimization_result(resumed)$best_score, 1)
})

test_that("checkpointed COPRO preserves empty instructions on untouched composite components", {
  step1 <- module(signature("x -> mid", instructions = "Extract key."))
  step2_sig <- signature("mid -> answer")
  step2 <- module(Signature(
    inputs = step2_sig@inputs,
    output_type = step2_sig@output_type,
    instructions = ""
  ))
  pipe <- pipeline(step1, step2)
  dataset <- tibble::tibble(x = "a", answer = "ok")

  seen_step2_prompts <- character()
  make_task <- function() {
    ch <- new_test_chat(
      chat_structured = function(prompt, type, ...) {
        if ("mid" %in% names(type@properties)) {
          list(mid = "m")
        } else {
          seen_step2_prompts <<- c(seen_step2_prompts, prompt)
          list(answer = "ok")
        }
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) make_task())
    ch
  }
  make_prompt <- function() {
    ch <- new_test_chat(
      chat = function(...) "Proposed instruction"
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) make_prompt())
    ch
  }

  task_chat <- make_task()
  prompt_chat <- make_prompt()
  metric <- metric_exact_match(field = "answer")
  registry <- list(task = task_chat, prompt = prompt_chat, metric = metric)

  ckpt_dir <- local_private_storage_dir()
  ckpt_path <- file.path(ckpt_dir, "copro_composite_empty.rds")

  tp <- COPRO(
    metric = metric,
    prompt_model = prompt_chat,
    breadth = 1L,
    depth = 1L,
    seed = 7L,
    init_temperature = NULL
  )

  # Baseline already scores 1.0, so no candidate improves over baseline.
  compiled <- compile(
    pipe,
    tp,
    dataset,
    .llm = task_chat,
    control = optimizer_control(
      checkpoint_path = ckpt_path,
      checkpoint_registry = registry
    )
  )

  expect_identical(
    compiled$steps[[1L]]@module$signature@instructions,
    "Extract key."
  )
  expect_identical(compiled$steps[[2L]]@module$signature@instructions, "")
  expect_gt(length(seen_step2_prompts), 0L)
  # Candidate evaluation for step 1 must NOT inject fallback text into step 2
  expect_false(any(grepl(
    "Complete the task based on the given inputs.",
    seen_step2_prompts,
    fixed = TRUE
  )))
})

test_that("checkpointed epochs preserve and isolate the initial Chat history", {
  history <- list("Use the prior answer")
  seen <- list()
  make_chat <- function(turns) {
    chat <- new_test_chat(turns = turns, chat_structured = function(...) {
      seen[[length(seen) + 1L]] <<- chat$get_turns()
      chat$set_turns(c(chat$get_turns(), list("generated")))
      list(answer = "ok")
    })
    override_test_chat_method(chat, "clone", function(deep = TRUE) {
      make_chat(chat$get_turns())
    })
    chat
  }

  for (attached in c(FALSE, TRUE)) {
    task <- make_chat(history)
    program <- module(signature("question -> answer"))
    if (attached) {
      program$chat <- task
    }
    seen <- list()
    result <- optimizer_eval_program(
      program,
      data.frame(question = c("q1", "q2"), answer = "ok"),
      metric = metric_exact_match(field = "answer"),
      .llm = if (attached) NULL else task,
      budget = new_optimizer_budget(optimizer_control()),
      stage = "copro_baseline",
      unit_id = "copro:baseline",
      epochs = 2L,
      .cache = FALSE
    )
    expect_equal(result@mean_score, 1)
    expect_identical(seen, rep(list(history), 4L))
    expect_identical(task$get_turns(), history)
  }
})

test_that("checkpointed epochs give trace-aware metrics the original epoch", {
  program <- module(signature("question -> answer"))
  task <- new_test_chat(chat_structured = function(...) list(answer = "ok"))
  data <- data.frame(question = c("q1", "q2"), answer = "ok")
  seen <- integer()
  metric <- metric_with_trace(function(prediction, expected, program_trace) {
    seen <<- c(seen, program_trace$epoch)
    as.numeric(program_trace$epoch == 1L)
  })

  expect_warning(
    ordinary <- eval_program(
      program,
      data,
      metric,
      .llm = task,
      epochs = 2L,
      .cache = FALSE
    ),
    "Confidence intervals computed with only 2 epochs"
  )
  expect_equal(ordinary@mean_score, 0.5)

  seen <- integer()
  result <- optimizer_eval_program(
    program,
    data,
    metric,
    .llm = task,
    budget = new_optimizer_budget(optimizer_control()),
    stage = "copro_baseline",
    unit_id = "copro:baseline",
    epochs = 2L,
    .cache = FALSE
  )
  expect_identical(seen, c(1L, 2L, 1L, 2L))
  expect_equal(result@mean_score, ordinary@mean_score)
  expect_equal(result@examples$score, ordinary@examples$score)
  traces <- result@examples$program_trace
  expect_identical(vapply(traces, `[[`, integer(1), "row_id"), 1:2)
  expect_identical(vapply(traces, `[[`, integer(1), "epoch"), c(2L, 2L))
})

test_that("checkpointed COPRO preserves epoch-level means under intermittent failures", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("ok", "ok"),
    stringsAsFactors = FALSE
  )
  program <- module(signature("question -> answer", instructions = "Baseline"))

  make_env <- function() {
    cand_calls <- new.env(parent = emptyenv())
    cand_calls$by_key <- list()
    make_task <- function() {
      ch <- new_test_chat(
        chat_structured = function(prompt, ...) {
          is_cand <- grepl("Better candidate", prompt, fixed = TRUE)
          q <- if (grepl("q1", prompt, fixed = TRUE)) "q1" else "q2"
          key <- paste(is_cand, q, sep = ":")
          n <- (cand_calls$by_key[[key]] %||% 0L) + 1L
          cand_calls$by_key[[key]] <- n
          if (is_cand) {
            # Epoch 1 succeeds (score 1), epoch 2 fails -> epoch mean 0.5 per row
            if (n %% 2L == 1L) list(answer = "ok") else stop("intermittent")
          } else {
            # Baseline fails epoch 2 on q1 (0.5) and gets 0 on q2 -> overall 0.25
            if (identical(q, "q1")) {
              if (n %% 2L == 1L) list(answer = "ok") else stop("intermittent")
            } else {
              list(answer = "wrong")
            }
          }
        }
      )
      override_test_chat_method(ch, "clone", function(deep = TRUE) make_task())
      ch
    }
    make_prompt <- function() {
      ch <- new_test_chat(chat = function(...) "Better candidate")
      override_test_chat_method(ch, "clone", function(deep = TRUE) {
        make_prompt()
      })
      ch
    }
    list(task = make_task(), prompt = make_prompt())
  }

  metric <- metric_exact_match(field = "answer")

  # Non-checkpointed reference with epochs = 2L
  env_ref <- make_env()
  tp_ref <- COPRO(
    metric = metric,
    prompt_model = env_ref$prompt,
    breadth = 1L,
    depth = 1L,
    seed = 11L,
    init_temperature = NULL
  )
  ref_mod <- suppressWarnings(compile(
    program,
    tp_ref,
    dataset,
    .llm = env_ref$task,
    epochs = 2L
  ))
  ref_res <- optimization_result(ref_mod)

  # Checkpointed run with epochs = 2L (including mid-candidate resume)
  ckpt_dir <- local_private_storage_dir()
  ckpt_path <- file.path(ckpt_dir, "copro_epochs.rds")
  env_ckpt <- make_env()
  tp_ckpt <- COPRO(
    metric = metric,
    prompt_model = env_ckpt$prompt,
    breadth = 1L,
    depth = 1L,
    seed = 11L,
    init_temperature = NULL
  )
  reg <- list(task = env_ckpt$task, prompt = env_ckpt$prompt, metric = metric)

  # Run full checkpointed evaluation and verify exact parity with non-checkpointed
  ckpt_mod <- suppressWarnings(compile(
    program,
    tp_ckpt,
    dataset,
    .llm = env_ckpt$task,
    control = optimizer_control(
      checkpoint_path = ckpt_path,
      checkpoint_registry = reg
    ),
    epochs = 2L
  ))
  ckpt_res <- optimization_result(ckpt_mod)

  expect_equal(ref_res$baseline_score, 0.25)
  expect_equal(ref_res$best_score, 0.5)
  expect_equal(ckpt_res$baseline_score, ref_res$baseline_score)
  expect_equal(ckpt_res$best_score, ref_res$best_score)
  expect_identical(ckpt_mod$signature@instructions, "Better candidate")
})

test_that("COPRO retains the accepted candidate even with statistics disabled", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  task <- new_test_chat(chat_structured = function(prompt, type, ...) {
    list(answer = if (grepl("Candidate|q1", prompt)) "yes" else "no")
  })
  data <- data.frame(question = c("q1", "q2"), answer = c("yes", "yes"))
  m <- module(signature("question -> answer", instructions = "Baseline"))
  tp <- COPRO(
    metric = metric_exact_match(field = "answer"),
    prompt_model = new_test_chat(chat = function(...) "Candidate"),
    breadth = 1L,
    depth = 1L,
    seed = 42L,
    init_temperature = NULL,
    track_stats = FALSE
  )
  fit <- compile(m, tp, data, .llm = task)
  result <- optimization_result(fit)
  expect_identical(fit$signature@instructions, "Candidate")
  expect_identical(result$trials$instructions[[result$best_trial]], "Candidate")
  expect_identical(result$best_params, list(iteration = 1L, candidate = 1L))
  expect_null(result$extensions$copro$history)
})

test_that("COPRO keeps the winner when a later candidate loses and statistics are disabled", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  task <- new_test_chat(chat_structured = function(prompt, type, ...) {
    list(answer = if (grepl("Winner|q1", prompt)) "yes" else "no")
  })
  rewrites <- c("Winner", "Loser")
  asked <- 0L
  prompt_model <- new_test_chat(chat = function(...) {
    asked <<- asked + 1L
    rewrites[[asked]]
  })
  data <- data.frame(question = c("q1", "q2"), answer = c("yes", "yes"))
  tp <- COPRO(
    metric = metric_exact_match(field = "answer"),
    prompt_model = prompt_model,
    breadth = 2L,
    depth = 1L,
    seed = 42L,
    init_temperature = NULL,
    track_stats = FALSE
  )
  fit <- compile(
    module(signature("question -> answer", instructions = "Baseline")),
    tp,
    data,
    .llm = task
  )
  result <- optimization_result(fit)
  expect_identical(asked, 2L)
  expect_identical(fit$signature@instructions, "Winner")
  expect_identical(result$trials$instructions, c("Baseline", "Winner"))
  expect_identical(result$best_params, list(iteration = 1L, candidate = 1L))
  expect_identical(result$best_score, 1)
})
