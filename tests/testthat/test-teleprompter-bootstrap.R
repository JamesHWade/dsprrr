# Tests for BootstrapFewShot teleprompter

bootstrap_test_metadata <- function(program) {
  result <- optimization_result(program)
  utils::modifyList(
    result$extensions$bootstrap_few_shot,
    list(
      total_attempts = result$budget$attempts,
      error_count = result$budget$total_errors,
      budget_summary = result$budget,
      stop_reason = result$budget$stop_reason,
      partial = identical(result$status, "partial")
    )
  )
}

test_that("BootstrapFewShot can be created with defaults", {
  tp <- BootstrapFewShot()
  expect_s3_class(tp, "dsprrr::BootstrapFewShot")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_equal(tp@max_bootstrapped_demos, 4L)
  expect_equal(tp@max_labeled_demos, 16L)
  expect_equal(tp@max_rounds, 1L)
  expect_null(tp@teacher_settings)
  expect_null(tp@seed)
  expect_null(tp@log_dir)
  expect_null(tp@metric)
})

test_that("BootstrapFewShot can be created with custom parameters", {
  metric_fn <- function(pred, exp) as.numeric(pred == exp)
  tp <- BootstrapFewShot(
    metric = metric_fn,
    metric_threshold = 0.5,
    max_bootstrapped_demos = 8L,
    max_labeled_demos = 4L,
    max_rounds = 3L,
    teacher_settings = list(temperature = 0.9),
    seed = 42L,
    log_dir = tempdir()
  )

  expect_identical(tp@metric, metric_fn)
  expect_equal(tp@metric_threshold, 0.5)
  expect_equal(tp@max_bootstrapped_demos, 8L)
  expect_equal(tp@max_labeled_demos, 4L)
  expect_equal(tp@max_rounds, 3L)
  expect_equal(tp@teacher_settings, list(temperature = 0.9))
  expect_equal(tp@seed, 42L)
  expect_equal(tp@log_dir, tempdir())
})

test_that("teacher runtime settings stay on an isolated teacher copy", {
  program <- module(
    signature("x -> y"),
    config = list(params = list(top_p = 0.4))
  )
  seen_params <- list()
  chat <- new_test_chat(
    chat_structured = function(...) list(y = "ok")
  )
  send <- chat_structured_parts
  local_mocked_bindings(
    chat_structured_parts = function(chat, ...) {
      seen_params <<- chat$get_model_object()@params
      send(chat, ...)
    },
    .package = "dsprrr"
  )
  teleprompter <- BootstrapFewShot(
    metric = function(...) 1,
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 1L,
    teacher_settings = list(temperature = 0)
  )

  compiled <- compile(
    program,
    teleprompter,
    data.frame(x = "a", y = "ok"),
    .llm = chat
  )
  expect_equal(seen_params$temperature, 0)
  expect_equal(seen_params$top_p, 0.4)
  expect_null(program$config$params$temperature)
  expect_equal(program$config$params$top_p, 0.4)
  expect_null(compiled$config$params$temperature)
  expect_equal(compiled$config$params$top_p, 0.4)
  expect_null(chat$get_model_object()@params$temperature)
})

test_that("pipeline teacher settings apply to every isolated step", {
  program <- module(signature("x -> draft")) %>>%
    module(signature("draft -> y"))
  chat <- new_test_chat(
    chat_structured = function(...) list(draft = "draft", y = "ok")
  )
  teleprompter <- BootstrapFewShot(
    metric = function(...) 1,
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 1L,
    teacher_settings = list(temperature = 0)
  )

  temps <- numeric()
  send <- chat_structured_parts
  local_mocked_bindings(
    chat_structured_parts = function(chat, ...) {
      temps <<- c(temps, chat$get_model_object()@params$temperature)
      send(chat, ...)
    },
    .package = "dsprrr"
  )
  compiled <- compile(
    program,
    teleprompter,
    data.frame(x = "a", y = "ok"),
    .llm = chat
  )
  expect_equal(temps, c(0, 0))
  for (item in list(program, compiled)) {
    for (step in item$steps) {
      expect_null(step@module$config$params$temperature)
    }
  }
})

test_that("teacher rounds sample independently and replay from the cache", {
  local_reset_cache()
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  local_cache_openai_backend(calls)
  chat <- cache_real_chat()
  tp <- BootstrapFewShot(
    metric = function(...) 0,
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 1L,
    max_rounds = 2L
  )
  program <- module(signature("question -> answer"))
  data <- data.frame(question = "ready?", answer = "ok")

  compiled <- compile(program, tp, data, .llm = chat)
  expect_equal(calls$n, 2L)
  expect_equal(bootstrap_test_metadata(compiled)$total_attempts, 2L)
  expect_length(chat$get_turns(), 0L)
  compile(program, tp, data, .llm = chat)
  expect_equal(calls$n, 2L)
})

test_that("BootstrapFewShot validates properties", {
  # Invalid max_bootstrapped_demos

  expect_error(
    BootstrapFewShot(max_bootstrapped_demos = -1L),
    "non-negative"
  )

  # Invalid max_labeled_demos
  expect_error(
    BootstrapFewShot(max_labeled_demos = -1L),
    "non-negative"
  )

  # Invalid max_rounds
  expect_error(
    BootstrapFewShot(max_rounds = 0L),
    "at least 1"
  )

  # Invalid seed
  expect_error(
    BootstrapFewShot(seed = c(1, 2)),
    "single numeric"
  )

  # Invalid log_dir
  expect_error(
    BootstrapFewShot(log_dir = 123),
    "character string"
  )

  expect_error(
    BootstrapFewShot(teacher_settings = list(unsupported = 1)),
    "unsupported"
  )
  expect_error(
    BootstrapFewShot(
      teacher_settings = stats::setNames(
        list(0.1, 0.2),
        c("temperature", "temperature")
      )
    ),
    "names must be unique"
  )
})

test_that("BootstrapFewShot requires metric for compilation", {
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

  tp <- BootstrapFewShot()
  expect_error(
    compile(mod, tp, trainset),
    "requires a metric"
  )
})

test_that("BootstrapFewShot rejects Flex instead of assigning unused demos", {
  flex_program <- suppressWarnings(flex("question -> draft"))
  pipeline_program <- flex_program %>>%
    module(signature("draft -> answer"))
  wrapped_program <- best_of_n(
    flex_program,
    N = 2L,
    reward_fn = function(...) 1
  )
  trainset <- data.frame(question = "q", answer = "a")
  optimizer <- BootstrapFewShot(
    metric = function(prediction, expected) 1,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 1L
  )

  direct_error <- tryCatch(
    compile(flex_program, optimizer, trainset),
    error = identity
  )
  nested_error <- tryCatch(
    compile(pipeline_program, optimizer, trainset),
    error = identity
  )
  wrapped_error <- tryCatch(
    compile(wrapped_program, optimizer, trainset),
    error = identity
  )

  expect_s3_class(direct_error, "dsprrr_flex_demo_unsupported_error")
  expect_identical(direct_error$paths, "$")
  expect_s3_class(nested_error, "dsprrr_flex_demo_unsupported_error")
  expect_identical(nested_error$paths, "$/steps/1")
  expect_s3_class(wrapped_error, "dsprrr_flex_demo_unsupported_error")
  expect_identical(wrapped_error$paths, "$/module")
})

test_that("BootstrapFewShot rejects RLM without predictor-local evidence", {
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
  trainset <- data.frame(question = "q", answer = "a")
  optimizer <- BootstrapFewShot(
    metric = function(prediction, expected) 1,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 0L
  )

  error <- tryCatch(
    compile(program, optimizer, trainset),
    error = identity
  )

  expect_s3_class(error, "dsprrr_bootstrap_graph_unsupported")
  expect_s3_class(error, "dsprrr_optimizer_ineligible_error")
  expect_identical(error$paths, "$")
  expect_length(program$generate_action$demos, 0L)
  expect_length(program$extract$demos, 0L)
})

test_that("BootstrapFewShot compile returns unmodified program for empty trainset", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  empty_trainset <- data.frame(question = character(), answer = character())
  tp <- BootstrapFewShot(metric = function(pred, exp) 1.0)

  expect_warning(
    result <- compile(mod, tp, empty_trainset),
    "Empty trainset"
  )
  expect_identical(result, mod)
})

test_that("BootstrapFewShot compile adds labeled demos from trainset", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c(
      "What is 2+2?",
      "What is 3+3?",
      "What is 4+4?",
      "What is 5+5?"
    ),
    answer = c("4", "6", "8", "10")
  )

  # Create a mock LLM that returns predictable results
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      list(answer = "mocked")
    }
  )

  # Metric that always returns 0 so no bootstrapped demos are added
  tp <- BootstrapFewShot(
    metric = function(pred, exp) 0,
    max_labeled_demos = 2L,
    max_bootstrapped_demos = 2L,
    seed = 42L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_true(inherits(result, "Module"))
  expect_true(result$config$compiled)
  expect_equal(result$config$teleprompter, "BootstrapFewShot")

  # Should have labeled demos (up to max_labeled_demos)
  expect_length(result$demos, 2)

  # Check labeled demo structure
  demo <- result$demos[[1]]
  expect_true(is.list(demo))
  expect_true("inputs" %in% names(demo))
  expect_true("output" %in% names(demo))
  expect_equal(demo$source, "labeled")

  # Check optimizer info in config
  expect_equal(bootstrap_test_metadata(result)$n_labeled_demos, 2)
  expect_equal(bootstrap_test_metadata(result)$n_bootstrapped_demos, 0)
})

test_that("BootstrapFewShot compile bootstraps demos with metric", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )

  mod <- module(signature = sig, template = "{question}")
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, ...) {
      lines <- trimws(strsplit(prompt, "\n", fixed = TRUE)[[1L]])
      question <- utils::tail(lines[nzchar(lines)], 1L)
      switch(
        question,
        "What is 2+2?" = "4",
        "What is 3+3?" = "6",
        "What is 4+4?" = "8",
        "What is 5+5?" = "10",
        "unknown"
      )
    }
  )

  trainset <- data.frame(
    question = c(
      "What is 2+2?",
      "What is 3+3?",
      "What is 4+4?",
      "What is 5+5?"
    ),
    answer = c("4", "6", "8", "10")
  )

  # Metric that returns 1.0 for exact match
  exact_metric <- function(pred, exp) {
    if (is.null(pred) || is.null(exp)) {
      return(0)
    }
    as.numeric(pred == exp)
  }

  tp <- BootstrapFewShot(
    metric = exact_metric,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 2L,
    seed = 42L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_true(inherits(result, "Module"))
  expect_true(result$config$compiled)

  # Should have labeled + bootstrapped demos
  n_labeled <- bootstrap_test_metadata(result)$n_labeled_demos
  n_bootstrapped <- bootstrap_test_metadata(result)$n_bootstrapped_demos

  expect_equal(n_labeled, 1)
  expect_equal(n_bootstrapped, 2)

  # Total demos should not exceed limits
  expect_lte(length(result$demos), 3) # 1 labeled + up to 2 bootstrapped
})

test_that("BootstrapFewShot handles teacher errors gracefully", {
  # Use a standard module with a mock LLM that fails intermittently
  sig <- Signature(
    inputs = list(input(name = "x", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Test"
  )

  mod <- module(signature = sig)

  trainset <- data.frame(
    x = c("a", "b", "c", "d", "e"),
    y = c("1", "2", "3", "4", "5")
  )

  # Create an environment to track call count across LLM invocations
  call_counter <- new.env()
  call_counter$count <- 0
  call_counter$max_fails <- 2

  # Mock LLM that fails for the first max_fails calls, then succeeds
  failing_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      call_counter$count <- call_counter$count + 1
      if (call_counter$count <= call_counter$max_fails) {
        stop("Simulated failure")
      }
      list(answer = "success")
    }
  )

  tp <- BootstrapFewShot(
    metric = function(pred, exp) 1.0,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 2L,
    max_errors = 3L
  )

  # Should complete despite some failures
  result <- expect_test_warnings(
    compile(mod, tp, trainset, .llm = failing_llm),
    "Bootstrap attempt failed"
  )

  expect_true(inherits(result, "Module"))
  expect_true(result$config$compiled)
  # Verify error_count is actually tracked (was a scoping bug)
  expect_equal(bootstrap_test_metadata(result)$error_count, 2)
  expect_equal(bootstrap_test_metadata(result)$total_attempts, 4L)
  expect_equal(bootstrap_test_metadata(result)$budget_summary$successes, 2L)
  expect_equal(
    bootstrap_test_metadata(result)$budget_summary$consecutive_errors,
    0L
  )
  expect_false(bootstrap_test_metadata(result)$budget_summary$stopped)
})

test_that("BootstrapFewShot counts metric failures by training-row attempt", {
  metric_calls <- 0L
  chat <- new_test_chat(
    chat_structured = function(...) list(y = "prediction")
  )

  metric <- function(pred, expected) {
    metric_calls <<- metric_calls + 1L
    if (metric_calls %in% c(1L, 3L)) {
      stop("metric failed")
    }
    0.1
  }

  program <- module(signature("x -> y"))
  teleprompter <- BootstrapFewShot(
    metric = metric,
    metric_threshold = 0.5,
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 3L,
    max_errors = 2L,
    max_rounds = 1L
  )

  result <- expect_test_warnings(
    dsprrr:::compile_bootstrap(
      teleprompter,
      program,
      data.frame(x = c("a", "b", "c"), y = c("a", "b", "c")),
      .llm = chat
    ),
    "Metric evaluation failed"
  )
  budget <- bootstrap_test_metadata(result)$budget_summary

  expect_equal(budget$attempts, 3L)
  expect_equal(budget$successes, 1L)
  expect_equal(budget$total_errors, 2L)
  expect_equal(budget$consecutive_errors, 1L)
  expect_false(budget$stopped)
  expect_equal(bootstrap_test_metadata(result)$n_bootstrapped_demos, 0L)
})

test_that("BootstrapFewShot max_errors zero stops after the first attempt", {
  teacher_calls <- 0L
  chat <- new_test_chat(
    chat_structured = function(...) {
      teacher_calls <<- teacher_calls + 1L
      stop("teacher failed")
    }
  )

  program <- module(signature("x -> y"))
  teleprompter <- BootstrapFewShot(
    metric = function(...) 1,
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 2L,
    max_errors = 0L,
    max_rounds = 1L
  )

  result <- expect_test_warnings(
    dsprrr:::compile_bootstrap(
      teleprompter,
      program,
      data.frame(x = c("a", "b"), y = c("a", "b")),
      .llm = chat
    ),
    "Bootstrap attempt failed"
  )
  budget <- bootstrap_test_metadata(result)$budget_summary

  expect_equal(teacher_calls, 1L)
  expect_equal(budget$attempts, 1L)
  expect_equal(budget$total_errors, 1L)
  expect_true(budget$stopped)
  expect_equal(budget$stop_reason$limit, 0L)
  expect_identical(
    bootstrap_test_metadata(result)$stop_reason,
    budget$stop_reason
  )
})

test_that("BootstrapFewShot logging cannot bypass the shared metric budget", {
  log_dir <- local_private_storage_dir()
  eval_calls <- 0L

  testthat::local_mocked_bindings(
    eval_program = function(...) {
      eval_calls <<- eval_calls + 1L
      stop("logging validation must not run past the budget")
    },
    .package = "dsprrr"
  )

  teleprompter <- BootstrapFewShot(
    metric = function(...) 1,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 0L,
    log_dir = log_dir
  )
  result <- dsprrr:::compile_bootstrap(
    teleprompter,
    module(signature("x -> y")),
    data.frame(x = "train", y = "train"),
    valset = data.frame(x = "validation", y = "validation"),
    control = dsprrr:::optimizer_control(
      max_metric_calls = 0L,
      progress = FALSE
    )
  )

  trials <- read_trials_jsonl(file.path(log_dir, "trials.jsonl"))
  budget <- bootstrap_test_metadata(result)$budget_summary
  expect_identical(eval_calls, 0L)
  expect_identical(budget$metric_calls, 0L)
  expect_identical(budget$trials, 0L)
  expect_identical(budget$stop_reason$code, "max_metric_calls")
  expect_length(trials, 1L)
  expect_identical(trials[[1L]]@cost_summary$metric_calls, 0L)
})

test_that("find_output_column identifies common output columns", {
  input_names <- c("question", "context")

  # Standard output columns
  df1 <- data.frame(question = "q", context = "c", answer = "a")
  expect_equal(dsprrr:::find_output_column(df1, input_names), "answer")

  df2 <- data.frame(question = "q", context = "c", label = "l")
  expect_equal(dsprrr:::find_output_column(df2, input_names), "label")

  df3 <- data.frame(question = "q", context = "c", output = "o")
  expect_equal(dsprrr:::find_output_column(df3, input_names), "output")

  # Fall back to first non-input column
  df4 <- data.frame(question = "q", context = "c", custom = "x")
  expect_equal(dsprrr:::find_output_column(df4, input_names), "custom")

  # No output column available
  df5 <- data.frame(question = "q", context = "c")
  expect_null(dsprrr:::find_output_column(df5, input_names))
})

test_that("BootstrapFewShot print method works", {
  tp <- BootstrapFewShot(
    metric = function(x, y) 1.0,
    metric_threshold = 0.8,
    max_bootstrapped_demos = 6L,
    max_labeled_demos = 12L,
    max_rounds = 2L,
    seed = 42L
  )

  # Verify print method runs without error and returns invisibly
  expect_invisible(print(tp))
  expect_identical(print(tp), tp)
})

test_that("BootstrapFewShot respects metric_threshold", {
  sig <- Signature(
    inputs = list(input(name = "x", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Test"
  )

  mod <- module(signature = sig)
  mock_llm <- new_test_chat(
    chat_structured = function(...) "predicted"
  )

  trainset <- data.frame(
    x = c("a", "b", "c", "d"),
    y = c("1", "2", "3", "4")
  )

  # Metric returns 0.3 for all predictions
  low_score_metric <- function(pred, exp) 0.3

  # Threshold of 0.5 - no demos should pass
  tp_high_threshold <- BootstrapFewShot(
    metric = low_score_metric,
    metric_threshold = 0.5,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 2L
  )

  result_high <- compile(mod, tp_high_threshold, trainset, .llm = mock_llm)
  expect_equal(bootstrap_test_metadata(result_high)$n_bootstrapped_demos, 0)

  # Threshold of 0.2 - demos should pass
  tp_low_threshold <- BootstrapFewShot(
    metric = low_score_metric,
    metric_threshold = 0.2,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 2L
  )

  result_low <- compile(mod, tp_low_threshold, trainset, .llm = mock_llm)
  expect_equal(bootstrap_test_metadata(result_low)$n_bootstrapped_demos, 2)
})

test_that("compile works with BootstrapFewShot", {
  sig <- Signature(
    inputs = list(input(name = "text", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Summarize"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    text = c("Hello world", "Goodbye world"),
    summary = c("greeting", "farewell")
  )

  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      list(summary = "mocked")
    }
  )

  tp <- BootstrapFewShot(
    metric = function(pred, exp) 0.5,
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 1L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_true(inherits(result, "Module"))
  expect_true(result$is_compiled())
  expect_equal(result$config$teleprompter, "BootstrapFewShot")
})

test_that("BootstrapFewShot harvests demos with field-aware metrics (dsprrr-s3b)", {
  # Regression: the single-module path passed the bare cell value as `expected`,
  # so a field-aware metric (the documented default) errored inside
  # extract_field(), was scored NA, and bootstrapped ZERO demos. The metric must
  # receive the full row, mirroring the pipeline path and evaluate().
  local_reset_cache()

  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig, template = "{question}")

  # Mock LLM always returns the correct structured answer so every row passes.
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) list(answer = "yes")
  )

  trainset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("yes", "yes", "yes")
  )

  tp <- BootstrapFewShot(
    metric = metric_exact_match(field = "answer"),
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 2L,
    seed = 42L
  )

  result <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_gt(bootstrap_test_metadata(result)$n_bootstrapped_demos, 0)
})

test_that("BootstrapFewShot scores and keeps all declared output fields", {
  local_reset_cache()
  program <- module(signature("issue -> kind, area"))
  prediction <- list(kind = "bug", area = "plots")
  chat <- new_test_chat(chat_structured = function(...) prediction)
  trainset <- data.frame(
    issue = c("example", "wrong area", "right area"),
    label = "unrelated",
    area = c("console", "console", "plots"),
    kind = "bug"
  )
  tp <- BootstrapFewShot(
    metric = metric_field_match(c("kind", "area")),
    max_labeled_demos = 1L,
    max_bootstrapped_demos = 2L
  )

  compiled <- compile(program, tp, trainset, .llm = chat)

  expect_length(compiled$demos, 2L)
  expect_identical(
    compiled$demos[[1]]$output,
    list(kind = "bug", area = "console")
  )
  expect_identical(compiled$demos[[2]]$inputs, list(issue = "right area"))
  expect_identical(compiled$demos[[2]]$output, prediction)
})

test_that("BootstrapFewShot can score a labeled subset of the outputs", {
  local_reset_cache()
  program <- module(signature("issue -> kind, area, rationale"))
  prediction <- list(kind = "bug", area = "plots", rationale = "Missing axis")
  chat <- new_test_chat(chat_structured = function(...) prediction)
  trainset <- data.frame(issue = "No axis", kind = "bug", area = "plots")
  tp <- BootstrapFewShot(
    metric = metric_field_match(c("kind", "area")),
    max_labeled_demos = 0L
  )

  compiled <- compile(program, tp, trainset, .llm = chat)

  expect_identical(compiled$demos[[1]]$output, prediction)
})

test_that("BootstrapFewShot supplies execution traces to trace metrics", {
  local_reset_cache()
  sig <- signature("question -> answer", instructions = "Answer")
  mod <- module(sig, template = "{question}")
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, type, ...) list(answer = "yes")
  )
  trainset <- data.frame(question = "q1", answer = "yes")
  seen <- list()
  metric <- metric_with_trace(
    function(prediction, expected, program_trace) {
      seen[[length(seen) + 1L]] <<- program_trace
      1
    }
  )
  tp <- BootstrapFewShot(
    metric = metric,
    max_labeled_demos = 0L,
    max_bootstrapped_demos = 1L,
    seed = 42L
  )

  compiled <- compile(mod, tp, trainset, .llm = mock_llm)

  expect_gt(bootstrap_test_metadata(compiled)$n_bootstrapped_demos, 0L)
  expect_length(seen, 1L)
  expect_s3_class(seen[[1L]], "dsprrr_program_trace")
  expect_length(seen[[1L]]$events, 1L)
  expect_true("prompt_length" %in% names(seen[[1L]]$metadata))
  expect_true("total_tokens" %in% names(seen[[1L]]$metadata))
  expect_gt(seen[[1L]]$metadata$prompt_length, 0L)
})

test_that("usage caps count each bootstrap call", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  calls <- new.env(parent = emptyenv())
  local_cache_openai_backend(calls, response = list(answer = "yes"))
  trainset <- data.frame(question = paste0("q", 1:6), answer = "yes")
  bootstrap <- function(...) {
    calls$n <- 0L
    compiled <- compile(
      module(signature("question -> answer")),
      BootstrapFewShot(
        metric = metric_exact_match(field = "answer"),
        max_labeled_demos = 0L,
        max_bootstrapped_demos = 6L,
        max_rounds = 1L
      ),
      trainset,
      .llm = cache_real_chat(),
      control = optimizer_control(progress = FALSE, ...)
    )
    bootstrap_test_metadata(compiled)$budget_summary
  }

  budget <- bootstrap(max_provider_calls = 40L)
  expect_identical(calls$n, 6L)
  expect_identical(budget$provider_calls, 6L)
  expect_equal(budget$total_tokens, 60)
  expect_false(budget$stopped)

  budget <- bootstrap(max_total_tokens = 5000L)
  expect_identical(calls$n, 6L)
  expect_false(budget$stopped)

  budget <- bootstrap(max_provider_calls = 3L)
  expect_identical(calls$n, 3L)
  expect_identical(budget$stop_reason$code, "max_provider_calls")
})
