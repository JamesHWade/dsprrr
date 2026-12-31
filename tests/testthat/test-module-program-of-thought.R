# Tests for ProgramOfThoughtModule

# Helper: Create a mock LLM for testing
create_mock_pot_llm <- function(code_responses = list()) {
  mock <- new_test_chat(chat = function(prompt, ...) "42")
  mock$parity_state <- list(
    call_count = 0L,
    code_responses = code_responses
  )
  chat_structured <- function(prompt, type, ...) {
    self$parity_state$call_count <- self$parity_state$call_count + 1L
    index <- self$parity_state$call_count
    if (index <= length(self$parity_state$code_responses)) {
      self$parity_state$code_responses[[index]]
    } else {
      list(
        code = "1 + 1",
        explanation = "Simple addition"
      )
    }
  }
  environment(chat_structured) <- mock$.__enclos_env__
  override_test_chat_method(mock, "chat_structured", chat_structured)
  mock
}

# ============================================================================
# Factory Function Tests
# ============================================================================

test_that("program_of_thought requires runner", {
  expect_error(
    program_of_thought("question -> answer"),
    "Code execution requires an explicit runner"
  )
})

test_that("program_of_thought validates runner type", {
  expect_error(
    program_of_thought("question -> answer", runner = "not a runner"),
    "runner must implement the dsprrr code-runner protocol"
  )
})

test_that("program_of_thought creates ProgramOfThoughtModule", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought("question -> answer", runner = runner)

  expect_s3_class(pot, "ProgramOfThoughtModule")
  expect_s3_class(pot, "Module")
})

test_that("program_of_thought accepts string signature", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought("context, question -> answer", runner = runner)

  expect_equal(length(pot$signature@inputs), 2)
})

test_that("program_of_thought accepts Signature object", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  sig <- signature("question -> answer")
  pot <- program_of_thought(sig, runner = runner)

  expect_s3_class(pot, "ProgramOfThoughtModule")
})

test_that("program_of_thought respects max_iters", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    max_iters = 5
  )

  expect_equal(pot$max_iters, 5L)
})

test_that("ProgramOfThought validates bounds and runner at both layers", {
  skip_if_not_installed("callr")
  runner <- r_code_runner(timeout = 5)
  for (value in c(0, -1, 1.5, Inf, NA_real_, .Machine$integer.max + 1)) {
    expect_error(
      program_of_thought(
        "question -> answer",
        runner = runner,
        max_iters = value
      ),
      class = "dsprrr_pot_bounds_error",
      info = paste("max_iters", value)
    )
  }
  expect_error(
    ProgramOfThoughtModule$new(
      signature = signature("question -> answer"),
      runner = "not a runner"
    ),
    "runner must implement the dsprrr code-runner protocol"
  )
})

test_that("program_of_thought respects extract_answer", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    extract_answer = FALSE
  )

  expect_false(pot$extract_answer)
})

# ============================================================================
# Module Structure Tests
# ============================================================================

test_that("ProgramOfThoughtModule has correct fields", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought("question -> answer", runner = runner)

  expect_true(!is.null(pot$runner))
  expect_true(!is.null(pot$max_iters))
  expect_true(!is.null(pot$extract_answer))
  expect_true(!is.null(pot$signature))
})

test_that("ProgramOfThoughtModule get_executions returns list", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought("question -> answer", runner = runner)

  executions <- pot$get_executions()

  expect_type(executions, "list")
  expect_length(executions, 0) # No executions yet
})

test_that("ProgramOfThoughtModule reset_copy creates fresh module", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    max_iters = 7
  )

  copy <- pot$reset_copy()

  expect_s3_class(copy, "ProgramOfThoughtModule")
  expect_equal(copy$max_iters, 7L)
  expect_length(copy$state$executions, 0)
})

test_that("ProgramOfThoughtModule print works", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought("question -> answer", runner = runner)

  expect_invisible(print(pot))
})

# ============================================================================
# Forward Execution Tests
# ============================================================================

test_that("ProgramOfThoughtModule forward executes generated code", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    extract_answer = FALSE
  )

  # Mock LLM that generates simple code
  mock_llm <- create_mock_pot_llm(list(
    list(code = "2 + 2", explanation = "Adding numbers")
  ))

  result <- pot$forward(
    list(question = "What is 2+2?"),
    .llm = mock_llm,
    .cache = FALSE
  )

  expect_s3_class(result, "tbl_df")
  expect_true("output" %in% names(result))
  expect_true("metadata" %in% names(result))
})

test_that("ProgramOfThoughtModule uses context correctly", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "numbers -> sum",
    runner = runner,
    extract_answer = FALSE
  )

  # Code that uses context
  mock_llm <- create_mock_pot_llm(list(
    list(
      code = "sum(.context$numbers)",
      explanation = "Sum the numbers from context"
    )
  ))

  result <- pot$forward(
    list(numbers = c(1, 2, 3, 4, 5)),
    .llm = mock_llm,
    .cache = FALSE
  )

  expect_true(result$metadata[[1]]$success)
  expect_equal(result$metadata[[1]]$execution_result, 15)
})

test_that("ProgramOfThoughtModule retries on error", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    max_iters = 3,
    extract_answer = FALSE
  )

  # First attempt fails, second succeeds
  mock_llm <- create_mock_pot_llm(list(
    list(code = "stop('intentional error')", explanation = "Will fail"),
    list(code = "42", explanation = "Fixed version")
  ))

  result <- suppressWarnings(
    pot$forward(
      list(question = "What is the answer?"),
      .llm = mock_llm,
      .cache = FALSE
    )
  )

  expect_true(result$metadata[[1]]$success)
  expect_equal(result$metadata[[1]]$iterations, 2)
  expect_equal(result$metadata[[1]]$execution_result, 42)
})

test_that("ProgramOfThoughtModule fails after max_iters", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    max_iters = 2
  )

  # All attempts fail
  mock_llm <- create_mock_pot_llm(list(
    list(code = "stop('error 1')", explanation = "Will fail"),
    list(code = "stop('error 2')", explanation = "Still fails")
  ))

  expect_error(
    suppressWarnings(
      pot$forward(
        list(question = "What is the answer?"),
        .llm = mock_llm,
        .cache = FALSE
      )
    ),
    "failed after 2 iterations"
  )
})

test_that("ProgramOfThoughtModule stores execution history", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    extract_answer = FALSE
  )

  mock_llm <- create_mock_pot_llm(list(
    list(code = "100", explanation = "Return 100")
  ))

  pot$forward(
    list(question = "Give me 100"),
    .llm = mock_llm,
    .cache = FALSE
  )

  executions <- pot$get_executions()

  expect_length(executions, 1)
  expect_true("iterations" %in% names(executions[[1]]))
  expect_true(executions[[1]]$success)
})

test_that("ProgramOfThoughtModule handles data frame input", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "x, y -> result",
    runner = runner,
    extract_answer = FALSE
  )

  mock_llm <- create_mock_pot_llm(list(
    list(code = ".context$x * .context$y", explanation = "Multiply")
  ))

  batch <- data.frame(x = 6, y = 7)
  result <- pot$forward(batch, .llm = mock_llm, .cache = FALSE)

  expect_true(result$metadata[[1]]$success)
  expect_equal(result$metadata[[1]]$execution_result, 42)
})

test_that("ProgramOfThoughtModule respects trace=FALSE", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    extract_answer = FALSE
  )

  mock_llm <- create_mock_pot_llm(list(
    list(code = "42", explanation = "Return 42")
  ))

  pot$forward(
    list(question = "test"),
    .llm = mock_llm,
    trace = FALSE,
    .cache = FALSE
  )

  # No history should be stored when trace=FALSE
  expect_length(pot$get_executions(), 0)
})

test_that("ProgramOfThought caches generation and repair but reruns code", {
  local_reset_cache()

  state <- new.env(parent = emptyenv())
  state$structured_calls <- 0L
  state$runner_calls <- 0L
  runner <- list(
    execute = function(code, context = list(), ...) {
      state$runner_calls <- state$runner_calls + 1L
      if (grepl("stop", code, fixed = TRUE)) {
        list(
          success = FALSE,
          result = NULL,
          stdout = "",
          stderr = "",
          messages = "",
          error = "intentional retry",
          error_type = "execution",
          duration_ms = 0
        )
      } else {
        list(
          success = TRUE,
          result = 42,
          stdout = "",
          stderr = "",
          messages = "",
          error = NULL,
          duration_ms = 0
        )
      }
    },
    policy = function() {
      list(
        backend = "pot-cache-test",
        trust = "test-only",
        sandboxed = TRUE,
        persistent = FALSE
      )
    }
  )

  testthat::local_mocked_bindings(
    chat_structured_parts = function(llm, prompt, output_type) {
      state$structured_calls <- state$structured_calls + 1L
      code <- if (state$structured_calls %% 2L == 1L) {
        "stop('retry')"
      } else {
        "42"
      }
      list(code = code, explanation = "test")
    },
    .package = "dsprrr"
  )
  mock_llm <- suppressWarnings(ellmer::chat_openai(
    api_key = "dummy-key",
    model = "gpt-4o-mini"
  ))
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    max_iters = 2L,
    extract_answer = FALSE
  )

  predict <- function(cache = NULL) {
    result <- pot$forward(
      list(question = "cache this"),
      .llm = mock_llm,
      trace = FALSE,
      .cache = cache
    )
    result$output[[1L]]$answer
  }
  expect_identical(predict(), "42")
  expect_identical(state$structured_calls, 2L)
  expect_identical(predict(), "42")
  expect_identical(state$structured_calls, 2L)
  expect_identical(predict(FALSE), "42")
  expect_identical(state$structured_calls, 4L)
  expect_identical(state$runner_calls, 6L)
  stats <- cache_stats()
  expect_identical(stats$misses, 2L)
  expect_identical(stats$hits, 2L)
})

# ============================================================================
# Metadata Tests
# ============================================================================

test_that("ProgramOfThoughtModule returns correct metadata", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 10)
  pot <- program_of_thought(
    "question -> answer",
    runner = runner,
    extract_answer = FALSE
  )

  mock_llm <- create_mock_pot_llm(list(
    list(code = "pi", explanation = "Return pi")
  ))

  result <- pot$forward(
    list(question = "What is pi?"),
    .llm = mock_llm,
    .cache = FALSE
  )

  metadata <- result$metadata[[1]]

  expect_equal(metadata$model, "program_of_thought")
  expect_true(metadata$success)
  expect_true("iterations" %in% names(metadata))
  expect_true("final_code" %in% names(metadata))
  expect_true("duration_ms" %in% names(metadata))
  expect_true("execution_result" %in% names(metadata))
})

# ============================================================================
# Explicit constructor integration
# ============================================================================

test_that("program_of_thought() constructs its module", {
  skip_if_not_installed("callr")

  runner <- r_code_runner(timeout = 5)
  pot <- program_of_thought(
    signature("question -> answer"),
    runner = runner
  )

  expect_s3_class(pot, "ProgramOfThoughtModule")
})

test_that("program_of_thought() requires a runner", {
  expect_error(
    program_of_thought(
      signature("question -> answer")
    ),
    "Code execution requires an explicit runner"
  )
})

# ============================================================================
# Traces and Usage
# ============================================================================

# A runner whose results are given in order
new_scripted_runner <- function(...) {
  results <- list(...)
  list(
    execute = function(code, context = list(), ...) {
      result <- results[[1L]]
      results <<- results[-1L]
      result
    },
    policy = function() {
      list(backend = "test", trust = "test", sandboxed = TRUE)
    }
  )
}

test_that("program_of_thought records the usage of every model call", {
  local_reset_cache()
  # Streamed replies would bypass the stubbed request function.
  withr::local_options(ellmer_echo = "none")
  calls <- new.env()
  calls$n <- 0L
  local_cache_openai_backend(calls, list(code = "x", explanation = "e"))
  failed <- list(
    success = FALSE,
    result = NULL,
    error = "boom",
    error_type = "execution",
    stdout = "",
    stderr = ""
  )
  pot <- program_of_thought(
    "question -> answer",
    # A repair, then a result that needs a model call to extract the answer
    runner = new_scripted_runner(failed, list(success = TRUE, result = 1:2))
  )

  suppressMessages(
    result <- run(
      pot,
      question = "q",
      .llm = cache_real_chat(),
      .return_format = "structured",
      .cache = FALSE
    )
  )

  expect_identical(calls$n, 3L)
  expect_identical(result$metadata$provider_calls, 3L)
  expect_equal(result$metadata$total_tokens, 30)
  summary <- summarize_traces(pot)
  expect_identical(summary$n_traces, 1L)
  expect_equal(summary$total_tokens, 30)
  expect_identical(as.character(summary$model_usage$model), "model-a")
  expect_equal(session_cost()$total_tokens, 30)
  expect_identical(inspect_history()$source, "ProgramOfThoughtModule")
})

test_that("program_of_thought counts cached calls as zero", {
  local_reset_cache()
  configure_cache(enable = TRUE, enable_disk = FALSE)
  calls <- new.env()
  calls$n <- 0L
  local_cache_openai_backend(calls, list(code = "x", explanation = "e"))
  success <- list(success = TRUE, result = 1)
  pot <- program_of_thought(
    "question -> answer",
    runner = new_scripted_runner(success, success)
  )

  for (i in 1:2) {
    suppressMessages(run(pot, question = "q", .llm = cache_real_chat()))
  }

  expect_identical(calls$n, 1L)
  expect_identical(pot$get_traces()$total_tokens, c(10L, 0L))
})

test_that("program_of_thought records no trace when tracing is off", {
  local_reset_cache()
  pot <- program_of_thought(
    "question -> answer",
    runner = new_scripted_runner(list(success = TRUE, result = 1))
  )
  pot$forward(
    list(question = "q"),
    .llm = create_mock_pot_llm(),
    trace = FALSE
  )
  expect_length(pot$state$traces, 0L)
})
