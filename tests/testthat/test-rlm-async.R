# Tests for native async RLM execution and sync/async parity (#227)

rlm_async_test_settle <- function(promise, timeout = 15) {
  state <- new.env(parent = emptyenv())
  state$done <- FALSE
  state$value <- NULL
  state$error <- NULL
  observer <- promises::then(
    promise,
    onFulfilled = function(value) {
      state$value <- value
      state$done <- TRUE
      NULL
    },
    onRejected = function(error) {
      state$error <- error
      state$done <- TRUE
      NULL
    }
  )
  deadline <- Sys.time() + timeout
  while (!state$done && Sys.time() < deadline) {
    later::run_now(0.05)
  }
  invisible(observer)
  if (!state$done) {
    stop("async RLM test promise did not settle", call. = FALSE)
  }
  list(value = state$value, error = state$error)
}

rlm_async_mock_chat <- function(handler, delay = 0) {
  chat <- suppressWarnings(ellmer::chat_openai(
    api_key = "rlm-async-test-key",
    base_url = "http://127.0.0.1:9/v1",
    model = "rlm-async-test-model"
  ))
  orig_clone <- chat$clone
  install_mocks <- function(target) {
    override_test_chat_method(
      target,
      "chat_structured",
      function(prompt, type, ...) {
        handler(prompt, type)
      }
    )
    override_test_chat_method(
      target,
      "chat_structured_async",
      function(prompt, type, ...) {
        if (delay > 0) {
          promises::promise(function(resolve, reject) {
            later::later(
              function() {
                res <- tryCatch(handler(prompt, type), error = identity)
                if (inherits(res, "condition")) {
                  reject(res)
                } else {
                  resolve(res)
                }
              },
              delay = delay
            )
          })
        } else {
          res <- tryCatch(handler(prompt, type), error = identity)
          if (inherits(res, "condition")) {
            promises::promise_reject(res)
          } else {
            promises::promise_resolve(res)
          }
        }
      }
    )
    override_test_chat_method(target, "clone", function(deep = TRUE) {
      cloned <- orig_clone(deep = deep)
      install_mocks(cloned)
      cloned
    })
    target
  }
  install_mocks(chat)
}

test_that("run_async RLM matches sync RLM output, trace, and metadata parity on multi-iteration SUBMIT", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  lifecycle_events <- character()
  make_factory <- function() {
    function() {
      lifecycle_events <<- c(lifecycle_events, "start")
      runner <- r_code_runner(timeout = 10, persistent = TRUE)
      orig_shutdown <- runner$shutdown
      override_test_chat_method(runner, "shutdown", function() {
        lifecycle_events <<- c(lifecycle_events, "shutdown")
        orig_shutdown()
      })
      runner
    }
  }

  scripted_handler <- function(prompt, type) {
    if (grepl("## Previous Iterations", prompt, fixed = TRUE)) {
      list(
        reasoning = "Submit computed total",
        code = "SUBMIT(answer = as.character(total))"
      )
    } else {
      list(
        reasoning = "Compute sum of numbers",
        code = "total <- sum(.context$nums)\ncat('sum =', total)"
      )
    }
  }

  sync_mod <- rlm_module(
    "nums -> answer: string",
    interpreter_factory = make_factory(),
    max_iterations = 3L,
    max_llm_calls = 0L
  )
  async_mod <- rlm_module(
    "nums -> answer: string",
    interpreter_factory = make_factory(),
    max_iterations = 3L,
    max_llm_calls = 0L
  )

  sync_chat <- rlm_async_mock_chat(scripted_handler)
  async_chat <- rlm_async_mock_chat(scripted_handler)

  sync_res <- run(
    sync_mod,
    nums = c(10, 20, 12),
    .llm = sync_chat,
    .return_format = "structured"
  )
  async_outcome <- rlm_async_test_settle(
    run_async(
      async_mod,
      nums = c(10, 20, 12),
      .llm = async_chat,
      .return_format = "structured",
      .trace_context = list(request_id = "rlm-parity-1")
    )
  )

  expect_null(async_outcome$error)
  async_res <- async_outcome$value
  expect_s3_class(async_res, "dsprrr_result")
  expect_identical(async_res$output, sync_res$output)
  expect_identical(async_res$output, list(answer = "42"))
  expect_identical(async_res$metadata$iterations, sync_res$metadata$iterations)
  expect_identical(async_res$metadata$iterations, 2L)
  expect_identical(
    async_res$metadata$output_source,
    sync_res$metadata$output_source
  )
  expect_identical(async_res$metadata$output_source, "submit")
  expect_identical(
    async_res$metadata$action_calls,
    sync_res$metadata$action_calls
  )
  expect_identical(
    async_res$metadata$extraction_calls,
    sync_res$metadata$extraction_calls
  )
  expect_identical(
    async_res$metadata$runner_lifecycle,
    "invocation-owned"
  )
  expect_identical(async_res$metadata$backend, "async")
  expect_identical(
    async_res$metadata$trace_context$request_id,
    "rlm-parity-1"
  )
  expect_length(async_res$metadata$repl_history, 2L)
  expect_length(async_mod$state$traces, 1L)
  expect_length(async_mod$get_repl_history(), 1L)
  expect_identical(sum(lifecycle_events == "start"), 2L)
  expect_identical(sum(lifecycle_events == "shutdown"), 2L)

  # Simple return format returns output list directly
  simple_outcome <- rlm_async_test_settle(
    run_async(
      async_mod,
      nums = c(1, 2, 3),
      .llm = async_chat,
      .return_format = "simple"
    )
  )
  expect_null(simple_outcome$error)
  expect_identical(simple_outcome$value, list(answer = "6"))
})

test_that("run_async RLM executes async fallback extraction when max_iterations is reached", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  fallback_chat <- rlm_async_mock_chat(function(prompt, type) {
    if ("code" %in% names(type@properties)) {
      list(
        reasoning = "Inspect value without submitting",
        code = "cat('observed:', .context$question)"
      )
    } else {
      list(answer = "extracted-async-answer")
    }
  })

  mod <- rlm_module(
    "question -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 0L
  )

  outcome <- NULL
  expect_warning(
    outcome <- rlm_async_test_settle(
      run_async(
        mod,
        question = "Find answer",
        .llm = fallback_chat,
        .return_format = "structured"
      )
    ),
    "max_iterations"
  )

  expect_null(outcome$error)
  expect_s3_class(outcome$value, "dsprrr_result")
  expect_identical(
    outcome$value$output,
    list(answer = "extracted-async-answer")
  )
  expect_identical(outcome$value$metadata$output_source, "fallback")
  expect_identical(outcome$value$metadata$iterations, 2L)
  expect_identical(outcome$value$metadata$action_calls, 2L)
  expect_identical(outcome$value$metadata$extraction_calls, 1L)
  expect_length(mod$state$traces, 1L)
  expect_identical(mod$state$traces[[1L]]$output_source, "fallback")
})

test_that("run_async RLM supports overlapping concurrent invocations and cleans up on error", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  mod <- rlm_module(
    "tag -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 0L
  )

  async_chat <- rlm_async_mock_chat(
    function(prompt, type) {
      list(
        reasoning = "Submit the isolated tag",
        code = "SUBMIT(answer = paste0('tag:', .context$tag))"
      )
    },
    delay = 0.03
  )

  p1 <- run_async(
    mod,
    tag = "alpha",
    .llm = async_chat,
    .return_format = "structured"
  )
  p2 <- run_async(
    mod,
    tag = "beta",
    .llm = async_chat,
    .return_format = "structured"
  )
  both <- rlm_async_test_settle(promises::promise_all(p1, p2))

  expect_null(both$error)
  expect_identical(both$value[[1L]]$output, list(answer = "tag:alpha"))
  expect_identical(both$value[[2L]]$output, list(answer = "tag:beta"))

  # Error path shuts down invocation-owned runner cleanly
  shutdowns <- 0L
  failing_mod <- rlm_module(
    "tag -> answer: string",
    interpreter_factory = function() {
      runner <- r_code_runner(timeout = 10, persistent = TRUE)
      orig_shutdown <- runner$shutdown
      override_test_chat_method(runner, "shutdown", function() {
        shutdowns <<- shutdowns + 1L
        orig_shutdown()
      })
      runner
    },
    max_iterations = 1L,
    max_llm_calls = 0L
  )
  failing_chat <- rlm_async_mock_chat(function(prompt, type) {
    stop("provider boom", call. = FALSE)
  })
  err_outcome <- rlm_async_test_settle(
    run_async(failing_mod, tag = "err", .llm = failing_chat)
  )
  expect_s3_class(err_outcome$error, "dsprrr_rlm_action_error")
  expect_identical(shutdowns, 1L)

  # Caller-owned runner remains rejected for concurrency safety
  owned_runner <- r_code_runner(timeout = 10, persistent = TRUE)
  withr::defer(owned_runner$shutdown())
  owned_mod <- rlm_module("tag -> answer: string", runner = owned_runner)
  expect_error(
    run_async(owned_mod, tag = "x", .llm = async_chat),
    class = "dsprrr_interpreter_concurrency_unsafe"
  )
})
