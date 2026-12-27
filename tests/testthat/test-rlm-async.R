# Tests for native async RLM execution and sync/async parity (#227)

rlm_async_test_settle <- function(promise) settle_promise(promise, timeout = 15)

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

test_that("both drivers commit assignments once across queries, tools and failed actions", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")

  exercise <- function(async) {
    effects <- character()
    record <- function(x) effects <<- c(effects, x)
    factory <- function() {
      record("start")
      runner <- r_code_runner(timeout = 10, persistent = TRUE)
      shutdown <- runner$shutdown
      override_test_chat_method(runner, "shutdown", function() {
        record("shutdown")
        shutdown()
      })
      runner
    }
    sub_chat <- function() {
      chat <- new_test_chat(
        clone = function(deep = TRUE) sub_chat(),
        chat = function(prompt, ...) {
          record(prompt)
          "one"
        }
      )
      chat$chat_async <- function(...) promises::promise_resolve(chat$chat(...))
      chat
    }
    actions <- c(
      "n <- 0L",
      "n <- n + 1L; seen <- note(llm_query('count')); cat(seen)",
      "n <- 99L; stop('rollback')",
      "n <- 101L; SUBMIT(answer = 1.5)",
      "SUBMIT(answer = n)"
    )
    i <- 0L
    chat <- rlm_async_mock_chat(function(prompt, type) {
      i <<- i + 1L
      list(reasoning = "Count", code = actions[[i]])
    })
    mod <- rlm_module(
      "q -> answer: integer",
      interpreter_factory = factory,
      tools = list(note = function(x) {
        record(paste("note", x))
        x
      }),
      sub_lm = sub_chat(),
      max_llm_calls = 1L,
      max_iterations = length(actions)
    )
    invoke <- if (async) run_async else run
    res <- invoke(
      mod,
      q = "?",
      .llm = chat,
      .cache = FALSE,
      .return_format = "structured"
    )
    if (async) {
      res <- promise_value(res)
    }
    history <- lapply(res$metadata$repl_history, function(entry) {
      entry[c("iteration", "code", "output", "success", "is_final")]
    })
    list(
      answer = res$output$answer,
      effects = effects,
      history = history,
      calls = res$metadata[c("action_calls", "llm_calls", "extraction_calls")]
    )
  }

  sync <- exercise(FALSE)
  expect_identical(exercise(TRUE), sync)
  expect_identical(sync$answer, 1L)
  expect_identical(sync$effects, c("start", "count", "note one", "shutdown"))
  expect_identical(
    vapply(sync$history, `[[`, logical(1), "success"),
    c(TRUE, TRUE, FALSE, FALSE, TRUE)
  )
  expect_equal(unlist(sync$calls, use.names = FALSE), c(5, 1, 0))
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
  expect_warning(
    sync <- run(
      mod,
      question = "Find answer",
      .llm = fallback_chat,
      .cache = FALSE,
      .return_format = "structured"
    ),
    "max_iterations"
  )
  expect_identical(outcome$value$output, sync$output)
  counters <- c("action_calls", "llm_calls", "extraction_calls")
  expect_identical(outcome$value$metadata[counters], sync$metadata[counters])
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

test_that("run_async RLM preserves custom predictor children, applies child runtime params, and isolates concurrent trace annotations", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. Custom module_fn() child predictors execute cleanly through run_async()
  custom_calls <- 0L
  base_rlm <- rlm_module(
    "tag -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 0L
  )
  custom_action <- module_fn(
    base_rlm$generate_action$signature,
    function(state) {
      custom_calls <<- custom_calls + 1L
      list(
        reasoning = "Custom fn action",
        code = "SUBMIT(answer = paste0('fn:', .context$tag))"
      )
    }
  )
  custom_rlm <- rlm_module(
    "tag -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 0L,
    generate_action = custom_action
  )
  custom_chat <- rlm_async_mock_chat(function(prompt, type) {
    stop("provider should not be called when custom generate_action submits")
  })
  custom_outcome <- rlm_async_test_settle(
    run_async(
      custom_rlm,
      tag = "hello",
      .llm = custom_chat,
      .return_format = "structured"
    )
  )
  expect_null(custom_outcome$error)
  expect_identical(custom_calls, 1L)
  expect_identical(custom_outcome$value$output, list(answer = "fn:hello"))

  # 2. Child PredictModule runtime params (e.g. temperature) are applied before chat_structured_async
  seen_temps <- numeric()
  child_param_rlm <- rlm_module(
    "tag -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 0L
  )
  child_param_rlm$generate_action$config$params <- list(temperature = 0.25)

  param_chat <- ellmer::chat_openai(
    credentials = function() "dummy-key",
    model = "gpt-6-luna"
  )
  attach_async_spy <- function(chat_obj) {
    orig_clone <- chat_obj$clone
    override_test_chat_method(chat_obj, "clone", function(deep = TRUE) {
      cloned <- orig_clone(deep = deep)
      attach_async_spy(cloned)
    })
    override_test_chat_method(
      chat_obj,
      "chat_structured_async",
      function(prompt, type, ...) {
        params_obj <- chat_obj$get_model_object()@params
        seen_temps <<- c(seen_temps, params_obj$temperature %||% NA_real_)
        promises::promise_resolve(list(
          reasoning = "done",
          code = "SUBMIT(answer = 'ok')"
        ))
      }
    )
    chat_obj
  }
  param_chat <- attach_async_spy(param_chat)

  param_outcome <- rlm_async_test_settle(
    run_async(
      child_param_rlm,
      tag = "check",
      .llm = param_chat,
      .return_format = "structured"
    )
  )
  expect_null(param_outcome$error)
  expect_equal(seen_temps, 0.25)

  # 3. Concurrent run_async calls annotate their own trace records (no last-trace race)
  conc_mod <- rlm_module(
    "tag -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 0L
  )
  conc_chat <- rlm_async_mock_chat(
    function(prompt, type) {
      list(
        reasoning = "submit tag",
        code = "SUBMIT(answer = .context$tag)"
      )
    },
    delay = 0.02
  )

  p_a <- run_async(
    conc_mod,
    tag = "alpha",
    .llm = conc_chat,
    .trace_context = list(request_id = "req-alpha"),
    .return_format = "structured"
  )
  p_b <- run_async(
    conc_mod,
    tag = "beta",
    .llm = conc_chat,
    .trace_context = list(request_id = "req-beta"),
    .return_format = "structured"
  )
  both <- rlm_async_test_settle(promises::promise_all(p_a, p_b))
  expect_null(both$error)
  expect_length(conc_mod$state$traces, 2L)

  # Each trace's trace_context must match its own output (alpha <-> req-alpha, beta <-> req-beta)
  trace_pairs <- vapply(
    conc_mod$state$traces,
    function(tr) {
      paste0(
        tr$output$answer,
        "::",
        tr$trace_context$request_id,
        "::",
        tr$backend
      )
    },
    character(1)
  )
  expect_setequal(
    trace_pairs,
    c("alpha::req-alpha::async", "beta::req-beta::async")
  )
})

test_that("run_async RLM keeps interpreter and llm_query() off the main event loop", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  events <- character()
  chat <- rlm_async_mock_chat(function(prompt, type) {
    list(
      reasoning = "sleep then query sub_lm then submit",
      code = 'Sys.sleep(0.25); sub <- llm_query("ping"); SUBMIT(answer = paste0("ok:", sub))'
    )
  })
  override_test_chat_method(chat, "chat_async", function(prompt, ...) {
    promises::promise(function(resolve, reject) {
      later::later(function() resolve("pong"), delay = 0.08)
    })
  })
  orig_clone <- chat$clone
  override_test_chat_method(chat, "clone", function(deep = TRUE) {
    cloned <- orig_clone(deep = deep)
    override_test_chat_method(cloned, "chat_async", function(prompt, ...) {
      promises::promise(function(resolve, reject) {
        later::later(function() resolve("pong"), delay = 0.08)
      })
    })
    cloned
  })

  mod <- rlm_module(
    "q -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 2L,
    max_llm_calls = 2L
  )

  p <- run_async(mod, q = "check non-blocking", .llm = chat)
  p <- promises::then(p, function(val) {
    events <<- c(events, "rlm_done")
    val
  })
  # Schedule an unrelated event-loop timer that must fire BEFORE the 0.25s Sys.sleep completes
  later::later(
    function() {
      events <<- c(events, "tick")
    },
    delay = 0.04
  )

  outcome <- rlm_async_test_settle(p)
  expect_null(outcome$error)
  expect_identical(outcome$value, list(answer = "ok:pong"))
  expect_identical(events, c("tick", "rlm_done"))
})

test_that("run_async RLM tears down invocation-owned runner when finalization throws", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  shutdown_called <- FALSE
  factory <- function() {
    runner <- r_code_runner(timeout = 10, persistent = TRUE)
    orig_shutdown <- runner$shutdown
    override_test_chat_method(runner, "shutdown", function() {
      shutdown_called <<- TRUE
      orig_shutdown()
    })
    runner
  }

  mod <- rlm_module(
    "q -> answer: string",
    interpreter_factory = factory,
    max_iterations = 2L,
    max_llm_calls = 0L
  )
  chat <- rlm_async_mock_chat(function(prompt, type) {
    list(reasoning = "submit", code = 'SUBMIT(answer = "done")')
  })

  testthat::local_mocked_bindings(
    rlm_finalize_invocation_phase = function(...) {
      cli::cli_abort(
        "forced finalization failure",
        class = "forced_finalize_err"
      )
    },
    .package = "dsprrr"
  )

  outcome <- rlm_async_test_settle(run_async(mod, q = "boom", .llm = chat))
  expect_s3_class(outcome$error, "forced_finalize_err")
  expect_true(shutdown_called)
})

test_that("run_async RLM fallback extraction honors calibrated with_decisions() settings", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  mod <- rlm_module(
    signature(
      inputs = list(input("q")),
      output_type = ellmer::type_object(
        urgent = ellmer::type_boolean("Is this issue urgent?")
      )
    ),
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    max_iterations = 1L,
    max_llm_calls = 0L
  )
  mod$extract <- mod$extract |>
    with_decisions(urgent = decision_bool(threshold = 0.8))

  seen_extract_type <- NULL
  chat <- rlm_async_mock_chat(function(prompt, type) {
    if ("code" %in% names(type@properties)) {
      list(reasoning = "no submit yet", code = "x <- 1")
    } else {
      seen_extract_type <<- type
      # Probability 0.65 is below custom threshold 0.8 -> must decode to FALSE
      list(urgent = list(probability = 0.65))
    }
  })

  outcome <- suppressWarnings(rlm_async_test_settle(
    run_async(
      mod,
      q = "minor ui glitch",
      .llm = chat,
      .return_format = "structured"
    )
  ))
  expect_null(outcome$error)
  expect_false(isTRUE(outcome$value$output$urgent))
  expect_identical(outcome$value$output, list(urgent = FALSE))
  expect_true(inherits(
    seen_extract_type@properties$urgent,
    "ellmer::TypeObject"
  ))
})

test_that("run_async RLM llm_query_batch honors dsprrr.rlm_batch_max_active concurrency bound", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))
  withr::local_options(list(dsprrr.rlm_batch_max_active = 2L))

  tracker <- new.env(parent = emptyenv())
  tracker$active <- 0L
  tracker$max_active <- 0L
  tracker$started <- 0L

  sub_chat <- new_test_chat()
  make_sub_clone <- function() {
    ch <- new_test_chat(clone = function(deep = TRUE) make_sub_clone())
    ch$chat_async <- function(prompt, ...) {
      tracker$active <- tracker$active + 1L
      tracker$started <- tracker$started + 1L
      if (tracker$active > tracker$max_active) {
        tracker$max_active <- tracker$active
      }
      # Vary delays so out-of-order completion also verifies order preservation
      idx <- tracker$started
      delay <- if (idx %% 2L == 1L) 0.06 else 0.02
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            tracker$active <- tracker$active - 1L
            resolve(paste0("ans:", trimws(prompt)))
          },
          delay = delay
        )
      })
    }
    ch
  }
  sub_chat <- make_sub_clone()

  action_step <- 0L
  main_chat <- rlm_async_mock_chat(function(prompt, type) {
    action_step <<- action_step + 1L
    if (action_step == 1L) {
      list(
        reasoning = "Run 5 batched sub-LM queries",
        code = "res <- llm_query_batched(paste0('item', 1:5)); SUBMIT(answer = paste(res, collapse = '|'))"
      )
    } else {
      list(reasoning = "fallback", code = "SUBMIT(answer = 'unexpected')")
    }
  })

  mod <- rlm_module(
    "q -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    sub_lm = sub_chat,
    max_iterations = 2L,
    max_llm_calls = 10L
  )

  outcome <- rlm_async_test_settle(
    run_async(mod, q = "batch", .llm = main_chat, .return_format = "structured")
  )
  expect_null(outcome$error)
  expect_identical(tracker$started, 5L)
  expect_lte(tracker$max_active, 2L)
  expect_gte(tracker$max_active, 2L)
  expect_identical(
    outcome$value$output,
    list(answer = "ans:item1|ans:item2|ans:item3|ans:item4|ans:item5")
  )
})

test_that("run_async RLM keeps async host tool spans open until promises settle", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("callr")
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  events <- list()
  local_lifecycle_listener(lifecycle_listener(
    callback = function(ev) {
      events[[length(events) + 1L]] <<- ev
    },
    components = "tool",
    include_payloads = TRUE
  ))

  ok_resolved <- FALSE
  fail_rejected <- FALSE
  tools <- list(
    async_ok = function(x) {
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            ok_resolved <<- TRUE
            resolve(paste0("ok:", x))
          },
          delay = 0.04
        )
      })
    },
    async_fail = function(x) {
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            fail_rejected <<- TRUE
            reject(simpleError("async tool exploded"))
          },
          delay = 0.04
        )
      })
    }
  )

  step <- 0L
  main_chat <- rlm_async_mock_chat(function(prompt, type) {
    step <<- step + 1L
    if (step == 1L) {
      list(
        reasoning = "Call async_ok and async_fail host tools",
        code = paste(
          "a <- async_ok('v1')",
          "b <- tryCatch(async_fail('v2'), error = function(e) conditionMessage(e))",
          "SUBMIT(answer = paste(a, b, sep = '|'))",
          sep = "\n"
        )
      )
    } else {
      list(reasoning = "fallback", code = "SUBMIT(answer = 'unexpected')")
    }
  })

  mod <- rlm_module(
    "q -> answer: string",
    interpreter_factory = function() {
      r_code_runner(timeout = 10, persistent = TRUE)
    },
    tools = tools,
    max_iterations = 2L
  )

  outcome <- rlm_async_test_settle(
    run_async(mod, q = "span-test", .llm = main_chat)
  )
  expect_null(outcome$error)
  expect_true(ok_resolved)
  expect_true(fail_rejected)
  expect_identical(outcome$value, list(answer = "ok:v1|async tool exploded"))

  ok_events <- Filter(
    function(e) identical(e$component_name, "async_ok"),
    events
  )
  fail_events <- Filter(
    function(e) identical(e$component_name, "async_fail"),
    events
  )

  ok_phases <- vapply(ok_events, `[[`, character(1), "phase")
  expect_identical(ok_phases, c("start", "end"))
  expect_identical(ok_events[[2L]]$payload$result, "ok:v1")
  expect_gte(ok_events[[2L]]$duration_ms, 20)

  fail_phases <- vapply(fail_events, `[[`, character(1), "phase")
  expect_identical(fail_phases, c("start", "error"))
  expect_identical(fail_events[[2L]]$status, "error")
  expect_true("simpleError" %in% fail_events[[2L]]$error$class)
  expect_gte(fail_events[[2L]]$duration_ms, 20)
})
