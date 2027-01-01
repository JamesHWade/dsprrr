# Tests for task-local LM scoping, prompt history, and execution context (#198)

make_delayed_async_chat <- function(model_name, delay_s = 0.01) {
  chat <- new_test_chat(
    model = model_name,
    chat_structured = function(..., type = NULL) {
      list(answer = paste0(model_name, ":", paste(..., collapse = " ")))
    }
  )
  chat$chat_structured_async <- function(..., type = NULL) {
    prompt_text <- paste(..., collapse = " ")
    promises::promise(function(resolve, reject) {
      later::later(
        function() {
          resolve(list(answer = paste0(model_name, ":", prompt_text)))
        },
        delay = delay_s
      )
    })
  }
  chat
}

settle_promises <- function(timeout_s = 60) {
  deadline <- Sys.time() + timeout_s
  while (!later::loop_empty() && Sys.time() < deadline) {
    later::run_now(0.01)
  }
}

test_that("with_lm isolates concurrent interleaved promise chains without cross-talk", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  chat_a <- make_delayed_async_chat("model-a", delay_s = 0.03)
  chat_b <- make_delayed_async_chat("model-b", delay_s = 0.01)
  qa <- module(signature("question -> answer"))

  seen <- new.env(parent = emptyenv())

  p_a <- with_lm(chat_a, {
    run_async(qa, question = "a1", .cache = FALSE) |>
      promises::then(function(first) {
        seen$a_first <- first
        seen$a_scoped <- dsprrr:::get_scoped_lm()$get_model()
        run_async(qa, question = "a2", .cache = FALSE)
      }) |>
      promises::then(function(second) {
        seen$a_second <- second
        seen$a_scoped_end <- dsprrr:::get_scoped_lm()$get_model()
        second
      })
  })

  p_b <- with_lm(chat_b, {
    run_async(qa, question = "b1", .cache = FALSE) |>
      promises::then(function(first) {
        seen$b_first <- first
        seen$b_scoped <- dsprrr:::get_scoped_lm()$get_model()
        run_async(qa, question = "b2", .cache = FALSE)
      }) |>
      promises::then(function(second) {
        seen$b_second <- second
        seen$b_scoped_end <- dsprrr:::get_scoped_lm()$get_model()
        second
      })
  })

  # Synchronous exit restores outer scope immediately while promises are pending
  expect_null(dsprrr:::get_scoped_lm())

  all_done <- FALSE
  promises::promise_all(a = p_a, b = p_b) |>
    promises::then(function(res) {
      all_done <<- TRUE
    })
  settle_promises()

  expect_true(all_done)
  expect_identical(seen$a_scoped, "model-a")
  expect_identical(seen$a_scoped_end, "model-a")
  expect_match(seen$a_first$answer, "^model-a:")
  expect_match(seen$a_second$answer, "^model-a:")
  expect_identical(seen$b_scoped, "model-b")
  expect_identical(seen$b_scoped_end, "model-b")
  expect_match(seen$b_first$answer, "^model-b:")
  expect_match(seen$b_second$answer, "^model-b:")
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("with_lm and with_prompt_history isolate concurrent coro::async tasks", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("coro")
  local_reset_cache()
  clear_prompt_history()
  on.exit(clear_prompt_history(), add = TRUE)

  chat_a <- make_delayed_async_chat("coro-a", delay_s = 0.03)
  chat_b <- make_delayed_async_chat("coro-b", delay_s = 0.01)
  qa <- module(signature("question -> answer"))

  run_two_steps <- coro::async(function(prefix) {
    r1 <- await(run_async(qa, question = paste0(prefix, "-1"), .cache = FALSE))
    lm_mid <- dsprrr:::get_scoped_lm()$get_model()
    r2 <- await(run_async(qa, question = paste0(prefix, "-2"), .cache = FALSE))
    hist <- inspect_history(n = 10)
    last <- get_last_prompt()
    cost <- session_cost()
    list(
      r1 = r1,
      r2 = r2,
      lm_mid = lm_mid,
      hist = hist,
      last = last,
      cost = cost
    )
  })

  results <- new.env(parent = emptyenv())

  p_a <- with_prompt_history(with_lm(chat_a, run_two_steps("alpha")))
  p_b <- with_prompt_history(with_lm(chat_b, run_two_steps("beta")))

  promises::promise_all(a = p_a, b = p_b) |>
    promises::then(function(res) {
      results$a <- res$a
      results$b <- res$b
    })
  settle_promises()

  expect_identical(results$a$lm_mid, "coro-a")
  expect_identical(results$b$lm_mid, "coro-b")
  expect_equal(nrow(results$a$hist), 2L)
  expect_equal(nrow(results$b$hist), 2L)
  expect_true(all(results$a$hist$model == "coro-a"))
  expect_true(all(results$b$hist$model == "coro-b"))
  expect_match(results$a$last$prompt, "alpha-2")
  expect_match(results$b$last$prompt, "beta-2")
  expect_identical(results$a$cost$n_calls, 2L)
  expect_identical(results$b$cost$n_calls, 2L)

  # Global history was not polluted by task-local histories
  expect_equal(nrow(suppressMessages(inspect_history())), 0L)
})

test_that("local scopes isolate interleaved coroutines and the outer caller", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  skip_if_not_installed("coro")
  local_reset_cache()

  bind_chat <- function(chat) local_lm(chat, .env = parent.frame())
  task <- coro::async(function(id) {
    chat <- new_test_chat(model = id, chat_structured = \(...) {
      list(answer = id)
    })
    bind_chat(chat)
    local_prompt_history()
    qa <- module(signature("question -> answer"))
    run(qa, question = paste(id, "first"), .cache = FALSE)
    await(promises::promise_resolve(TRUE))

    previous <- get_last_prompt()$prompt
    second <- run(qa, question = paste(id, "second"), .cache = FALSE)
    list(
      previous = previous,
      answer = second$answer,
      models = inspect_history()$model
    )
  })

  outer <- new_test_chat(model = "outer")
  results <- NULL
  with_prompt_history({
    a <- with_lm(outer, task("a"))
    b <- task("b")
    expect_null(dsprrr:::get_scoped_lm())
    expect_equal(nrow(suppressMessages(inspect_history())), 0L)
    promises::promise_all(a = a, b = b) |>
      promises::then(function(value) {
        results <<- value
      })
    settle_promises()
    expect_null(dsprrr:::get_scoped_lm())
    expect_equal(nrow(suppressMessages(inspect_history())), 0L)
  })

  for (id in c("a", "b")) {
    expect_match(results[[id]]$previous, paste(id, "first"))
    expect_identical(results[[id]]$answer, id)
    expect_identical(results[[id]]$models, rep(id, 2L))
  }
})

test_that("with_lm and local_lm clean up automatically on error without manual reset", {
  mock_outer <- new_test_chat(model = "outer")
  mock_inner <- new_test_chat(model = "inner")

  expect_null(dsprrr:::get_scoped_lm())

  expect_error(
    with_lm(mock_outer, {
      expect_true(identical(dsprrr:::get_scoped_lm(), mock_outer))
      with_lm(mock_inner, {
        expect_true(identical(dsprrr:::get_scoped_lm(), mock_inner))
        stop("inner boom")
      })
    }),
    "inner boom"
  )
  expect_null(dsprrr:::get_scoped_lm())

  boom_fn <- function() {
    local_lm(mock_inner)
    expect_true(identical(dsprrr:::get_scoped_lm(), mock_inner))
    stop("local boom")
  }

  with_lm(mock_outer, {
    expect_error(boom_fn(), "local boom")
    expect_true(identical(dsprrr:::get_scoped_lm(), mock_outer))
  })
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("out-of-order context teardown pops only its own binding", {
  chat_a <- new_test_chat(model = "a")
  scoped_store <- dsprrr:::new_prompt_history_store()

  token_lm <- dsprrr:::dsprrr_context_push(list(scoped_lm = chat_a))
  on.exit(dsprrr:::dsprrr_context_pop(token_lm), add = TRUE)
  token_hist <- dsprrr:::dsprrr_context_push(
    list(prompt_history_store = scoped_store)
  )
  on.exit(dsprrr:::dsprrr_context_pop(token_hist), add = TRUE)

  expect_true(identical(dsprrr:::get_scoped_lm(), chat_a))
  expect_true(identical(dsprrr:::active_prompt_history_store(), scoped_store))

  # Pop the earlier binding first; the prompt history binding must survive
  dsprrr:::dsprrr_context_pop(token_lm)
  expect_null(dsprrr:::get_scoped_lm())
  expect_true(identical(dsprrr:::active_prompt_history_store(), scoped_store))

  dsprrr:::dsprrr_context_pop(token_hist)
  expect_true(identical(
    dsprrr:::active_prompt_history_store(),
    dsprrr:::.dsprrr_env
  ))
})

test_that("local_lm and local_prompt_history are captured by run_async after frame exit", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()
  clear_prompt_history()
  on.exit(clear_prompt_history(), add = TRUE)

  chat <- make_delayed_async_chat("captured-local", delay_s = 0.02)
  qa <- module(signature("question -> answer"))

  captured_store <- NULL
  launch <- function() {
    local_lm(chat)
    local_prompt_history()
    captured_store <<- dsprrr:::active_prompt_history_store()
    run_async(qa, question = "hello", .cache = FALSE)
  }

  p <- launch()
  # Both local_lm and local_prompt_history have exited synchronously
  expect_null(dsprrr:::get_scoped_lm())
  expect_true(identical(
    dsprrr:::active_prompt_history_store(),
    dsprrr:::.dsprrr_env
  ))

  resolved <- NULL
  p |>
    promises::then(function(val) {
      resolved <<- val
    })
  settle_promises()

  expect_match(resolved$answer, "^captured-local:")
  # Global history remains clean while the captured task store received the entry
  expect_equal(nrow(suppressMessages(inspect_history())), 0L)
  expect_length(captured_store$prompt_history, 1L)
  expect_identical(captured_store$prompt_history[[1L]]$model, "captured-local")
})

test_that("with_prompt_history isolates clear_prompt_history, session_cost, and max_entries", {
  local_reset_cache()
  clear_prompt_history()
  on.exit(clear_prompt_history(), add = TRUE)

  chat_global <- new_test_chat(
    model = "global-model",
    chat_structured = function(...) list(answer = "global")
  )
  chat_scoped <- new_test_chat(
    model = "scoped-model",
    chat_structured = function(...) list(answer = "scoped")
  )
  qa <- module(signature("question -> answer"))

  run(qa, question = "g1", .llm = chat_global, .cache = FALSE)
  expect_equal(nrow(inspect_history()), 1L)

  inner_result <- with_prompt_history(
    {
      expect_equal(nrow(suppressMessages(inspect_history())), 0L)
      run(qa, question = "s1", .llm = chat_scoped, .cache = FALSE)
      run(qa, question = "s2", .llm = chat_scoped, .cache = FALSE)
      run(qa, question = "s3", .llm = chat_scoped, .cache = FALSE)
      hist_before_clear <- inspect_history(n = 10)
      sitrep <- suppressMessages(dsprrr_sitrep())
      cleared <- suppressMessages(clear_prompt_history())
      list(
        hist = hist_before_clear,
        sitrep = sitrep,
        cleared = cleared,
        after_clear = nrow(suppressMessages(inspect_history()))
      )
    },
    max_entries = 2L
  )

  expect_equal(nrow(inner_result$hist), 2L)
  expect_match(inner_result$hist$prompt[1L], "s2")
  expect_match(inner_result$hist$prompt[2L], "s3")
  expect_identical(inner_result$sitrep$prompt_history_max, 2L)
  expect_identical(inner_result$cleared, 2L)
  expect_identical(inner_result$after_clear, 0L)

  # Global history was untouched by inner runs and inner clear_prompt_history()
  global_hist <- inspect_history(n = 10)
  expect_equal(nrow(global_hist), 1L)
  expect_identical(global_hist$model, "global-model")
})

test_that("with_prompt_history validates max_entries", {
  expect_error(
    with_prompt_history(1, max_entries = 0),
    "positive whole number"
  )
  expect_error(
    with_prompt_history(1, max_entries = -5),
    "positive whole number"
  )
  expect_error(
    with_prompt_history(1, max_entries = 1.5),
    "positive whole number"
  )
  expect_error(
    local_prompt_history(max_entries = NA_integer_),
    "positive whole number"
  )
})

test_that("Shiny reactive sessions isolate prompt history automatically", {
  skip_if_not_installed("shiny")
  local_reset_cache()
  clear_prompt_history()
  on.exit(clear_prompt_history(), add = TRUE)

  session_a <- shiny::MockShinySession$new()
  session_b <- shiny::MockShinySession$new()

  chat_a <- new_test_chat(
    model = "shiny-a",
    chat_structured = function(...) list(answer = "from-a")
  )
  chat_b <- new_test_chat(
    model = "shiny-b",
    chat_structured = function(...) list(answer = "from-b")
  )
  qa <- module(signature("question -> answer"))

  shiny::withReactiveDomain(session_a, {
    run(qa, question = "user-a-1", .llm = chat_a, .cache = FALSE)
  })
  shiny::withReactiveDomain(session_b, {
    run(qa, question = "user-b-1", .llm = chat_b, .cache = FALSE)
    run(qa, question = "user-b-2", .llm = chat_b, .cache = FALSE)
  })

  hist_a <- shiny::withReactiveDomain(session_a, inspect_history(n = 10))
  hist_b <- shiny::withReactiveDomain(session_b, inspect_history(n = 10))

  expect_equal(nrow(hist_a), 1L)
  expect_identical(hist_a$model, "shiny-a")
  expect_equal(nrow(hist_b), 2L)
  expect_true(all(hist_b$model == "shiny-b"))

  # Clearing session B does not touch session A
  shiny::withReactiveDomain(session_b, suppressMessages(clear_prompt_history()))
  expect_equal(
    nrow(shiny::withReactiveDomain(session_a, inspect_history(n = 10))),
    1L
  )
  expect_equal(
    nrow(shiny::withReactiveDomain(
      session_b,
      suppressMessages(inspect_history(n = 10))
    )),
    0L
  )
  # Global session history remains empty
  expect_equal(nrow(suppressMessages(inspect_history())), 0L)
})

test_that("dsprrr_sitrep reports scoped LM accurately", {
  withr::local_options(dsprrr.default_chat = NULL)
  clear_default_chat()
  mock_llm <- new_test_chat(model = "scoped-sitrep")

  status <- NULL
  output <- capture.output(
    {
      status <- with_lm(mock_llm, dsprrr_sitrep())
    },
    type = "message"
  )
  expect_true(status$has_default_chat)
  expect_identical(status$model, "scoped-sitrep")
  expect_match(paste(output, collapse = "\n"), "with_lm")
})

test_that("ReAct run_async propagates captured local_lm and prompt history into tools", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()
  clear_prompt_history()
  on.exit(clear_prompt_history(), add = TRUE)

  req_count <- 0L
  withr::local_options(
    httr2_mock = function(req) {
      req_count <<- req_count + 1L
      output <- if (req_count == 1L) {
        list(list(
          id = "fc_1",
          type = "function_call",
          status = "completed",
          call_id = "call_1",
          name = "inspect_scope",
          arguments = "{}"
        ))
      } else if (req_count == 2L) {
        list(list(
          id = "msg_1",
          type = "message",
          status = "completed",
          role = "assistant",
          content = list(list(
            type = "output_text",
            annotations = list(),
            logprobs = list(),
            text = "Done"
          ))
        ))
      } else {
        list(list(
          id = "msg_2",
          type = "message",
          status = "completed",
          role = "assistant",
          content = list(list(
            type = "output_text",
            annotations = list(),
            logprobs = list(),
            text = '{"answer":"42"}'
          ))
        ))
      }
      body <- list(
        id = paste0("resp_", req_count),
        object = "response",
        created_at = 1L,
        status = "completed",
        model = "react-scoped-model",
        output = output,
        usage = list(
          input_tokens = 5L,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = 2L,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = 7L
        )
      )
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      )
    }
  )

  observed <- new.env(parent = emptyenv())
  nested_mod <- module(signature("x -> y"))
  nested_chat <- new_test_chat(
    model = "nested-tool-model",
    chat_structured = function(...) list(y = "nested-ok")
  )
  scope_tool <- ellmer::tool(
    function() {
      observed$tool_scoped_lm <- dsprrr:::get_scoped_lm()$get_model()
      run(nested_mod, x = "hi", .llm = nested_chat, .cache = FALSE)
      "ok"
    },
    name = "inspect_scope",
    description = "Check active task-local context during tool execution",
    arguments = list()
  )

  react_chat <- ellmer::chat_openai(
    model = "react-scoped-model",
    credentials = function() "test-key"
  )
  agent <- react("question -> answer", tools = list(scope_tool))

  captured_store <- NULL
  launch <- function() {
    local_lm(react_chat)
    local_prompt_history()
    captured_store <<- dsprrr:::active_prompt_history_store()
    run_async(agent, question = "check scope")
  }

  p <- launch()
  expect_null(dsprrr:::get_scoped_lm())

  resolved <- NULL
  p |>
    promises::then(function(val) {
      resolved <<- val
    })
  settle_promises()

  expect_identical(resolved$answer, "42")
  expect_identical(observed$tool_scoped_lm, "react-scoped-model")
  # Both the nested tool run and the ReAct completion landed in captured_store
  expect_equal(length(captured_store$prompt_history), 2L)
  expect_equal(nrow(suppressMessages(inspect_history())), 0L)
})
