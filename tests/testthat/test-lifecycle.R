# Tests for the unified lifecycle event protocol (#195)

collect_lifecycle_events <- function(
  components = NULL,
  phases = NULL,
  include_payloads = FALSE,
  redact = NULL,
  name = "collector"
) {
  store <- new.env(parent = emptyenv())
  store$events <- list()
  listener <- lifecycle_listener(
    callback = function(event) {
      store$events[[length(store$events) + 1L]] <- event
    },
    components = components,
    phases = phases,
    include_payloads = include_payloads,
    redact = redact,
    name = name
  )
  list(listener = listener, store = store)
}

test_that("lifecycle_listener validates arguments and prints cleanly", {
  expect_error(lifecycle_listener("not a fn"), "must be a function")
  expect_error(
    lifecycle_listener(identity, components = "bogus"),
    "valid lifecycle component kinds"
  )
  expect_error(
    lifecycle_listener(identity, phases = "bogus"),
    "valid lifecycle phases"
  )
  expect_error(
    lifecycle_listener(identity, include_payloads = NA),
    "logical value"
  )
  expect_error(lifecycle_listener(identity, redact = 123), "must be a function")
  expect_error(lifecycle_listener(identity, name = ""), "non-empty string")
  expect_error(
    lifecycle_stream_status_listener("not a fn"),
    "must be a function"
  )

  lst <- lifecycle_listener(
    identity,
    components = c("module", "provider"),
    phases = c("start", "end"),
    include_payloads = TRUE,
    name = "audit"
  )
  expect_s3_class(lst, "dsprrr_lifecycle_listener")
  expect_no_error(capture.output(print(lst), type = "message"))
})

test_that("module, provider, and cache lifecycle events share stable schema and nesting", {
  local_reset_cache()
  configure_cache(enable = TRUE, enable_memory = TRUE, enable_disk = FALSE)
  on.exit(local_reset_cache(), add = TRUE)

  chat <- new_test_chat(
    model = "lifecycle-model",
    chat_structured = function(prompt, type, ...) {
      list(answer = paste0("reply:", prompt))
    }
  )
  mod <- module(signature("question -> answer"))
  col <- collect_lifecycle_events()

  res <- with_lifecycle_listener(col$listener, {
    run(mod, question = "hi", .llm = chat, .cache = FALSE)
  })
  expect_match(res$answer, "question: hi")

  events <- col$store$events
  expect_true(length(events) >= 5L)

  # Every event obeys the stable schema
  for (ev in events) {
    expect_s3_class(ev, "dsprrr_lifecycle_event")
    expect_identical(ev$schema_version, 1L)
    expect_true(is.character(ev$event_id) && nzchar(ev$event_id))
    expect_true(is.character(ev$call_id) && nzchar(ev$call_id))
    expect_true(is.character(ev$parent_id) && length(ev$parent_id) == 1L)
    expect_true(ev$component_kind %in% dsprrr:::LIFECYCLE_COMPONENT_KINDS)
    expect_true(ev$phase %in% dsprrr:::LIFECYCLE_PHASES)
    expect_s3_class(ev$timestamp, "POSIXct")
    expect_true(is.numeric(ev$duration_ms) && length(ev$duration_ms) == 1L)
    # Payloads omitted by default
    expect_null(ev$payload)
  }

  # Verify parent-child nesting: module -> cache & provider
  mod_start <- Filter(
    function(e) e$component_kind == "module" && e$phase == "start",
    events
  )[[1L]]
  mod_end <- Filter(
    function(e) e$component_kind == "module" && e$phase == "end",
    events
  )[[1L]]
  prov_start <- Filter(
    function(e) e$component_kind == "provider" && e$phase == "start",
    events
  )[[1L]]
  prov_end <- Filter(
    function(e) e$component_kind == "provider" && e$phase == "end",
    events
  )[[1L]]
  cache_ev <- Filter(function(e) e$component_kind == "cache", events)[[1L]]

  expect_identical(mod_start$call_id, mod_end$call_id)
  expect_true(is.na(mod_start$parent_id))
  expect_identical(mod_end$status, "ok")
  expect_gte(mod_end$duration_ms, 0)

  expect_identical(prov_start$parent_id, mod_start$call_id)
  expect_identical(prov_start$call_id, prov_end$call_id)
  expect_identical(prov_end$parent_id, mod_start$call_id)
  expect_gte(prov_end$duration_ms, 0)
  expect_identical(prov_end$usage$model, "lifecycle-model")

  expect_identical(cache_ev$parent_id, mod_start$call_id)
  expect_identical(cache_ev$status, "bypass")

  expect_no_error(capture.output(print(mod_end), type = "message"))
})

test_that("synchronous adapter text requests emit nested provider spans", {
  adapter <- JSONAdapter(use_native_structured_output = FALSE)
  mod <- module(signature("q -> answer"), config = list(adapter = adapter))
  response <- '{"answer":"ok"}'
  chat <- new_test_chat(model = "text-model", chat = function(...) response)
  collector <- collect_lifecycle_events(
    components = c("module", "provider"),
    include_payloads = TRUE
  )
  out <- with_lifecycle_listener(
    collector$listener,
    run(mod, q = "example", .llm = chat, .cache = FALSE)
  )
  expect_identical(out, list(answer = "ok"))
  events <- collector$store$events
  expect_identical(
    vapply(events, `[[`, character(1), "phase"),
    c("start", "start", "end", "end")
  )
  requests <- Filter(\(e) e$component_kind == "provider", events)
  expect_length(requests, 2L)
  expect_identical(requests[[1L]]$component_name, "chat")
  expect_identical(requests[[1L]]$parent_id, events[[1L]]$call_id)
  expect_identical(requests[[1L]]$call_id, requests[[2L]]$call_id)
  expect_match(requests[[1L]]$payload$prompt, "example")
  expect_identical(requests[[2L]]$payload$response, response)
  expect_identical(requests[[2L]]$usage$model, "text-model")
})

test_that("synchronous adapter provider errors close the text request span", {
  mod <- module(
    signature("q -> answer"),
    config = list(adapter = ChatAdapter())
  )
  chat <- new_test_chat(chat = function(...) stop("text request failed"))
  collector <- collect_lifecycle_events(components = "provider")
  expect_error(
    with_lifecycle_listener(
      collector$listener,
      run(mod, q = "example", .llm = chat, .cache = FALSE)
    ),
    "text request failed"
  )
  events <- collector$store$events
  expect_identical(
    vapply(events, `[[`, character(1), "phase"),
    c("start", "error")
  )
  expect_identical(events[[1L]]$call_id, events[[2L]]$call_id)
  expect_identical(events[[2L]]$status, "error")
})

test_that("pipeline steps nest under parent pipeline module span", {
  local_reset_cache()
  step1 <- module_fn("text -> upper", function(text) {
    list(upper = toupper(text))
  })
  step2 <- module_fn("upper -> reply", function(upper) {
    list(reply = paste0("!", upper, "!"))
  })
  pipe <- step1 %>>% step2

  col <- collect_lifecycle_events()
  res <- with_lifecycle_listener(col$listener, run(pipe, text = "hello"))
  expect_identical(res$reply, "!HELLO!")

  events <- col$store$events
  mod_start <- Filter(
    function(e) e$component_kind == "module" && e$phase == "start",
    events
  )[[1L]]
  step_starts <- Filter(
    function(e) e$component_kind == "pipeline_step" && e$phase == "start",
    events
  )
  step_ends <- Filter(
    function(e) e$component_kind == "pipeline_step" && e$phase == "end",
    events
  )

  expect_length(step_starts, 2L)
  expect_length(step_ends, 2L)
  expect_identical(step_starts[[1L]]$parent_id, mod_start$call_id)
  expect_identical(step_starts[[2L]]$parent_id, mod_start$call_id)
  expect_identical(step_starts[[1L]]$attributes$step, 1L)
  expect_identical(step_starts[[2L]]$attributes$step, 2L)
  expect_identical(step_starts[[1L]]$call_id, step_ends[[1L]]$call_id)
  expect_identical(step_starts[[2L]]$call_id, step_ends[[2L]]$call_id)
})

test_that("evaluation emits nested evaluation, epoch, and example events", {
  local_reset_cache()
  mod <- module_fn("x -> y", function(x) list(y = toupper(x)))
  df <- tibble::tibble(x = c("a", "b"), y = c("A", "B"))
  col <- collect_lifecycle_events()

  ev_res <- with_lifecycle_listener(col$listener, {
    suppressWarnings(evaluate(
      mod,
      df,
      metric = metric_exact_match(field = "y"),
      epochs = 2L,
      .progress = FALSE
    ))
  })
  expect_equal(ev_res$mean_score, 1)

  events <- col$store$events
  eval_start <- Filter(
    function(e) e$component_kind == "evaluation" && e$phase == "start",
    events
  )[[1L]]
  eval_end <- Filter(
    function(e) e$component_kind == "evaluation" && e$phase == "end",
    events
  )[[1L]]
  epoch_starts <- Filter(
    function(e) e$component_kind == "evaluation_epoch" && e$phase == "start",
    events
  )
  example_events <- Filter(
    function(e) e$component_kind == "evaluation_example",
    events
  )

  expect_identical(eval_start$call_id, eval_end$call_id)
  expect_equal(eval_end$attributes$mean_score, 1)
  expect_length(epoch_starts, 2L)
  expect_identical(epoch_starts[[1L]]$parent_id, eval_start$call_id)
  expect_identical(epoch_starts[[2L]]$parent_id, eval_start$call_id)
  expect_length(example_events, 4L)
  expect_identical(
    example_events[[1L]]$parent_id,
    epoch_starts[[1L]]$call_id
  )
  expect_identical(
    example_events[[3L]]$parent_id,
    epoch_starts[[2L]]$call_id
  )
})

test_that("optimizer compilation and trial lifecycle events nest cleanly", {
  local_reset_cache()
  mod <- module(signature("x -> y"))
  trainset <- tibble::tibble(x = c("a", "b"), y = c("A", "B"))
  col <- collect_lifecycle_events()

  compiled <- with_lifecycle_listener(col$listener, {
    compile(mod, LabeledFewShot(k = 2L), trainset)
  })
  expect_true(compiled$is_compiled())

  opt_starts <- Filter(
    function(e) e$component_kind == "optimizer" && e$phase == "start",
    col$store$events
  )
  opt_ends <- Filter(
    function(e) e$component_kind == "optimizer" && e$phase == "end",
    col$store$events
  )
  expect_length(opt_starts, 1L)
  expect_length(opt_ends, 1L)
  expect_identical(opt_starts[[1L]]$call_id, opt_ends[[1L]]$call_id)

  # Direct trial lifecycle events (start -> complete / fail) plus nested eval_program trial
  col_trial <- collect_lifecycle_events(components = "optimizer_trial")
  with_lifecycle_listener(col_trial$listener, {
    tr <- create_trial("demo-opt", params = list(k = 2L))
    tr <- dsprrr:::start_trial(tr)
    eval_res <- eval_program(
      module_fn("x -> y", function(x) list(y = toupper(x))),
      trainset,
      metric = metric_exact_match(field = "y")
    )
    complete_trial(tr, eval_res)

    tr_fail <- create_trial("demo-opt", params = list(k = 9L))
    tr_fail <- dsprrr:::start_trial(tr_fail)
    dsprrr:::fail_trial(tr_fail, "budget exhausted")
  })

  trial_events <- col_trial$store$events
  expect_length(trial_events, 6L)
  logged_trials <- Filter(
    function(e) !is.null(e$attributes$trial_id),
    trial_events
  )
  eval_trials <- Filter(
    function(e) is.null(e$attributes$trial_id),
    trial_events
  )
  expect_length(logged_trials, 4L)
  expect_length(eval_trials, 2L)
  expect_identical(
    vapply(logged_trials, `[[`, character(1), "phase"),
    c("start", "end", "start", "error")
  )
  expect_identical(logged_trials[[1L]]$call_id, logged_trials[[2L]]$call_id)
  expect_identical(logged_trials[[3L]]$call_id, logged_trials[[4L]]$call_id)
  expect_equal(logged_trials[[2L]]$attributes$mean_score, 1)
  expect_identical(logged_trials[[4L]]$error$message, "dsprrr operation failed")
  expect_null(logged_trials[[4L]]$payload)
  expect_identical(
    vapply(eval_trials, `[[`, character(1), "phase"),
    c("start", "end")
  )
  expect_identical(eval_trials[[1L]]$call_id, eval_trials[[2L]]$call_id)
})

test_that("module instance listeners work without global state and do not double-fire", {
  local_reset_cache()
  mod <- module_fn("text -> out", function(text) {
    list(out = paste0("ok:", text))
  })
  inst_col <- collect_lifecycle_events()
  scoped_col <- collect_lifecycle_events()

  remove_fn <- mod$add_listener(inst_col$listener)
  expect_length(mod$get_listeners(), 1L)

  # Program artifact remains cleanly serializable on PredictModule with listeners attached
  pred_mod <- module(signature("text -> out"))
  pred_mod$add_listener(inst_col$listener)
  expect_no_error(program_artifact(pred_mod))

  res <- with_lifecycle_listener(scoped_col$listener, {
    run(mod, text = "alpha")
  })
  expect_identical(res$out, "ok:alpha")
  expect_length(inst_col$store$events, 2L)
  expect_length(scoped_col$store$events, 2L)

  # Passing the exact same listener both on instance and scope must not double-fire
  inst_col$store$events <- list()
  with_lifecycle_listener(inst_col$listener, run(mod, text = "beta"))
  expect_length(inst_col$store$events, 2L)

  # Remover detaches cleanly
  expect_true(remove_fn())
  expect_length(mod$get_listeners(), 0L)
  inst_col$store$events <- list()
  run(mod, text = "gamma")
  expect_length(inst_col$store$events, 0L)

  mod$add_listener(inst_col$listener)
  expect_identical(mod$clear_listeners(), 1L)
  expect_length(mod$get_listeners(), 0L)
})

test_that("listener errors warn but never alter results or block sibling listeners", {
  local_reset_cache()
  mod <- module_fn("x -> y", function(x) list(y = paste0("done:", x)))

  bad_listener <- lifecycle_listener(
    callback = function(event) stop("listener exploded"),
    name = "bad_cb"
  )
  bad_redactor <- lifecycle_listener(
    callback = function(event) NULL,
    include_payloads = TRUE,
    redact = function(value, field, event) stop("redactor exploded"),
    name = "bad_redactor"
  )
  good_col <- collect_lifecycle_events(name = "good_cb")

  warnings_seen <- character()
  res <- withCallingHandlers(
    with_lifecycle_listener(
      list(bad_listener, bad_redactor, good_col$listener),
      run(mod, x = "safe")
    ),
    dsprrr_lifecycle_listener_warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_true(length(warnings_seen) >= 2L)
  expect_true(any(grepl("listener exploded", warnings_seen, fixed = TRUE)))
  expect_true(any(grepl("redactor exploded", warnings_seen, fixed = TRUE)))
  expect_identical(res$y, "done:safe")
  expect_length(good_col$store$events, 2L)
})

test_that("payloads are opt-in and redacted by default", {
  local_reset_cache()
  mod <- module_fn(
    "text, api_key -> reply, secret_token",
    function(text, api_key) {
      list(
        reply = paste0("token sk-1234567890abcdef and ", strrep("z", 700)),
        secret_token = "top-secret-value"
      )
    }
  )

  no_payload <- collect_lifecycle_events(include_payloads = FALSE)
  with_payload <- collect_lifecycle_events(include_payloads = TRUE)
  custom_redact <- collect_lifecycle_events(
    include_payloads = TRUE,
    redact = function(value, field, event) list(summary = "custom-redacted")
  )

  with_lifecycle_listener(
    list(no_payload$listener, with_payload$listener, custom_redact$listener),
    run(mod, text = "Bearer supersecrettoken123", api_key = "my-raw-key")
  )

  expect_null(no_payload$store$events[[1L]]$payload)
  expect_null(no_payload$store$events[[2L]]$payload)

  start_payload <- with_payload$store$events[[1L]]$payload
  end_payload <- with_payload$store$events[[2L]]$payload
  expect_identical(start_payload$inputs$api_key, "[REDACTED]")
  expect_identical(start_payload$inputs$text, "[REDACTED]")
  expect_identical(end_payload$output$secret_token, "[REDACTED]")
  expect_false(grepl(
    "sk-1234567890abcdef",
    end_payload$output$reply,
    fixed = TRUE
  ))
  expect_match(end_payload$output$reply, "\\[REDACTED\\]")
  expect_true(nchar(end_payload$output$reply) <= 503L)

  expect_identical(
    custom_redact$store$events[[1L]]$payload,
    list(summary = "custom-redacted")
  )
})

test_that("suspended coroutines keep local listeners private", {
  skip_if_not_installed("coro")
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  mod <- module_fn("x -> y", \(x) list(y = x))
  first <- collect_lifecycle_events(phases = "start")
  second <- collect_lifecycle_events(phases = "start")
  launch <- coro::async(function(listener, id) {
    local_lifecycle_listener(listener)
    await(promises::promise_resolve(TRUE))
    run(mod, x = id, .trace_context = list(task = id))
  })
  a <- launch(first$listener, "a")
  b <- launch(second$listener, "b")
  run(mod, x = "outer")
  expect_length(first$store$events, 0L)
  expect_length(second$store$events, 0L)

  done <- FALSE
  promises::promise_all(a, b) |>
    promises::then(function(value) {
      done <<- TRUE
    })
  deadline <- Sys.time() + 60
  while (!done && Sys.time() < deadline) {
    later::run_now(0.01)
  }
  expect_true(done)
  expect_length(first$store$events, 1L)
  expect_length(second$store$events, 1L)
  expect_identical(first$store$events[[1L]]$attributes$trace_context$task, "a")
  expect_identical(second$store$events[[1L]]$attributes$trace_context$task, "b")
})

test_that("async lifecycle listeners stay isolated and preserve parent-child nesting", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  make_async_chat <- function(label, delay_s) {
    chat <- new_test_chat(model = label)
    chat$chat_structured_async <- function(..., type = NULL) {
      promises::promise(function(resolve, reject) {
        later::later(
          function() resolve(list(answer = paste0(label, ":ok"))),
          delay = delay_s
        )
      })
    }
    chat
  }

  qa <- module(signature("question -> answer"))
  adapted <- module(qa$signature, config = list(adapter = JSONAdapter()))
  col_a <- collect_lifecycle_events(name = "task_a")
  col_b <- collect_lifecycle_events(name = "task_b")

  p_a <- with_lifecycle_listener(
    col_a$listener,
    run_async(
      qa,
      question = "a",
      .llm = make_async_chat("async-a", 0.03),
      .cache = FALSE
    )
  )
  p_b <- with_lifecycle_listener(
    col_b$listener,
    run_async(
      adapted,
      question = "b",
      .llm = make_async_chat("async-b", 0.01),
      .cache = FALSE
    )
  )

  done <- FALSE
  promises::promise_all(a = p_a, b = p_b) |>
    promises::then(function(res) {
      done <<- TRUE
    })
  deadline <- Sys.time() + 60
  while (!later::loop_empty() && Sys.time() < deadline) {
    later::run_now(0.01)
  }

  expect_true(done)

  check_task_tree <- function(events, expected_model) {
    mod_starts <- Filter(
      function(e) e$component_kind == "module" && e$phase == "start",
      events
    )
    mod_ends <- Filter(
      function(e) e$component_kind == "module" && e$phase == "end",
      events
    )
    prov_starts <- Filter(
      function(e) e$component_kind == "provider" && e$phase == "start",
      events
    )
    prov_ends <- Filter(
      function(e) e$component_kind == "provider" && e$phase == "end",
      events
    )
    expect_length(mod_starts, 1L)
    expect_length(mod_ends, 1L)
    expect_length(prov_starts, 1L)
    expect_length(prov_ends, 1L)
    expect_identical(mod_starts[[1L]]$call_id, mod_ends[[1L]]$call_id)
    expect_identical(prov_starts[[1L]]$parent_id, mod_starts[[1L]]$call_id)
    expect_identical(prov_ends[[1L]]$parent_id, mod_starts[[1L]]$call_id)
    expect_identical(prov_starts[[1L]]$call_id, prov_ends[[1L]]$call_id)
    expect_identical(prov_ends[[1L]]$usage$model, expected_model)
  }

  check_task_tree(col_a$store$events, "async-a")
  check_task_tree(col_b$store$events, "async-b")
})

test_that("async adapter retries close each provider span under the same module", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  mod <- module(
    signature("q -> answer"),
    config = list(adapter = JSONAdapter())
  )
  chat <- new_test_chat()
  chat$chat_async <- function(...) promises::promise_resolve('{"answer":"ok"}')
  for (reject in c(TRUE, FALSE)) {
    chat$chat_structured_async <- function(...) {
      if (reject) {
        return(promises::promise_reject(simpleError("native request failed")))
      }
      stop("native launch failed")
    }
    collector <- collect_lifecycle_events(components = c("module", "provider"))
    result <- NULL
    pending <- with_lifecycle_listener(
      collector$listener,
      run_async(mod, q = "test", .llm = chat, .cache = FALSE)
    )
    promises::then(pending, function(value) {
      result <<- value
    })
    deadline <- Sys.time() + 60
    while (is.null(result) && Sys.time() < deadline) {
      later::run_now(0.01)
    }
    expect_identical(result, list(answer = "ok"))
    events <- collector$store$events
    expect_identical(
      vapply(events, `[[`, character(1), "phase"),
      c("start", "start", "error", "start", "end", "end")
    )
    requests <- Filter(\(e) e$component_kind == "provider", events)
    expect_identical(
      vapply(requests, `[[`, character(1), "component_name"),
      rep(c("chat_structured_async", "chat_async"), each = 2L)
    )
    expect_identical(
      vapply(requests, `[[`, character(1), "parent_id"),
      rep(events[[1L]]$call_id, 4L)
    )
    ids <- vapply(requests, `[[`, character(1), "call_id")
    expect_identical(ids, rep(unique(ids), each = 2L))
  }
})

test_that("run_stream adapts on_status through unified lifecycle events", {
  local_reset_cache()
  chat <- new_test_chat(
    chat_structured = function(...) list(answer = "42", confidence = "high")
  )
  mod <- module(signature("question -> answer, confidence"))

  col <- collect_lifecycle_events()
  status_types <- character()

  res <- with_lifecycle_listener(col$listener, {
    run_stream(
      mod,
      question = "life?",
      .llm = chat,
      listeners = stream_listener("answer", function(x) NULL),
      on_status = function(ev) {
        status_types <<- c(status_types, ev$type)
      }
    )
  })

  expect_identical(res$answer, "42")
  expect_identical(status_types, c("step_start", "field_complete", "step_end"))

  stream_events <- Filter(
    function(e) e$component_kind == "stream",
    col$store$events
  )
  mod_start <- Filter(
    function(e) e$component_kind == "module" && e$phase == "start",
    col$store$events
  )[[1L]]

  expect_length(stream_events, 3L)
  expect_identical(
    vapply(stream_events, `[[`, character(1), "status"),
    c("step_start", "field_complete", "step_end")
  )
  expect_true(all(vapply(
    stream_events,
    function(e) identical(e$parent_id, mod_start$call_id),
    logical(1)
  )))
})

test_that("errors in modules emit error phase with structured condition details", {
  local_reset_cache()
  failing <- module_fn("x -> y", function(x) {
    cli::cli_abort("intentional module boom", class = "custom_boom_error")
  })
  col <- collect_lifecycle_events()

  expect_error(
    with_lifecycle_listener(col$listener, run(failing, x = "a")),
    class = "custom_boom_error"
  )

  events <- col$store$events
  expect_length(events, 2L)
  expect_identical(events[[1L]]$phase, "start")
  expect_identical(events[[2L]]$phase, "error")
  expect_identical(events[[2L]]$status, "error")
  expect_identical(events[[1L]]$call_id, events[[2L]]$call_id)
  expect_identical(events[[2L]]$error$message, "dsprrr operation failed")
  expect_true("custom_boom_error" %in% events[[2L]]$error$class)
})

test_that("only opted-in listeners receive redacted error details", {
  failing <- module_fn("x -> y", function(x) {
    stop("Cannot process ", x)
  })
  basic <- collect_lifecycle_events(phases = "error")
  details <- collect_lifecycle_events(phases = "error", include_payloads = TRUE)
  custom <- collect_lifecycle_events(
    phases = "error",
    include_payloads = TRUE,
    redact = function(value, field, event) {
      list(summary = event$error$message)
    }
  )
  expect_error(
    with_lifecycle_listener(
      list(basic$listener, details$listener, custom$listener),
      run(failing, x = "private prompt Bearer exampletoken123456789")
    ),
    "private prompt Bearer exampletoken123456789"
  )

  event <- basic$store$events[[1L]]
  expect_null(event$payload)
  expect_identical(event$error$message, "dsprrr operation failed")
  expect_identical(
    details$store$events[[1L]]$payload$error_message,
    "Cannot process private prompt [REDACTED]"
  )
  expect_identical(
    custom$store$events[[1L]]$payload,
    list(summary = "dsprrr operation failed")
  )
})

test_that("cache miss, store, and hit emit lifecycle events nested under module", {
  local_reset_cache()
  configure_cache(enable = TRUE, enable_memory = TRUE, enable_disk = FALSE)
  on.exit(local_reset_cache(), add = TRUE)

  calls <- 0L
  chat <- ellmer::chat_openai(
    model = "gpt-6-luna",
    credentials = function() "test-key"
  )
  # Use httr2 mock so ellmer's real Chat replayable turns exercise full cache
  withr::local_options(
    httr2_mock = function(req) {
      calls <<- calls + 1L
      body <- list(
        id = paste0("resp_", calls),
        object = "response",
        created_at = 1L,
        status = "completed",
        model = "gpt-6-luna",
        output = list(list(
          id = "msg_1",
          type = "message",
          status = "completed",
          role = "assistant",
          content = list(list(
            type = "output_text",
            annotations = list(),
            logprobs = list(),
            text = '{"answer":"4"}'
          ))
        )),
        usage = list(
          input_tokens = 10L,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = 2L,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = 12L
        )
      )
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      )
    }
  )

  mod <- module(signature("question -> answer"))
  col <- collect_lifecycle_events()

  with_lifecycle_listener(col$listener, {
    r1 <- run(mod, question = "2+2", .llm = chat$clone(), .cache = TRUE)
    r2 <- suppressMessages(
      run(mod, question = "2+2", .llm = chat$clone(), .cache = TRUE)
    )
  })

  expect_identical(r1$answer, "4")
  expect_identical(r2$answer, "4")
  expect_identical(calls, 1L)

  cache_events <- Filter(
    function(e) e$component_kind == "cache",
    col$store$events
  )
  cache_statuses <- vapply(cache_events, `[[`, character(1), "status")
  expect_identical(cache_statuses, c("miss", "store", "hit"))

  mod_starts <- Filter(
    function(e) e$component_kind == "module" && e$phase == "start",
    col$store$events
  )
  expect_length(mod_starts, 2L)
  expect_identical(cache_events[[1L]]$parent_id, mod_starts[[1L]]$call_id)
  expect_identical(cache_events[[2L]]$parent_id, mod_starts[[1L]]$call_id)
  expect_identical(cache_events[[3L]]$parent_id, mod_starts[[2L]]$call_id)
})

test_that("text ReAct closes the tool span and propagates an interrupt", {
  interrupt <- structure(
    list(message = "tool interrupted", call = NULL),
    class = c("test_interrupt", "interrupt", "condition")
  )
  tool <- ellmer::tool(
    function(x) stop(interrupt),
    name = "lookup",
    description = "Look up a value",
    arguments = list(x = ellmer::type_string())
  )
  agent <- react(
    "question -> answer",
    tools = list(tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )
  chat <- new_test_chat(
    chat = \(...) 'Thought: Look up\nAction: lookup\nAction Input: {"x":"a"}'
  )
  col <- collect_lifecycle_events(components = "tool")
  caught <- tryCatch(
    with_lifecycle_listener(
      col$listener,
      run(agent, question = "Find a", .llm = chat, .cache = FALSE)
    ),
    interrupt = identity
  )

  expect_identical(caught, interrupt)
  events <- col$store$events
  expect_identical(
    vapply(events, `[[`, character(1), "phase"),
    c("start", "end")
  )
  expect_identical(
    vapply(events, `[[`, character(1), "status"),
    c("running", "interrupted")
  )
  expect_length(unique(vapply(events, `[[`, character(1), "call_id")), 1L)
})

test_that("ReAct tool calls emit nested tool lifecycle spans", {
  local_reset_cache()
  req_count <- 0L
  chat <- ellmer::chat_openai(
    model = "gpt-6-luna",
    credentials = function() "test-key"
  )
  withr::local_options(
    httr2_mock = function(req) {
      req_count <<- req_count + 1L
      output <- if (req_count == 1L) {
        list(list(
          id = "fc_1",
          type = "function_call",
          status = "completed",
          call_id = "call_1",
          name = "double_it",
          arguments = '{"n":21}'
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
            text = "The answer is 42."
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
        model = "gpt-6-luna",
        output = output,
        usage = list(
          input_tokens = 10L,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = 4L,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = 14L
        )
      )
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      )
    }
  )

  double_tool <- ellmer::tool(
    function(n) as.character(as.numeric(n) * 2),
    name = "double_it",
    description = "Double a number",
    arguments = list(n = ellmer::type_number("Number"))
  )
  agent <- react("question -> answer", tools = list(double_tool))
  col <- collect_lifecycle_events(include_payloads = TRUE)

  res <- with_lifecycle_listener(
    col$listener,
    run(agent, question = "What is 21 * 2?", .llm = chat)
  )
  expect_identical(res$answer, "42")

  tool_starts <- Filter(
    function(e) e$component_kind == "tool" && e$phase == "start",
    col$store$events
  )
  tool_ends <- Filter(
    function(e) e$component_kind == "tool" && e$phase == "end",
    col$store$events
  )
  expect_length(tool_starts, 1L)
  expect_length(tool_ends, 1L)
  expect_identical(tool_starts[[1L]]$component_name, "double_it")
  expect_identical(tool_starts[[1L]]$call_id, tool_ends[[1L]]$call_id)
  expect_false(is.na(tool_starts[[1L]]$parent_id))
  expect_gte(tool_ends[[1L]]$duration_ms, 0)
})

test_that("listener error isolation holds even when options(warn = 2) is active", {
  local_reset_cache()
  withr::local_options(warn = 2)

  failing <- lifecycle_listener(
    function(e) stop("callback boom"),
    name = "failing"
  )
  sibling_events <- list()
  healthy <- lifecycle_listener(
    function(e) {
      sibling_events[[length(sibling_events) + 1L]] <<- e
    },
    name = "healthy"
  )

  mod <- module_fn("x -> y", function(x) list(y = paste0("ok:", x)))
  res <- with_lifecycle_listener(
    list(failing, healthy),
    run(mod, x = "hi")
  )

  expect_identical(res$y, "ok:hi")
  expect_true(length(sibling_events) >= 2L)
})

test_that("batch run() lifecycle end events aggregate token usage and cost across all rows", {
  local_reset_cache()

  call_n <- 0L
  make_chat <- function() {
    ellmer::chat_openai(
      model = "gpt-4o-mini",
      credentials = function() "test-key"
    )
  }
  withr::local_options(
    httr2_mock = function(req) {
      call_n <<- call_n + 1L
      in_tok <- if (call_n %% 2L == 1L) 10L else 15L
      out_tok <- if (call_n %% 2L == 1L) 3L else 5L
      body <- list(
        id = paste0("resp_batch_", call_n),
        object = "response",
        created_at = 1L,
        status = "completed",
        model = "gpt-4o-mini",
        output = list(list(
          id = "msg_1",
          type = "message",
          status = "completed",
          role = "assistant",
          content = list(list(
            type = "output_text",
            annotations = list(),
            logprobs = list(),
            text = '{"answer":"ok"}'
          ))
        )),
        usage = list(
          input_tokens = in_tok,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = out_tok,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = in_tok + out_tok
        )
      )
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      )
    }
  )

  mod <- module(signature("question -> answer"))

  # 1. Structured batch run()
  col_struct <- collect_lifecycle_events()
  res_struct <- with_lifecycle_listener(
    col_struct$listener,
    run(
      mod,
      question = c("q1", "q2"),
      .llm = make_chat(),
      .return_format = "structured",
      .cache = FALSE,
      .progress = FALSE
    )
  )
  expect_s3_class(res_struct, "dsprrr_batch_result")
  expected_cost <- res_struct[[1L]]$metadata$cost +
    res_struct[[2L]]$metadata$cost
  expect_true(
    is.numeric(expected_cost) && !is.na(expected_cost) && expected_cost > 0
  )
  end_struct <- Filter(
    function(e) e$component_kind == "module" && e$phase == "end",
    col_struct$store$events
  )[[1L]]
  expect_identical(end_struct$usage$tokens_in, 25L)
  expect_identical(end_struct$usage$tokens_out, 8L)
  expect_equal(end_struct$usage$cost, expected_cost)
  expect_identical(end_struct$usage$model, "gpt-4o-mini")
  expect_identical(end_struct$usage$provider, "OpenAI")

  # 2. Simple batch run()
  col_simple <- collect_lifecycle_events()
  res_simple <- with_lifecycle_listener(
    col_simple$listener,
    run(
      mod,
      question = c("q3", "q4"),
      .llm = make_chat(),
      .return_format = "simple",
      .cache = FALSE,
      .progress = FALSE
    )
  )
  expect_length(res_simple, 2L)
  end_simple <- Filter(
    function(e) e$component_kind == "module" && e$phase == "end",
    col_simple$store$events
  )[[1L]]
  expect_identical(end_simple$usage$tokens_in, 25L)
  expect_identical(end_simple$usage$tokens_out, 8L)
  expect_equal(end_simple$usage$cost, expected_cost)
  expect_identical(end_simple$usage$model, "gpt-4o-mini")
  expect_identical(end_simple$usage$provider, "OpenAI")

  # 3. Direct $run() on Module (structured and simple)
  col_method_struct <- collect_lifecycle_events()
  with_lifecycle_listener(
    col_method_struct$listener,
    mod$run(
      question = c("q5", "q6"),
      .llm = make_chat(),
      .return_format = "structured",
      .cache = FALSE,
      .progress = FALSE
    )
  )
  end_method_struct <- Filter(
    function(e) e$component_kind == "module" && e$phase == "end",
    col_method_struct$store$events
  )[[1L]]
  expect_identical(end_method_struct$usage$tokens_in, 25L)
  expect_identical(end_method_struct$usage$tokens_out, 8L)
  expect_equal(end_method_struct$usage$cost, expected_cost)

  col_method_simple <- collect_lifecycle_events()
  with_lifecycle_listener(
    col_method_simple$listener,
    mod$run(
      question = c("q7", "q8"),
      .llm = make_chat(),
      .return_format = "simple",
      .cache = FALSE,
      .progress = FALSE
    )
  )
  end_method_simple <- Filter(
    function(e) e$component_kind == "module" && e$phase == "end",
    col_method_simple$store$events
  )[[1L]]
  expect_identical(end_method_simple$usage$tokens_in, 25L)
  expect_identical(end_method_simple$usage$tokens_out, 8L)
  expect_equal(end_method_simple$usage$cost, expected_cost)

  # 4. Mixed cache miss + hit batch preserves known cost and marks mixed cache
  col_mixed <- collect_lifecycle_events()
  res_mixed <- with_lifecycle_listener(
    col_mixed$listener,
    run(
      mod,
      question = c("cached_q", "cached_q"),
      .llm = make_chat(),
      .return_format = "structured",
      .cache = TRUE,
      .progress = FALSE
    )
  )
  end_mixed <- Filter(
    function(e) e$component_kind == "module" && e$phase == "end",
    col_mixed$store$events
  )[[1L]]
  expect_identical(end_mixed$usage$tokens_in, 10L)
  expect_identical(end_mixed$usage$tokens_out, 3L)
  expect_equal(end_mixed$usage$cost, res_mixed[[1L]]$metadata$cost)
  expect_identical(end_mixed$usage$cache_status, "mixed")
})
