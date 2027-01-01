# Tests for OpenTelemetry semantic parent spans over ellmer (#211)

find_otel_spans <- function(traces, pattern) {
  Filter(function(sp) grepl(pattern, sp$name), unname(traces))
}

make_otel_sim_chat <- function(model_name = "gpt-6-luna", answer_fn = NULL) {
  new_test_chat(
    model = model_name,
    chat_structured = function(prompt, type, ...) {
      # Mirror ellmer's native client span (inherits currently active OTel span)
      tr <- otel::get_tracer("co.posit.r-package.ellmer")
      client_sp <- tr$start_span(
        paste("chat", model_name),
        options = list(kind = "client")
      )
      on.exit(
        {
          client_sp$set_status("ok")
          client_sp$end()
        },
        add = TRUE
      )
      if (is.function(answer_fn)) {
        answer_fn(prompt, type)
      } else {
        list(answer = "4")
      }
    }
  )
}

test_that("otel_lifecycle_listener validates arguments", {
  skip_if_not_installed("otel")

  expect_error(otel_lifecycle_listener(tracer_name = ""), "non-empty string")
  expect_error(otel_lifecycle_listener(tracer_name = 123), "non-empty string")
  expect_error(otel_lifecycle_listener(record_events = NA), "logical value")

  lst <- otel_lifecycle_listener()
  expect_s3_class(lst, "dsprrr_otel_listener")
  expect_s3_class(lst, "dsprrr_lifecycle_listener")
})

test_that("with_otel_tracing parents provider spans under dsprrr.module without duplicating them", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  chat <- make_otel_sim_chat("gpt-6-luna")
  mod <- module(signature("question -> answer"))

  out <- NULL
  recorded <- otelsdk::with_otel_record({
    out <- with_otel_tracing(
      run(mod, question = "2+2?", .llm = chat, .cache = FALSE)
    )
  })

  expect_identical(out$answer, "4")

  mod_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.module ")
  ellmer_chat_spans <- Filter(
    function(sp) {
      identical(sp$instrumentation_scope$name, "co.posit.r-package.ellmer")
    },
    unname(recorded$traces)
  )
  dup_provider_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.provider")

  expect_length(mod_spans, 1L)
  expect_length(ellmer_chat_spans, 1L)
  expect_length(dup_provider_spans, 0L)

  mod_sp <- mod_spans[[1L]]
  chat_sp <- ellmer_chat_spans[[1L]]

  expect_identical(
    mod_sp$instrumentation_scope$name,
    "io.github.jameshwade.dsprrr"
  )
  expect_identical(mod_sp$status, "ok")
  expect_identical(chat_sp$parent, mod_sp$span_id)
  expect_identical(chat_sp$trace_id, mod_sp$trace_id)

  # Cache bypass was recorded as a span event on the module span
  event_names <- vapply(mod_sp$events, `[[`, character(1), "name")
  expect_true("dsprrr.cache" %in% event_names)

  # Payloads are omitted by default
  expect_false("dsprrr.payload.input" %in% names(mod_sp$attributes))
  expect_false("dsprrr.payload.output" %in% names(mod_sp$attributes))
})

test_that("real ellmer::chat_openai spans parent under dsprrr.module when OTel is enabled at startup", {
  skip_on_cran()
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  skip_if_not_installed("callr")
  skip_if_not_installed("httr2")
  skip_if_not_installed("jsonlite")

  pkg_path <- getNamespaceInfo(asNamespace("dsprrr"), "path")
  is_source_pkg <- file.exists(file.path(pkg_path, "R", "module-base.R"))
  if (is_source_pkg) {
    skip_if_not_installed("pkgload")
  }
  libpath <- if (is_source_pkg) {
    .libPaths()
  } else {
    unique(c(dirname(pkg_path), .libPaths()))
  }

  result <- callr::r(
    function(pkg_path, is_source_pkg) {
      otelsdk::with_otel_record({
        if (is_source_pkg) {
          pkgload::load_all(pkg_path, quiet = TRUE)
        } else {
          library(dsprrr)
        }
        withr::local_options(
          httr2_mock = function(req) {
            body <- list(
              id = "resp_1",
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
                input_tokens = 12L,
                input_tokens_details = list(cached_tokens = 0L),
                output_tokens = 4L,
                output_tokens_details = list(reasoning_tokens = 0L),
                total_tokens = 16L
              )
            )
            httr2::response(
              headers = list(`content-type` = "application/json"),
              body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
            )
          }
        )
        chat <- ellmer::chat_openai(
          model = "gpt-6-luna",
          credentials = function() "test-key"
        )
        mod <- module(signature("question -> answer"))
        with_otel_tracing(
          run(mod, question = "2+2?", .llm = chat, .cache = FALSE)
        )
      })
    },
    args = list(pkg_path = pkg_path, is_source_pkg = is_source_pkg),
    libpath = libpath
  )

  mod_spans <- find_otel_spans(result$traces, "^dsprrr\\.module PredictModule$")
  ellmer_spans <- Filter(
    function(sp) {
      identical(sp$instrumentation_scope$name, "co.posit.r-package.ellmer")
    },
    unname(result$traces)
  )
  dup_provider <- find_otel_spans(result$traces, "^dsprrr\\.provider")

  expect_length(mod_spans, 1L)
  expect_length(ellmer_spans, 1L)
  expect_length(dup_provider, 0L)
  expect_identical(ellmer_spans[[1L]]$parent, mod_spans[[1L]]$span_id)
  expect_identical(ellmer_spans[[1L]]$trace_id, mod_spans[[1L]]$trace_id)
})

test_that("pipeline steps create nested OTel spans parenting provider spans", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  call_n <- 0L
  chat <- make_otel_sim_chat(
    "gpt-6-luna",
    answer_fn = function(prompt, type) {
      call_n <<- call_n + 1L
      if (call_n == 1L) {
        list(draft = "hello")
      } else {
        list(final = "HELLO")
      }
    }
  )
  m1 <- module(signature("text -> draft"))
  m2 <- module(signature("draft -> final"))
  pipe <- m1 %>>% m2

  out <- NULL
  recorded <- otelsdk::with_otel_record({
    out <- with_otel_tracing(
      run(pipe, text = "hi", .llm = chat, .cache = FALSE)
    )
  })

  expect_identical(out$final, "HELLO")

  pipe_spans <- find_otel_spans(
    recorded$traces,
    "^dsprrr\\.module PipelineModule$"
  )
  step_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.pipeline\\.step ")
  chat_spans <- Filter(
    function(sp) {
      identical(sp$instrumentation_scope$name, "co.posit.r-package.ellmer")
    },
    unname(recorded$traces)
  )

  expect_length(pipe_spans, 1L)
  expect_length(step_spans, 2L)
  expect_length(chat_spans, 2L)

  pipe_id <- pipe_spans[[1L]]$span_id
  step_ids <- vapply(step_spans, `[[`, character(1), "span_id")

  # Both pipeline steps parent under PipelineModule
  expect_true(all(vapply(
    step_spans,
    function(sp) identical(sp$parent, pipe_id),
    logical(1)
  )))

  # Each ellmer chat span parents under its pipeline step span
  expect_true(all(vapply(
    chat_spans,
    function(sp) sp$parent %in% step_ids,
    logical(1)
  )))
})

test_that("ReAct under with_otel_tracing does not duplicate ellmer tool spans", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  req_n <- 0L
  withr::local_options(
    httr2_mock = function(req) {
      req_n <<- req_n + 1L
      output <- if (req_n == 1L) {
        list(list(
          id = "fc_1",
          type = "function_call",
          status = "completed",
          call_id = "call_1",
          name = "add_one",
          arguments = '{"x":41}'
        ))
      } else if (req_n == 2L) {
        list(list(
          id = "msg_1",
          type = "message",
          status = "completed",
          role = "assistant",
          content = list(list(
            type = "output_text",
            annotations = list(),
            logprobs = list(),
            text = "42"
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
        id = paste0("resp_", req_n),
        object = "response",
        created_at = 1L,
        status = "completed",
        model = "gpt-6-luna",
        output = output,
        usage = list(
          input_tokens = 10L,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = 3L,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = 13L
        )
      )
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE))
      )
    }
  )

  tool_parent_span_name <- NULL
  add_one <- ellmer::tool(
    function(x) {
      tool_parent_span_name <<- otel::get_active_span()$name
      as.character(as.numeric(x) + 1)
    },
    name = "add_one",
    description = "Add one",
    arguments = list(x = ellmer::type_number("Number"))
  )
  agent <- react("question -> answer", tools = list(add_one))
  chat <- ellmer::chat_openai(
    model = "gpt-6-luna",
    credentials = function() "test-key"
  )

  out <- NULL
  recorded <- otelsdk::with_otel_record({
    out <- with_otel_tracing(run(agent, question = "41 + 1?", .llm = chat))
  })

  expect_identical(out$answer, "42")
  expect_identical(tool_parent_span_name, "dsprrr.module ReactModule")

  react_spans <- find_otel_spans(
    recorded$traces,
    "^dsprrr\\.module ReactModule$"
  )
  dup_tool_spans <- find_otel_spans(
    recorded$traces,
    "^dsprrr\\.(tool|rlm\\.tool|provider)"
  )

  expect_length(react_spans, 1L)
  expect_length(dup_tool_spans, 0L)
})

test_that("evaluation epochs and optimizer trials emit nested OTel spans", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  mod <- module_fn("x -> y", function(x) list(y = toupper(x)))
  df <- tibble::tibble(x = c("a", "b"), y = c("A", "B"))

  recorded <- otelsdk::with_otel_record({
    local_otel_tracing()
    suppressWarnings(evaluate(
      mod,
      df,
      metric = metric_exact_match(field = "y"),
      epochs = 2L,
      .progress = FALSE
    ))

    tr <- create_trial("otel-opt", params = list(k = 1L))
    tr <- dsprrr:::start_trial(tr)
    ev <- eval_program(mod, df, metric = metric_exact_match(field = "y"))
    complete_trial(tr, ev)
  })

  eval_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.evaluate ")
  epoch_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.evaluate\\.epoch ")
  trial_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.optimize\\.trial ")

  expect_true(length(eval_spans) >= 2L)
  expect_true(length(epoch_spans) >= 3L)
  expect_true(length(trial_spans) >= 2L)

  # The eval_program() trial span encloses its dsprrr.evaluate child span
  eval_trial <- Filter(
    function(sp) identical(sp$name, "dsprrr.optimize.trial FnModule"),
    trial_spans
  )
  expect_length(eval_trial, 1L)
  child_eval <- Filter(
    function(sp) identical(sp$parent, eval_trial[[1L]]$span_id),
    eval_spans
  )
  expect_length(child_eval, 1L)
  expect_identical(eval_trial[[1L]]$status, "ok")
  expect_equal(eval_trial[[1L]]$attributes$dsprrr.eval.mean_score, 1)
})

test_that("compile() with optimizer evaluation nests optimize -> trial -> evaluate -> module", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  chat <- make_otel_sim_chat(
    "gpt-6-luna",
    answer_fn = function(prompt, type) list(y = "A")
  )
  mod <- module(signature("x -> y"))
  trainset <- tibble::tibble(x = c("a1", "a2"), y = c("A", "A"))
  tp <- BootstrapFewShotWithRandomSearch(
    metric = metric_exact_match(field = "y"),
    max_bootstrapped_demos = 1L,
    max_labeled_demos = 1L,
    num_candidate_programs = 2L
  )

  recorded <- otelsdk::with_otel_record({
    with_otel_tracing(
      suppressMessages(
        compile(mod, tp, trainset, valset = trainset, .llm = chat)
      )
    )
  })

  opt_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.optimize ")
  trial_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.optimize\\.trial ")
  eval_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.evaluate ")

  outer_opt <- Filter(
    function(sp) grepl("BootstrapFewShotWithRandomSearch", sp$name),
    opt_spans
  )
  expect_length(outer_opt, 1L)
  expect_true(length(trial_spans) >= 1L)
  expect_true(length(eval_spans) >= 1L)

  opt_id <- outer_opt[[1L]]$span_id
  trial_ids <- vapply(trial_spans, `[[`, character(1), "span_id")
  expect_true(any(vapply(
    trial_spans,
    function(sp) identical(sp$parent, opt_id),
    logical(1)
  )))
  expect_true(any(vapply(
    eval_spans,
    function(sp) sp$parent %in% trial_ids,
    logical(1)
  )))
})

test_that("module errors set OTel error status and leave no leaked active span", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  failing <- module_fn("x -> y", function(x) {
    cli::cli_abort("Cannot process {x}", class = "otel_test_error")
  })

  recorded <- otelsdk::with_otel_record({
    expect_error(
      with_otel_tracing(run(
        failing,
        x = "private prompt Bearer exampletoken123456789"
      )),
      class = "otel_test_error"
    )
    expect_false(otel::get_active_span()$is_valid())
  })

  mod_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.module ")
  expect_length(mod_spans, 1L)
  expect_identical(mod_spans[[1L]]$status, "error")
  expect_identical(mod_spans[[1L]]$attributes$error.type, "otel_test_error")
  expect_identical(mod_spans[[1L]]$description, "dsprrr operation failed")
  expect_false("dsprrr.payload.output" %in% names(mod_spans[[1L]]$attributes))
})

test_that("concurrent async run_async spans parent independently under with_otel_tracing", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  make_async_chat <- function(label, delay_s) {
    chat <- new_test_chat(model = label)
    chat$chat_structured_async <- function(..., type = NULL) {
      tr <- otel::get_tracer("co.posit.r-package.ellmer")
      client_sp <- tr$start_span(
        paste("chat", label),
        options = list(kind = "client")
      )
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            client_sp$set_status("ok")
            client_sp$end()
            resolve(list(answer = label))
          },
          delay = delay_s
        )
      })
    }
    chat
  }

  qa <- module(signature("question -> answer"))
  recorded <- otelsdk::with_otel_record({
    p1 <- with_otel_tracing(
      run_async(
        qa,
        question = "a",
        .llm = make_async_chat("m1", 0.03),
        .cache = FALSE
      )
    )
    p2 <- with_otel_tracing(
      run_async(
        qa,
        question = "b",
        .llm = make_async_chat("m2", 0.01),
        .cache = FALSE
      )
    )
    done <- FALSE
    promises::promise_all(p1, p2) |>
      promises::then(function(x) {
        done <<- TRUE
      })
    deadline <- Sys.time() + 60
    while (!later::loop_empty() && Sys.time() < deadline) {
      later::run_now(0.01)
    }
    expect_true(done)
  })

  mod_spans <- find_otel_spans(recorded$traces, "^dsprrr\\.module ")
  client_spans <- Filter(
    function(sp) {
      identical(sp$instrumentation_scope$name, "co.posit.r-package.ellmer")
    },
    unname(recorded$traces)
  )

  expect_length(mod_spans, 2L)
  expect_length(client_spans, 2L)

  mod_ids <- vapply(mod_spans, `[[`, character(1), "span_id")
  expect_false(mod_spans[[1L]]$parent %in% mod_ids)
  expect_false(mod_spans[[2L]]$parent %in% mod_ids)
  client_parents <- vapply(client_spans, `[[`, character(1), "parent")
  expect_setequal(client_parents, mod_ids)
})

test_that("with_otel_tracing supports opt-in redacted payloads and record_events = FALSE", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  mod <- module_fn("text, api_key -> reply", function(text, api_key) {
    list(reply = paste0("ok:", text))
  })

  recorded <- otelsdk::with_otel_record({
    with_otel_tracing(
      run(mod, text = "hello", api_key = "secret-value"),
      record_events = FALSE,
      include_payloads = TRUE
    )
  })

  mod_sp <- find_otel_spans(recorded$traces, "^dsprrr\\.module ")[[1L]]
  expect_true("dsprrr.payload.input" %in% names(mod_sp$attributes))
  expect_false(grepl(
    "secret-value",
    mod_sp$attributes$dsprrr.payload.input,
    fixed = TRUE
  ))
  expect_match(mod_sp$attributes$dsprrr.payload.input, "REDACTED")
  expect_length(mod_sp$events, 0L)
})

test_that("async ReAct structured finalization parents under the ReactModule OTel span", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  chat <- new_test_chat(model = "react-async-otel")
  chat$get_tools <- function() list()
  chat$set_tools <- function(tools) invisible(chat)
  chat$register_tool <- function(tool) invisible(chat)
  chat$on_request_start <- function(cb) function() invisible(NULL)
  chat$on_request_end <- function(cb) function() invisible(NULL)
  chat$on_tool_request <- function(cb) function() invisible(NULL)
  chat$on_tool_result <- function(cb) function() invisible(NULL)
  chat$chat_async <- function(...) {
    sp <- otel::start_span(
      "ellmer.react.initial",
      tracer = otel::get_tracer("co.posit.r-package.ellmer")
    )
    promises::promise(function(resolve, reject) {
      later::later(
        function() {
          sp$end()
          resolve("done thinking")
        },
        delay = 0.01
      )
    })
  }
  chat$chat_structured_async <- function(...) {
    sp <- otel::start_span(
      "ellmer.react.final",
      tracer = otel::get_tracer("co.posit.r-package.ellmer")
    )
    promises::promise(function(resolve, reject) {
      later::later(
        function() {
          sp$end()
          resolve(list(answer = "42"))
        },
        delay = 0.01
      )
    })
  }

  agent <- react("question -> answer", tools = list())
  recorded <- otelsdk::with_otel_record({
    settled <- NULL
    p <- with_otel_tracing(
      run_async(agent, question = "meaning?", .llm = chat, .cache = FALSE)
    )
    p |>
      promises::then(function(res) {
        settled <<- res
      })
    deadline <- Sys.time() + 60
    while (is.null(settled) && Sys.time() < deadline) {
      later::run_now(0.01)
    }
    expect_identical(settled$answer, "42")
  })

  mod_sp <- find_otel_spans(
    recorded$traces,
    "^dsprrr\\.module ReactModule$"
  )[[1L]]
  init_sp <- find_otel_spans(recorded$traces, "^ellmer\\.react\\.initial$")[[
    1L
  ]]
  final_sp <- find_otel_spans(recorded$traces, "^ellmer\\.react\\.final$")[[1L]]

  expect_identical(init_sp$parent, mod_sp$span_id)
  expect_identical(init_sp$trace_id, mod_sp$trace_id)
  expect_identical(final_sp$parent, mod_sp$span_id)
  expect_identical(final_sp$trace_id, mod_sp$trace_id)
})
