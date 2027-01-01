# Tests for ParallelModule and parallel() (#234)

test_that("parallel() validates inputs and auto-names unnamed branches", {
  m1 <- module_fn("text -> upper", function(text) list(upper = toupper(text)))
  m2 <- module_fn("text -> n", function(text) list(n = nchar(text)))

  expect_error(parallel(), "non-empty list")
  expect_error(parallel(a = "not-a-module"), "must be Module objects")
  expect_error(
    parallel(a = m1, .modules = list(b = m2)),
    "not both"
  )
  expect_error(
    do.call(parallel, stats::setNames(list(m1, m2), c("a", "a"))),
    "must be unique"
  )
  expect_error(parallel(a = m1, .combine = "not-a-fn"), "must be a function")

  unnamed <- parallel(m1, m2)
  expect_s3_class(unnamed, "ParallelModule")
  expect_identical(names(unnamed$modules), c("branch_1", "branch_2"))
  expect_no_error(capture.output(print(unnamed), type = "message"))

  mixed <- parallel(first = m1, m2)
  expect_identical(names(mixed$modules), c("first", "branch_2"))
})

test_that("parallel() runs heterogeneous branches with distinct input subsets and output types", {
  local_reset_cache()

  summary_mod <- module_fn("doc -> summary", function(doc) {
    list(summary = substr(doc, 1L, 10L))
  })
  relevance_mod <- module_fn(
    "doc, topic -> score: number",
    function(doc, topic) {
      list(score = if (grepl(topic, doc, fixed = TRUE)) 1 else 0)
    }
  )
  par_mod <- parallel(summary = summary_mod, relevance = relevance_mod)

  res <- run(
    par_mod,
    doc = "R packages and DSPy workflows",
    topic = "DSPy",
    .return_format = "structured"
  )

  expect_s3_class(res, "dsprrr_result")
  expect_identical(res$output$summary$summary, "R packages")
  expect_identical(res$output$relevance$score, 1)
  expect_identical(res$metadata$n_branches, 2L)
  expect_identical(res$metadata$n_succeeded, 2L)
  expect_identical(res$metadata$n_errors, 0L)
  expect_length(par_mod$state$traces, 1L)
})

test_that("parallel() preserves a Flex array across nested branches and batch rows", {
  local_reset_cache()
  calls <- 0L
  chat <- new_test_chat(chat_structured = function(...) {
    calls <<- calls + 1L
    list(answer = "accepted")
  })
  child <- suppressWarnings(flex(Signature(
    inputs = list(input(
      "items",
      type = ellmer::type_array(ellmer::type_integer())
    )),
    output_type = ellmer::type_object(answer = ellmer::type_string())
  )))
  nested <- parallel(inner = parallel(child = child))
  values <- c(1L, 2L)
  result <- run(nested, items = values, .llm = chat, .cache = FALSE)
  expect_identical(result$inner$child$answer, "accepted")
  expect_identical(calls, 1L)

  result <- run(nested, items = integer(), .llm = chat, .cache = FALSE)
  expect_identical(result$inner$child$answer, "accepted")
  expect_identical(calls, 2L)

  other <- module_fn("text -> upper", function(text) {
    list(upper = toupper(text))
  })
  rows <- run(
    parallel(child = child, other = other),
    items = values,
    text = letters[1:3],
    .llm = chat,
    .cache = FALSE,
    .progress = FALSE
  )
  expect_identical(
    vapply(rows, \(row) row$other$upper, character(1)),
    LETTERS[1:3]
  )
  expect_identical(calls, 5L)

  data <- tibble::tibble(items = list(values, integer()))
  dataset_mod <- parallel(inner = parallel(child = child))
  results <- run_dataset(
    dataset_mod,
    data,
    .llm = chat,
    .cache = FALSE,
    .progress = FALSE,
    .return_format = "structured"
  )
  expect_true(all(is.na(results$.error)))
  expect_identical(
    lapply(dataset_mod$state$traces, \(trace) trace$inputs$items),
    data$items
  )
  expect_identical(calls, 7L)

  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  settled <- NULL
  settle <- function(x) {
    settled <<- x
  }
  run_async(nested, items = values, .llm = chat, .cache = FALSE) |>
    promises::then(settle, settle)
  deadline <- Sys.time() + 60
  while (is.null(settled) && Sys.time() < deadline) {
    later::run_now(0.01)
  }
  expect_identical(settled$inner$child$answer, "accepted")
  expect_identical(calls, 8L)
})

test_that("parallel() composes cleanly in fan-out/fan-in pipelines with %>>%", {
  local_reset_cache()

  clean_mod <- module_fn("raw -> text", function(raw) {
    list(text = trimws(raw))
  })
  upper_mod <- module_fn("text -> upper", function(text) {
    list(upper = toupper(text))
  })
  count_mod <- module_fn("text -> n: integer", function(text) {
    list(n = nchar(text))
  })
  synth_mod <- module_fn("upper, count -> report", function(upper, count) {
    list(report = paste0(upper$upper, " [", count$n, "]"))
  })

  workflow <- clean_mod %>>%
    parallel(upper = upper_mod, count = count_mod) %>>%
    synth_mod

  res <- run(workflow, raw = "  hello  ")
  expect_identical(res$report, "HELLO [5]")
})

test_that("parallel() supports custom .combine reducer and wraps combine errors", {
  local_reset_cache()

  m1 <- module_fn("x -> a: integer", function(x) list(a = nchar(x)))
  m2 <- module_fn("x -> b: integer", function(x) list(b = nchar(x) * 2L))

  combined <- parallel(
    m1 = m1,
    m2 = m2,
    .combine = function(out) list(total = out$m1$a + out$m2$b)
  )
  expect_identical(run(combined, x = "abc")$total, 9L)

  bad_combine <- parallel(
    m1 = m1,
    m2 = m2,
    .combine = function(out) stop("combine boom")
  )
  expect_error(
    run(bad_combine, x = "abc"),
    class = "dsprrr_parallel_combine_error"
  )
})

test_that("parallel() respects .on_error = 'error' and .on_error = 'null'", {
  local_reset_cache()

  ok_mod <- module_fn("x -> ok", function(x) list(ok = toupper(x)))
  bad_mod <- module_fn("x -> fail", function(x) stop("branch exploded"))

  strict_par <- parallel(good = ok_mod, bad = bad_mod, .on_error = "error")
  expect_error(
    run(strict_par, x = "hi"),
    class = "dsprrr_parallel_branch_error"
  )

  lenient_par <- parallel(good = ok_mod, bad = bad_mod, .on_error = "null")
  res <- NULL
  expect_warning(
    {
      res <- run(lenient_par, x = "hi", .return_format = "structured")
    },
    class = "dsprrr_parallel_branch_warning"
  )
  expect_identical(res$output$good$ok, "HI")
  expect_null(res$output$bad)
  expect_identical(res$metadata$n_succeeded, 1L)
  expect_identical(res$metadata$n_errors, 1L)
  expect_match(res$metadata$branch_errors[["bad"]], "branch exploded")
})

test_that("parallel() isolates shared Chat across PredictModule branches and works with run_dataset/evaluate", {
  local_reset_cache()

  chat <- new_test_chat(
    model = "par-model",
    chat_structured = function(prompt, type, ...) {
      props <- names(type@properties)
      if ("sentiment" %in% props) {
        list(sentiment = "positive")
      } else {
        list(summary = "great product")
      }
    }
  )

  m_sent <- module(signature("text -> sentiment"))
  m_sum <- module(signature("text -> summary"))
  par_mod <- parallel(sentiment = m_sent, summary = m_sum)

  df <- tibble::tibble(
    text = c("I love it", "Works great"),
    expected = c("positive", "positive")
  )
  ds_res <- run_dataset(par_mod, df, .llm = chat, .progress = FALSE)
  expect_equal(nrow(ds_res), 2L)
  expect_identical(ds_res$result[[1L]]$sentiment$sentiment, "positive")
  expect_identical(ds_res$result[[1L]]$summary$summary, "great product")

  eval_res <- evaluate(
    par_mod,
    df,
    metric = function(pred, row) {
      as.numeric(identical(pred$sentiment$sentiment, row$expected))
    },
    .llm = chat,
    .progress = FALSE
  )
  expect_equal(eval_res$mean_score, 1)
})

test_that("parallel() executes branches concurrently via mirai backend", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  local_reset_cache()

  # Each branch waits for the other to start, so sequential execution fails.
  dir <- withr::local_tempdir()
  meet <- function(own, other) {
    file.create(file.path(dir, own))
    deadline <- Sys.time() + 20
    while (!file.exists(file.path(dir, other))) {
      if (Sys.time() > deadline) {
        stop("branch ", other, " never started")
      }
      Sys.sleep(0.01)
    }
  }
  b1 <- module_fn("x -> a", function(x) {
    meet("first", "second")
    list(a = paste0("first:", x))
  })
  b2 <- module_fn("x -> b", function(x) {
    meet("second", "first")
    list(b = paste0("second:", x))
  })
  par_mod <- parallel(first = b1, second = b2)

  res <- run(
    par_mod,
    x = "mirai",
    .concurrency = concurrency_control(backend = "mirai", max_active = 2L),
    .return_format = "structured"
  )
  expect_identical(res$output$first$a, "first:mirai")
  expect_identical(res$output$second$b, "second:mirai")
  expect_identical(res$metadata$backend, "mirai")
  expect_identical(res$metadata$n_succeeded, 2L)
})

test_that("mirai replays each nested pipeline under its own branch", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  make_branch <- function() {
    module_fn("x -> a", \(x) list(a = toupper(x))) %>>%
      module_fn("a -> b", \(a) list(b = tolower(a)))
  }
  program <- parallel(left = make_branch(), right = make_branch())
  events <- list()
  listener <- lifecycle_listener(
    function(event) {
      events[[length(events) + 1L]] <<- event
    },
    components = "pipeline_step"
  )
  out <- with_lifecycle_listener(
    listener,
    run(
      program,
      x = "abc",
      .trace_context = list(request_id = "parallel"),
      .concurrency = concurrency_control(backend = "mirai", max_active = 2L)
    )
  )
  expect_identical(out$left$b, "abc")
  expect_identical(out$right$b, "abc")
  expect_length(events, 12L)
  expect_equal(
    anyDuplicated(vapply(events, `[[`, character(1), "event_id")),
    0L
  )
  starts <- Filter(\(event) event$phase == "start", events)
  expect_identical(
    vapply(starts, `[[`, character(1), "component_name"),
    c("left", "step_1", "step_2", "right", "step_1", "step_2")
  )
  ids <- vapply(starts, `[[`, character(1), "call_id")
  expect_equal(anyDuplicated(ids), 0L)
  expect_identical(
    vapply(starts[c(2, 3, 5, 6)], `[[`, character(1), "parent_id"),
    rep(ids[c(1, 4)], each = 2L)
  )
  for (event in events) {
    expect_null(event$payload)
    expect_identical(event$attributes$trace_context$request_id, "parallel")
  }
})

test_that("run_async() executes ParallelModule branches concurrently on the event loop", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  make_delayed_chat <- function(field, val, delay_s) {
    chat <- new_test_chat(model = paste0("async-", field))
    chat$chat_structured_async <- function(..., type = NULL) {
      promises::promise(function(resolve, reject) {
        later::later(
          function() resolve(stats::setNames(list(val), field)),
          delay = delay_s
        )
      })
    }
    chat
  }

  m_slow <- module(
    signature("text -> sentiment"),
    chat = make_delayed_chat("sentiment", "positive", 0.03)
  )
  m_fast <- module(
    signature("text -> summary"),
    chat = make_delayed_chat("summary", "short", 0.01)
  )
  m_sync <- module_fn("text -> n: integer", function(text) {
    list(n = nchar(text))
  })

  par_mod <- parallel(sentiment = m_slow, summary = m_fast, length = m_sync)

  settled <- NULL
  contexts <- character()
  p <- with_lifecycle_listener(
    function(event) {
      contexts <<- c(
        contexts,
        event$attributes$trace_context$request_id %||% NA_character_
      )
    },
    run_async(
      par_mod,
      text = "hello",
      .trace_context = list(request_id = "async"),
      .return_format = "structured",
      .cache = FALSE
    )
  )
  p |>
    promises::then(function(res) {
      settled <<- res
    })

  deadline <- Sys.time() + 60
  while (!later::loop_empty() && Sys.time() < deadline) {
    later::run_now(0.01)
  }

  expect_s3_class(settled, "dsprrr_result")
  expect_identical(settled$output$sentiment$sentiment, "positive")
  expect_identical(settled$output$summary$summary, "short")
  expect_identical(settled$output$length$n, 5L)
  expect_identical(settled$metadata$backend, "async")
  expect_identical(settled$metadata$n_succeeded, 3L)
  # The fake Chats report no usage, so the recorded trace must not claim zero.
  expect_identical(
    par_mod$state$traces[[1L]]$tokens,
    settled$metadata[c(
      "input_tokens",
      "output_tokens",
      "cached_input_tokens",
      "total_tokens"
    )]
  )
  expect_identical(par_mod$trace_summary()$total_tokens, NA_real_)
  expect_gt(length(contexts), 0L)
  expect_identical(unique(contexts), "async")
})

test_that("ParallelModule participates fully in module_graph() and artifact persistence", {
  local_reset_cache()

  m1 <- module(signature("text -> sentiment"))
  m2 <- module(signature("text -> summary"))
  par_mod <- parallel(sentiment = m1, summary = m2)

  g <- module_graph(par_mod)
  expect_equal(nrow(g), 3L)
  mods <- named_modules(par_mod)
  expect_true("$/modules/sentiment" %in% names(mods))
  expect_true("$/modules/summary" %in% names(mods))

  # Replace a branch cleanly via replace_module()
  m2_new <- module(signature("text -> headline"))
  replaced <- replace_module(par_mod, "$/modules/summary", m2_new)
  expect_identical(
    names(replaced$signature@output_type@properties),
    c("sentiment", "summary")
  )
  expect_identical(
    names(replaced$modules$summary$signature@output_type@properties),
    "headline"
  )

  # Copy preserves graph structure and isolates mutable fields
  copied <- copy_module(par_mod)
  expect_s3_class(copied, "ParallelModule")
  expect_false(identical(copied$modules$sentiment, par_mod$modules$sentiment))

  # Save and reload artifact without custom registry when combine_fn = NULL
  tmp <- withr::local_tempfile(fileext = ".json")
  save_program(par_mod, tmp)
  restored <- load_program(tmp)
  expect_s3_class(restored, "ParallelModule")
  expect_identical(names(restored$modules), c("sentiment", "summary"))
  expect_identical(restored$on_error, "error")

  # Save and reload with registered custom combine_fn
  my_combiner <- function(out) list(both = paste(out$sentiment, out$summary))
  par_custom <- parallel(sentiment = m1, summary = m2, .combine = my_combiner)
  tmp2 <- withr::local_tempfile(fileext = ".json")
  save_program(par_custom, tmp2, registry = list(my_combiner = my_combiner))
  restored_custom <- load_program(
    tmp2,
    registry = list(my_combiner = my_combiner)
  )
  expect_s3_class(restored_custom, "ParallelModule")
  expect_true(is.function(restored_custom$combine_fn))
})

test_that("ParallelModule emits nested lifecycle events and OpenTelemetry spans", {
  skip_if_not_installed("otel")
  skip_if_not_installed("otelsdk")
  local_reset_cache()

  b1 <- module_fn("text -> upper", function(text) list(upper = toupper(text)))
  b2 <- module_fn("text -> n: integer", function(text) list(n = nchar(text)))
  par_mod <- parallel(upper = b1, length = b2)

  events <- list()
  listener <- lifecycle_listener(function(e) {
    events[[length(events) + 1L]] <<- e
  })

  recorded <- otelsdk::with_otel_record({
    with_otel_tracing(
      with_lifecycle_listener(listener, run(par_mod, text = "hello"))
    )
  })

  mod_start <- Filter(
    function(e) e$component_kind == "module" && e$phase == "start",
    events
  )[[1L]]
  branch_starts <- Filter(
    function(e) e$component_kind == "pipeline_step" && e$phase == "start",
    events
  )
  expect_length(branch_starts, 2L)
  expect_identical(branch_starts[[1L]]$parent_id, mod_start$call_id)
  expect_identical(branch_starts[[2L]]$parent_id, mod_start$call_id)
  expect_identical(
    vapply(branch_starts, `[[`, character(1), "component_name"),
    c("upper", "length")
  )

  otel_mod <- Filter(
    function(sp) identical(sp$name, "dsprrr.module ParallelModule"),
    unname(recorded$traces)
  )
  otel_branches <- Filter(
    function(sp) grepl("^dsprrr\\.pipeline\\.step ", sp$name),
    unname(recorded$traces)
  )
  expect_length(otel_mod, 1L)
  expect_length(otel_branches, 2L)
  expect_true(all(vapply(
    otel_branches,
    function(sp) identical(sp$parent, otel_mod[[1L]]$span_id),
    logical(1)
  )))
})

test_that("run_async(parallel()) isolates shared default, scoped, and branch Chats", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  make_async_chat <- function(prefix = "") {
    chat <- new_test_chat(model = paste0("async-", prefix))
    chat$chat_structured_async <- function(prompt, type, ...) {
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            if ("sentiment" %in% names(type@properties)) {
              resolve(list(sentiment = paste0(prefix, "pos")))
            } else {
              resolve(list(summary = paste0(prefix, "sum")))
            }
          },
          delay = 0.02
        )
      })
    }
    chat
  }

  drain <- function(p) {
    val <- NULL
    err <- NULL
    p |>
      promises::then(
        onFulfilled = function(x) {
          val <<- x
        },
        onRejected = function(e) {
          err <<- e
        }
      )
    deadline <- Sys.time() + 60
    while (is.null(val) && is.null(err) && Sys.time() < deadline) {
      later::run_now(0.01)
    }
    if (!is.null(err)) {
      stop(err)
    }
    val
  }

  m_sent <- module(signature("text -> sentiment"))
  m_sum <- module(signature("text -> summary"))
  par_mod <- parallel(sentiment = m_sent, summary = m_sum)

  # 1. Default chat via set_default_chat()
  default_chat <- make_async_chat("def-")
  old_default <- set_default_chat(default_chat)
  withr::defer(set_default_chat(old_default))

  res_default <- drain(run_async(
    par_mod,
    text = "hi",
    .return_format = "structured",
    .cache = FALSE
  ))
  expect_identical(res_default$output$sentiment$sentiment, "def-pos")
  expect_identical(res_default$output$summary$summary, "def-sum")

  # 2. Task-local chat via with_lm()
  scoped_chat <- make_async_chat("scoped-")
  res_scoped <- drain(with_lm(
    scoped_chat,
    run_async(
      par_mod,
      text = "hi",
      .return_format = "structured",
      .cache = FALSE
    )
  ))
  expect_identical(res_scoped$output$sentiment$sentiment, "scoped-pos")
  expect_identical(res_scoped$output$summary$summary, "scoped-sum")

  # 3. Shared branch$chat + distinct branch$chat
  shared_branch_chat <- make_async_chat("shared-")
  own_chat <- make_async_chat("own-")
  b1 <- module(signature("text -> sentiment"), chat = shared_branch_chat)
  b2 <- module(signature("text -> summary"), chat = shared_branch_chat)
  b3 <- module(signature("text -> summary"), chat = own_chat)
  par_shared <- parallel(s1 = b1, s2 = b2, own = b3)

  res_shared <- drain(run_async(
    par_shared,
    text = "hi",
    .return_format = "structured",
    .cache = FALSE
  ))
  expect_identical(res_shared$output$s1$sentiment, "shared-pos")
  expect_identical(res_shared$output$s2$summary, "shared-sum")
  expect_identical(res_shared$output$own$summary, "own-sum")
})

test_that("ParallelModule preserves explicit .output_type across copy_module, reset_copy, and graph refresh", {
  local_reset_cache()

  b1 <- module_fn("text -> upper", function(text) list(upper = toupper(text)))
  b2 <- module_fn("text -> n: integer", function(text) list(n = nchar(text)))
  par_mod <- parallel(
    upper = b1,
    length = b2,
    .combine = function(out) {
      list(combined = paste0(out$upper$upper, ":", out$length$n))
    },
    .output_type = ellmer::type_object(combined = ellmer::type_string())
  )
  downstream <- module_fn("combined -> final", function(combined) {
    list(final = paste0("[", combined, "]"))
  })
  pipe <- par_mod %>>% downstream

  expect_identical(get_signature_input_names(pipe$signature), "text")
  expect_identical(run(pipe, text = "abc")$final, "[ABC:3]")

  # copy_module() triggers module_graph_refresh_all() — must keep .output_type
  copied <- copy_module(pipe)
  expect_identical(get_signature_input_names(copied$signature), "text")
  expect_identical(
    names(copied$steps[[1L]]@module$signature@output_type@properties),
    "combined"
  )
  expect_identical(run(copied, text = "xyz")$final, "[XYZ:3]")

  # reset_copy() preserves explicit .output_type
  reset_par <- par_mod$reset_copy()
  expect_identical(
    names(reset_par$signature@output_type@properties),
    "combined"
  )

  # replace_module() runs the ParallelModule child setter — must keep .output_type
  b1_alt <- module_fn("text -> upper", function(text) {
    list(upper = paste0(toupper(text), "!"))
  })
  upper_path <- grep(
    "/modules/upper$",
    names(named_modules(pipe)),
    value = TRUE
  )[[1L]]
  replaced <- replace_module(pipe, upper_path, b1_alt)
  expect_identical(get_signature_input_names(replaced$signature), "text")
  expect_identical(run(replaced, text = "hi")$final, "[HI!:2]")
})

test_that("parallel(.chat = ...) propagates parent Chat to function-backed branches", {
  local_reset_cache()

  parent_chat <- new_test_chat(model = "parent-fn-model")
  own_chat <- new_test_chat(model = "own-fn-model")

  fn_inherits <- module_fn("text -> model", function(text, .llm) {
    list(model = if (is.null(.llm)) "none" else .llm$get_model())
  })
  fn_own <- module_fn(
    "text -> model",
    function(text, .llm) {
      list(model = if (is.null(.llm)) "none" else .llm$get_model())
    },
    chat = own_chat
  )
  par_mod <- parallel(
    inherited = fn_inherits,
    own = fn_own,
    .chat = parent_chat
  )

  # Sequential
  res_seq <- run(par_mod, text = "hi")
  expect_identical(res_seq$inherited$model, "parent-fn-model")
  expect_identical(res_seq$own$model, "own-fn-model")

  # Async
  if (rlang::is_installed("promises") && rlang::is_installed("later")) {
    settled <- NULL
    p <- run_async(par_mod, text = "hi")
    p |>
      promises::then(function(x) {
        settled <<- x
      })
    deadline <- Sys.time() + 60
    while (is.null(settled) && Sys.time() < deadline) {
      later::run_now(0.01)
    }
    expect_identical(settled$inherited$model, "parent-fn-model")
    expect_identical(settled$own$model, "own-fn-model")
  }
})

test_that("run_async(parallel()) isolates Chats shared between direct and nested branches", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  local_reset_cache()

  shared_chat <- new_test_chat(model = "nested-shared")
  shared_chat$chat_structured_async <- function(prompt, type, ...) {
    promises::promise(function(resolve, reject) {
      later::later(
        function() {
          if ("sentiment" %in% names(type@properties)) {
            resolve(list(sentiment = "positive"))
          } else {
            resolve(list(summary = "compact"))
          }
        },
        delay = 0.02
      )
    })
  }

  direct_mod <- module(signature("text -> sentiment"), chat = shared_chat)
  nested_child <- module(signature("text -> summary"), chat = shared_chat)
  nested_par <- parallel(child = nested_child)
  outer_par <- parallel(direct = direct_mod, nested = nested_par)

  settled <- NULL
  err <- NULL
  run_async(outer_par, text = "hi", .cache = FALSE) |>
    promises::then(
      onFulfilled = function(x) {
        settled <<- x
      },
      onRejected = function(e) {
        err <<- e
      }
    )
  deadline <- Sys.time() + 60
  while (is.null(settled) && is.null(err) && Sys.time() < deadline) {
    later::run_now(0.01)
  }
  expect_null(err)
  expect_identical(settled$direct$sentiment, "positive")
  expect_identical(settled$nested$child$summary, "compact")
})

test_that("parallel() enforces concurrency_control(total_timeout = ...) on mirai backend", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  local_reset_cache()

  # Workers can take seconds to start, so the clock passes the deadline only
  # after the fast branch has finished.
  dir <- withr::local_tempdir()
  elapsed <- concurrency_elapsed
  testthat::local_mocked_bindings(
    concurrency_elapsed = function() {
      elapsed() + if (file.exists(file.path(dir, "expired"))) 1000 else 0
    },
    .package = "dsprrr"
  )
  fast_mod <- module_fn("x -> a", function(x) {
    file.create(file.path(dir, "fast"))
    list(a = paste0("fast:", x))
  })
  slow_mod <- module_fn("x -> b", function(x) {
    while (!file.exists(file.path(dir, "fast"))) {
      Sys.sleep(0.01)
    }
    # Give the parent time to collect the fast result.
    Sys.sleep(1)
    file.create(file.path(dir, "expired"))
    Sys.sleep(60)
    list(b = paste0("slow:", x))
  })

  par_null <- parallel(fast = fast_mod, slow = slow_mod, .on_error = "null")
  res <- NULL
  expect_warning(
    {
      res <- run(
        par_null,
        x = "go",
        # The default "auto" backend must select mirai for a finite timeout.
        .concurrency = concurrency_control(
          max_active = 2L,
          total_timeout = 60
        ),
        .return_format = "structured"
      )
    },
    class = "dsprrr_parallel_branch_warning"
  )
  expect_identical(res$metadata$backend, "mirai")
  expect_identical(res$output$fast$a, "fast:go")
  expect_null(res$output$slow)
  expect_identical(res$metadata$n_errors, 1L)
  expect_match(res$metadata$branch_errors[["slow"]], "total timeout")

  unlink(file.path(dir, "expired"))
  par_err <- parallel(fast = fast_mod, slow = slow_mod, .on_error = "error")
  expect_error(
    run(
      par_err,
      x = "go",
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 2L,
        total_timeout = 0.2
      )
    ),
    "total timeout",
    class = "dsprrr_parallel_branch_error"
  )
})

test_that("parallel() reports branches still queued when the total timeout passes", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  local_reset_cache()

  # The clock passes the deadline while the first branch holds the only slot.
  dir <- withr::local_tempdir()
  elapsed <- concurrency_elapsed
  testthat::local_mocked_bindings(
    concurrency_elapsed = function() {
      elapsed() + if (file.exists(file.path(dir, "expired"))) 1000 else 0
    },
    .package = "dsprrr"
  )
  slow_mod <- module_fn("x -> a", function(x) {
    file.create(file.path(dir, "expired"))
    Sys.sleep(60)
    list(a = x)
  })
  queued_mod <- module_fn("x -> b", function(x) {
    file.create(file.path(dir, "queued"))
    list(b = x)
  })

  # Each unfinished branch warns.
  expect_warning(
    expect_warning(
      res <- run(
        parallel(slow = slow_mod, queued = queued_mod, .on_error = "null"),
        x = "go",
        .concurrency = concurrency_control(
          backend = "mirai",
          max_active = 1L,
          total_timeout = 60
        ),
        .return_format = "structured"
      ),
      "'slow'",
      class = "dsprrr_parallel_branch_warning"
    ),
    "'queued'",
    class = "dsprrr_parallel_branch_warning"
  )
  expect_false(file.exists(file.path(dir, "queued")))
  expect_null(res$output$queued)
  expect_identical(res$metadata$n_errors, 2L)
  expect_match(res$metadata$branch_errors[["slow"]], "total timeout")
  expect_match(res$metadata$branch_errors[["queued"]], "total timeout")
})

test_that("parallel() counts worker startup towards the total timeout", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  # The pool opens, but no worker ever connects to it.
  testthat::local_mocked_bindings(
    launch_local = function(n, ...) invisible(n),
    .package = "mirai"
  )
  started <- concurrency_elapsed()

  expect_warning(
    res <- run(
      parallel(
        only = module_fn("x -> out", function(x) list(out = x)),
        .on_error = "null"
      ),
      x = "hi",
      .return_format = "structured",
      .concurrency = concurrency_control(backend = "mirai", total_timeout = 0.5)
    ),
    class = "dsprrr_parallel_branch_warning"
  )

  expect_lt(concurrency_elapsed() - started, 15)
  expect_match(res$metadata$branch_errors[["only"]], "total timeout")
})

test_that("a parallel() branch that missed its cancellation does not start", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")
  marker <- withr::local_tempfile()
  branch <- module_fn("x -> out", function(x) {
    file.create(marker)
    list(out = "ran")
  })
  # Expire every task on arrival, without mirai timing it out first.
  testthat::local_mocked_bindings(
    mirai_time_limit = function(seconds) list(ms = NULL, expires_at = 0),
    .package = "dsprrr"
  )

  expect_warning(
    res <- run(
      parallel(only = branch, .on_error = "null"),
      x = "hi",
      .return_format = "structured",
      .concurrency = concurrency_control(backend = "mirai", task_timeout = 60)
    ),
    class = "dsprrr_parallel_branch_warning"
  )

  expect_false(file.exists(marker))
  expect_null(res$output$only)
  expect_identical(res$metadata$n_errors, 1L)
})

test_that("parallel() preserves reduce_best_by_metric() expected label for ensemble branches", {
  local_reset_cache()

  m1 <- module_fn("q -> answer", function(q) list(answer = "wrong"))
  m2 <- module_fn("q -> answer", function(q) list(answer = "right"))
  ens <- ensemble(
    list(m1, m2),
    reduce_fn = reduce_best_by_metric(
      function(pred, expected) as.numeric(identical(pred$answer, expected)),
      expected_field = "expected"
    )
  )
  aux <- module_fn("q -> len: integer", function(q) list(len = nchar(q)))
  par_mod <- parallel(best = ens, length = aux)

  res <- expect_no_warning(
    run(par_mod, q = "hello", expected = "right")
  )
  expect_identical(res$best$answer, "right")
  expect_identical(res$length$len, 5L)

  df <- tibble::tibble(q = c("hi", "world"), expected = c("right", "right"))
  ds <- expect_no_warning(
    run_dataset(par_mod, df, .progress = FALSE)
  )
  expect_identical(ds$result[[1L]]$best$answer, "right")
  expect_identical(ds$result[[2L]]$length$len, 5L)
})

test_that("parallel() enforces finite max_errors budget in sequential and mirai modes", {
  local_reset_cache()

  # 1. Sequential mode with .on_error = "null" stops before queued branch
  seq_ran <- FALSE
  seq_fail <- module_fn("x -> out", function(x) stop("seq boom"))
  seq_next <- module_fn("x -> out", function(x) {
    seq_ran <<- TRUE
    list(out = x)
  })
  par_seq <- parallel(first = seq_fail, second = seq_next, .on_error = "null")
  seq_res <- NULL
  warnings_seq <- character()
  withCallingHandlers(
    {
      seq_res <- run(
        par_seq,
        x = "hi",
        .return_format = "structured",
        .concurrency = concurrency_control(
          backend = "sequential",
          max_errors = 0L
        )
      )
    },
    dsprrr_parallel_branch_warning = function(w) {
      warnings_seq <<- c(warnings_seq, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(seq_ran)
  expect_null(seq_res$output$first)
  expect_null(seq_res$output$second)
  expect_true(isTRUE(seq_res$metadata$branch_metadata$second$cancelled))
  expect_identical(
    seq_res$metadata$branch_metadata$second$cancellation_reason,
    "max_errors"
  )
  expect_length(warnings_seq, 2L)

  skip_if_not_installed("mirai")

  # 2. mirai mode with cancel = TRUE (.on_error = "error") cancels the active
  # branch, skips the queued one, and reports the failure that caused it
  dir <- withr::local_tempdir()
  b_slow <- module_fn("x -> out", function(x) {
    Sys.sleep(30)
    list(out = "late")
  })
  b_fail <- module_fn("x -> out", function(x) stop("root failure"))
  b_queued <- module_fn("x -> out", function(x) {
    file.create(file.path(dir, "queued-ran"))
    list(out = "ran")
  })
  par_err <- parallel(
    slow = b_slow,
    failing = b_fail,
    queued = b_queued,
    .on_error = "error"
  )
  started <- Sys.time()
  expect_error(
    run(
      par_err,
      x = "hi",
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 2L,
        max_errors = 0L
      )
    ),
    "root failure",
    class = "dsprrr_parallel_branch_error"
  )
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 30)
  expect_false(file.exists(file.path(dir, "queued-ran")))

  # 3. mirai mode with cancel = FALSE (.on_error = "null") lets the active
  # branch finish but skips the queued one
  b_fail_marked <- module_fn("x -> out", function(x) {
    file.create(file.path(dir, "failing"))
    stop("first failed")
  })
  b_active_ok <- module_fn("x -> out", function(x) {
    # Outlive the failure, however long the other worker takes to start.
    deadline <- Sys.time() + 20
    while (!file.exists(file.path(dir, "failing")) && Sys.time() < deadline) {
      Sys.sleep(0.01)
    }
    Sys.sleep(0.5)
    list(out = paste0("ok:", x))
  })
  par_no_cancel <- parallel(
    first = b_fail_marked,
    second = b_active_ok,
    third = b_queued,
    .on_error = "null"
  )
  res_no_cancel <- NULL
  warnings_mirai <- character()
  withCallingHandlers(
    {
      res_no_cancel <- run(
        par_no_cancel,
        x = "hi",
        .return_format = "structured",
        .concurrency = concurrency_control(
          backend = "mirai",
          max_active = 2L,
          max_errors = 0L,
          cancel = FALSE
        )
      )
    },
    dsprrr_parallel_branch_warning = function(w) {
      warnings_mirai <<- c(warnings_mirai, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(file.exists(file.path(dir, "queued-ran")))
  expect_null(res_no_cancel$output$first)
  expect_identical(res_no_cancel$output$second$out, "ok:hi")
  expect_null(res_no_cancel$output$third)
  third <- res_no_cancel$metadata$branch_metadata$third
  expect_true(isTRUE(third$cancelled))
  expect_identical(third$cancellation_reason, "max_errors")
  expect_length(warnings_mirai, 2L)
})

test_that("parallel() rejects timeouts and backends it cannot enforce before running branches", {
  local_reset_cache()

  ran <- FALSE
  b1 <- module_fn("x -> out", function(x) {
    ran <<- TRUE
    list(out = x)
  })
  b2 <- module_fn("x -> out", function(x) list(out = paste0(x, "!")))
  par_mod <- parallel(a = b1, b = b2)

  # Explicit sequential backend rejects finite task_timeout and total_timeout
  expect_error(
    run(
      par_mod,
      x = "hi",
      .concurrency = concurrency_control(
        backend = "sequential",
        total_timeout = 1
      )
    ),
    class = "dsprrr_concurrency_unsupported_error"
  )
  expect_error(
    run(
      par_mod,
      x = "hi",
      .concurrency = concurrency_control(
        backend = "sequential",
        task_timeout = 1
      )
    ),
    class = "dsprrr_concurrency_unsupported_error"
  )
  expect_error(
    run(
      par_mod,
      x = "hi",
      .concurrency = concurrency_control(backend = "ellmer")
    ),
    class = "dsprrr_concurrency_unsupported_error"
  )
  expect_false(ran)
})
