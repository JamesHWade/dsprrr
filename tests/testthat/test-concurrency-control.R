concurrency_test_chat <- function(fail_on = NULL) {
  force(fail_on)
  turns <- list()

  chat <- new_test_chat(
    model = "concurrency-test-model",
    chat_structured = function(prompt, ...) {
      prompt <- as.character(prompt)
      if (!is.null(fail_on) && grepl(fail_on, prompt, fixed = TRUE)) {
        error <- simpleError("concurrency test provider failure")
        class(error) <- c("concurrency_test_provider_error", class(error))
        stop(error)
      }
      response <- list(answer = paste0("ok:", prompt))
      turns <<- c(
        turns,
        list(
          ellmer::UserTurn(
            contents = list(ellmer::ContentText(prompt))
          ),
          ellmer::AssistantTurn(
            contents = list(ellmer::ContentText("ok")),
            tokens = c(2L, 1L, 0L),
            cost = 0.001,
            duration = 0.01
          )
        )
      )
      response
    }
  )
  override_test_chat_method(chat, "get_turns", function(...) turns)
  override_test_chat_method(chat, "set_turns", function(value) {
    turns <<- value
    invisible(NULL)
  })
  chat
}

concurrency_test_slow_chat <- function(
  delay,
  marker = NULL,
  fail_on = NULL,
  failed = NULL
) {
  force(delay)
  force(marker)
  force(fail_on)
  # A file that the failing row creates and the other rows wait for, so that
  # the failure comes first however long its worker takes to start.
  force(failed)
  new_test_chat(
    chat_structured = function(prompt, ...) {
      prompt <- as.character(prompt)
      if (!is.null(fail_on) && grepl(fail_on, prompt, fixed = TRUE)) {
        if (!is.null(failed)) {
          file.create(failed)
        }
        error <- simpleError("concurrency test provider failure")
        class(error) <- c("concurrency_test_provider_error", class(error))
        stop(error)
      }
      give_up <- Sys.time() + 30
      while (!is.null(failed) && !file.exists(failed) && Sys.time() < give_up) {
        Sys.sleep(0.01)
      }
      Sys.sleep(delay)
      if (!is.null(marker)) {
        file.create(marker)
      }
      list(answer = paste0("ok:", prompt))
    }
  )
}

concurrency_peak <- function(result) {
  metadata <- lapply(result, `[[`, "metadata")
  ended <- vapply(metadata, function(x) as.numeric(x$timestamp), numeric(1))
  started <- ended -
    vapply(
      metadata,
      function(x) x$latency_ms / 1000,
      numeric(1)
    )
  events <- data.frame(
    time = c(started, ended),
    delta = c(rep(1L, length(started)), rep(-1L, length(ended)))
  )
  events <- events[order(events$time, events$delta), , drop = FALSE]
  max(cumsum(events$delta))
}

test_that("concurrency_control validates every numeric limit", {
  invalid <- list(
    list(max_active = -Inf),
    list(max_active = NaN),
    list(task_timeout = -Inf),
    list(task_timeout = NaN),
    list(total_timeout = -Inf),
    list(total_timeout = NaN),
    list(max_errors = -Inf),
    list(max_errors = NaN)
  )

  for (arguments in invalid) {
    expect_error(
      do.call(concurrency_control, arguments),
      class = "dsprrr_concurrency_config_error"
    )
  }
  expect_error(
    concurrency_control(max_active = 1.5),
    class = "dsprrr_concurrency_config_error"
  )
  expect_error(
    concurrency_control(task_timeout = 0),
    class = "dsprrr_concurrency_config_error"
  )
  expect_error(
    concurrency_control(cancel = NA),
    class = "dsprrr_concurrency_config_error"
  )

  control <- concurrency_control(
    max_active = 2,
    task_timeout = Inf,
    total_timeout = Inf,
    max_errors = Inf
  )
  expect_s3_class(control, "dsprrr_concurrency_control")
  expect_identical(control$max_active, 2L)

  before <- dsprrr:::concurrency_elapsed()
  Sys.sleep(0.001)
  after <- dsprrr:::concurrency_elapsed()
  expect_gte(after, before)
})

test_that("concurrency is the only public batch control", {
  mod <- module(signature("text -> answer"))
  control <- concurrency_control(backend = "sequential", max_active = 3L)

  legacy <- c(".parallel", ".parallel_method")
  expect_identical(
    intersect(legacy, names(formals(dsprrr:::run.Module))),
    character()
  )
  expect_identical(
    intersect(legacy, names(formals(dsprrr:::run_dataset.Module))),
    character()
  )
  expect_identical(
    intersect(legacy, names(formals(dsprrr:::evaluate.Module))),
    character()
  )
  expect_identical(
    intersect(legacy, names(formals(as_vitals_solver))),
    character()
  )
  expect_identical(
    intersect(legacy, names(formals(as_vitals_task))),
    character()
  )
  expect_identical(intersect(legacy, names(formals(mod$run))), character())
  expect_true(".concurrency" %in% names(formals(as_vitals_solver)))
  expect_true(".concurrency" %in% names(formals(as_vitals_task)))

  result <- run(
    mod,
    text = c("a", "b"),
    .llm = concurrency_test_chat(),
    .concurrency = control,
    .return_format = "structured",
    .progress = FALSE,
    .cache = FALSE
  )
  expect_identical(result[[1]]$metadata$requested_workers, 3L)
  expect_identical(result[[1]]$metadata$effective_workers, 1L)

  omitted <- run(
    mod,
    text = c("a", "b"),
    .llm = concurrency_test_chat(),
    .return_format = "structured",
    .progress = FALSE,
    .cache = FALSE
  )
  expect_identical(omitted[[1]]$metadata$requested_backend, "sequential")
  expect_identical(omitted[[1]]$metadata$effective_backend, "sequential")
  expect_identical(get_batch_metadata(omitted), list())
  expect_gte(omitted[[1]]$metadata$latency_ms, 0)
})

test_that("run_dataset forwards explicit concurrency", {
  mod <- module(signature("text -> answer"))
  result <- run_dataset(
    mod,
    data.frame(text = c("a", "b")),
    .llm = concurrency_test_chat(),
    .concurrency = concurrency_control(
      backend = "sequential",
      max_active = 4L
    ),
    .return_format = "structured",
    .progress = FALSE,
    .cache = FALSE
  )

  expect_identical(result$.metadata[[1]]$requested_workers, 4L)
  expect_identical(result$.metadata[[1]]$effective_workers, 1L)
  expect_identical(result$.metadata[[1]]$requested_backend, "sequential")
})

test_that("evaluate forwards explicit concurrency", {
  mod <- module(signature("text -> answer"))
  control <- concurrency_control(backend = "sequential", max_active = 3L)
  result <- evaluate(
    mod,
    data = data.frame(text = c("a", "b"), expected = c("x", "y")),
    metric = function(prediction, expected_row) 1,
    .llm = concurrency_test_chat(),
    .concurrency = control,
    .progress = FALSE
  )

  expect_equal(result$mean_score, 1)
  expect_identical(result$metadata[[1]]$requested_workers, 3L)
  expect_identical(result$metadata[[1]]$effective_workers, 1L)
})

test_that("auto is the only backend that falls back and records why", {
  testthat::local_mocked_bindings(
    concurrency_backend_available = function(backend) {
      identical(backend, "sequential")
    },
    .package = "dsprrr"
  )
  mod <- module(signature("text -> answer"))
  chat <- concurrency_test_chat()
  result <- run(
    mod,
    text = c("a", "b"),
    .llm = chat,
    .concurrency = concurrency_control(
      backend = "auto",
      max_active = 3L
    ),
    .return_format = "structured",
    .progress = FALSE,
    .cache = FALSE
  )

  expect_identical(result[[1]]$metadata$requested_backend, "auto")
  expect_identical(result[[1]]$metadata$effective_backend, "sequential")
  expect_identical(result[[1]]$metadata$requested_workers, 3L)
  expect_identical(result[[1]]$metadata$effective_workers, 1L)
  expect_match(
    result[[1]]$metadata$fallback_reason,
    "unavailable|trusted ellmer"
  )

  expect_error(
    run(
      mod,
      text = c("a", "b"),
      .llm = chat,
      .concurrency = concurrency_control(backend = "ellmer")
    ),
    class = "dsprrr_concurrency_backend_unavailable"
  )
})

test_that("auto uses sequential execution for one worker and test Chats", {
  ellmer_calls <- 0L
  testthat::local_mocked_bindings(
    parallel_chat_structured = function(...) {
      ellmer_calls <<- ellmer_calls + 1L
      stop("native ellmer should not run")
    },
    .package = "ellmer"
  )
  mod <- module(signature("text -> answer"))

  one <- run(
    mod,
    text = c("a", "b"),
    .llm = concurrency_test_chat(),
    .concurrency = concurrency_control(backend = "auto", max_active = 1L),
    .return_format = "structured",
    .progress = FALSE,
    .cache = FALSE
  )
  opaque <- run(
    mod,
    text = c("c", "d"),
    .llm = concurrency_test_chat(),
    .concurrency = concurrency_control(backend = "auto", max_active = 3L),
    .return_format = "structured",
    .progress = FALSE,
    .cache = FALSE
  )

  expect_identical(ellmer_calls, 0L)
  expect_true(all(vapply(
    one,
    function(row) identical(row$metadata$effective_backend, "sequential"),
    logical(1)
  )))
  expect_match(one[[1]]$metadata$fallback_reason, "max_active = 1")
  expect_true(all(vapply(
    opaque,
    function(row) identical(row$metadata$effective_backend, "sequential"),
    logical(1)
  )))
  expect_match(opaque[[1]]$metadata$fallback_reason, "trusted ellmer")
})

test_that("ellmer rejects unenforceable timeouts before provider work", {
  calls <- 0L
  testthat::local_mocked_bindings(
    parallel_chat_structured = function(...) {
      calls <<- calls + 1L
      stop("should not run")
    },
    .package = "ellmer"
  )
  mod <- module(signature("text -> answer"))
  expect_error(
    run(
      mod,
      text = c("a", "b"),
      .llm = concurrency_test_chat(),
      .concurrency = concurrency_control(
        backend = "ellmer",
        total_timeout = 1
      )
    ),
    class = "dsprrr_concurrency_unsupported_error"
  )
  expect_identical(calls, 0L)
})

test_that("ellmer receives the exact requested max_active for N one and two", {
  observed <- list()
  testthat::local_mocked_bindings(
    parallel_chat_structured = function(
      chat,
      prompts,
      type,
      max_active,
      on_error,
      ...
    ) {
      observed[[length(observed) + 1L]] <<- c(
        max_active = max_active,
        rows = length(prompts)
      )
      tibble::tibble(
        answer = seq_along(prompts),
        .error = rep(list(NULL), length(prompts))
      )
    },
    .package = "ellmer"
  )

  for (workers in 1:2) {
    mod <- module(signature("text -> answer"))
    run(
      mod,
      text = c("a", "b", "c"),
      .llm = concurrency_test_chat(),
      .concurrency = concurrency_control(
        backend = "ellmer",
        max_active = workers
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    )
  }

  expect_identical(
    vapply(observed[1:3], `[[`, numeric(1), "max_active"),
    rep(1, 3)
  )
  expect_identical(
    vapply(observed[4:5], `[[`, numeric(1), "max_active"),
    rep(2, 2)
  )
  expect_identical(
    vapply(observed, `[[`, numeric(1), "rows"),
    c(1, 1, 1, 2, 1)
  )
})

test_that("ellmer error budgets stop later bounded waves", {
  calls <- 0L
  testthat::local_mocked_bindings(
    parallel_chat_structured = function(prompts, max_active, ...) {
      calls <<- calls + 1L
      tibble::tibble(
        answer = c(NA_character_, "second"),
        .error = list(simpleError("ellmer wave failed"), NULL)
      )
    },
    .package = "ellmer"
  )
  mod <- module(signature("text -> answer"))
  expect_warning(
    result <- run(
      mod,
      text = letters[1:5],
      .llm = concurrency_test_chat(),
      .concurrency = concurrency_control(
        backend = "ellmer",
        max_active = 2L,
        max_errors = 0L
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "error budget"
  )

  expect_identical(calls, 1L)
  expect_match(result[[1]]$metadata$error, "ellmer wave failed")
  waves <- get_batch_metadata(result)$waves
  expect_length(waves, 1L)
  expect_identical(waves[[1]]$indices, 1:2)
  expect_identical(
    vapply(get_metadata(result), `[[`, numeric(1), "latency_ms"),
    rep(NA_real_, 5L)
  )
  expect_equal(result[[2]]$output$answer, "second")
  expect_true(all(vapply(
    result[3:5],
    function(row) identical(row$metadata$cancellation_reason, "max_errors"),
    logical(1)
  )))
  expect_identical(
    vapply(result, function(row) row$metadata$batch_index, integer(1)),
    1:5
  )
})

test_that("specialized Predict batches reject controls before topology work", {
  profiles <- 0L
  testthat::local_mocked_bindings(
    new_dsprrr_mirai_profile = function() {
      profiles <<- profiles + 1L
      "should-not-exist"
    },
    .package = "dsprrr"
  )
  mod <- react(signature("question -> answer"))
  expect_error(
    run(
      mod,
      question = c("a", "b"),
      .concurrency = concurrency_control(backend = "mirai", max_active = 2L)
    ),
    class = "dsprrr_batch_unsupported_module"
  )
  expect_identical(profiles, 0L)
})

test_that("generic Module batches reject concurrency before forward work", {
  ProbeModule <- R6::R6Class(
    "ConcurrencyProbeModule",
    inherit = dsprrr:::Module,
    public = list(
      calls = 0L,
      initialize = function() {
        super$initialize(signature("text -> answer"))
      },
      forward = function(batch, .llm = NULL, trace = TRUE, ...) {
        self$calls <- self$calls + 1L
        tibble::tibble(
          output = list("unexpected"),
          chat = list(NULL),
          metadata = list(list())
        )
      }
    )
  )
  control <- concurrency_control(backend = "ellmer", max_active = 2L)

  mod <- ProbeModule$new()
  expect_error(
    run(mod, text = c("a", "b"), .concurrency = control),
    class = "dsprrr_batch_unsupported_module"
  )
  expect_identical(mod$calls, 0L)
  expect_length(mod$state$traces, 0L)

  direct <- ProbeModule$new()
  expect_error(
    direct$run(text = c("a", "b"), .concurrency = control),
    class = "dsprrr_batch_unsupported_module"
  )
  expect_identical(direct$calls, 0L)
  expect_length(direct$state$traces, 0L)
})

test_that("mirai enforces actual peak concurrency for N one and two", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")

  # One row more than the limit is enough to expose an extra active row. Rows
  # stay slow so that staggered worker startup cannot hide the overlap.
  run_with <- function(workers) {
    mod <- module(signature("text -> answer"))
    mod$chat <- concurrency_test_slow_chat(delay = 1)
    run(
      mod,
      text = letters[seq_len(workers + 1L)],
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = workers,
        total_timeout = 30
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    )
  }

  one <- run_with(1L)
  two <- run_with(2L)
  expect_identical(concurrency_peak(one), 1L)
  expect_identical(concurrency_peak(two), 2L)
  expect_true(all(vapply(
    two,
    function(row) identical(row$metadata$effective_workers, 2L),
    logical(1)
  )))
})

test_that("mirai preserves the user-owned default topology", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")

  before <- mirai::status()$connections
  created_default <- identical(before, 0L)
  if (created_default) {
    mirai::daemons(1L)
    withr::defer(mirai::daemons(0L, sync = TRUE))
    before <- mirai::status()$connections
  }

  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_chat()
  run(
    mod,
    text = c("a", "b"),
    .concurrency = concurrency_control(
      backend = "mirai",
      max_active = 2L,
      total_timeout = 60
    ),
    .progress = FALSE,
    .cache = FALSE
  )

  expect_identical(mirai::status()$connections, before)
  probe <- mirai::mirai(42L)
  deadline <- dsprrr:::concurrency_elapsed() + 60
  while (
    mirai::unresolved(probe) &&
      dsprrr:::concurrency_elapsed() < deadline
  ) {
    Sys.sleep(0.005)
  }
  if (mirai::unresolved(probe)) {
    stop(
      "Mirai topology probe did not resolve within 5 seconds.",
      call. = FALSE
    )
  }
  expect_identical(probe[["data"]], 42L)
})

test_that("mirai teardown reuses an expired absolute deadline", {
  skip_on_cran()
  daemons_calls <- list()
  testthat::local_mocked_bindings(
    daemons = function(n, sync, .compute) {
      daemons_calls <<- append(
        daemons_calls,
        list(list(n = n, sync = sync, profile = .compute))
      )
      invisible(FALSE)
    },
    status = function(.compute) {
      list(
        connections = 1L,
        mirai = c(awaiting = 0L, executing = 1L)
      )
    },
    .package = "mirai"
  )
  testthat::local_mocked_bindings(
    concurrency_elapsed = function() 10,
    .package = "dsprrr"
  )

  error <- tryCatch(
    dsprrr:::shutdown_dsprrr_mirai_profile(
      profile = "dsprrr-expired-deadline",
      deadline = 9
    ),
    error = identity
  )
  expect_s3_class(error, "dsprrr_mirai_teardown_timeout")
  expect_identical(error$profile, "dsprrr-expired-deadline")
  expect_identical(error$deadline, 9)
  expect_identical(
    daemons_calls,
    list(list(
      n = 0L,
      sync = FALSE,
      profile = "dsprrr-expired-deadline"
    ))
  )
})

test_that("mirai teardown waits for stopped workers before resetting", {
  skip_if_not_installed("mirai")

  # Resetting while a worker is replying can deadlock in native code. Script the
  # worker's status, because real reply times depend on the platform and load.
  reset_after <- function(busy_polls) {
    polls <- 0L
    executing_at_reset <- NULL
    executing <- function() as.integer(polls <= busy_polls)
    testthat::local_mocked_bindings(
      status = function(...) {
        polls <<- polls + 1L
        list(
          connections = 0L,
          daemons = 0L,
          mirai = c(awaiting = 0L, executing = executing(), completed = 0L)
        )
      },
      daemons = function(...) {
        executing_at_reset <<- executing()
        # The reset ends any worker that is still running.
        busy_polls <<- 0L
        invisible(FALSE)
      },
      .package = "mirai"
    )
    # An expired deadline must not skip the wait.
    stopped <- dsprrr:::shutdown_dsprrr_mirai_profile(
      "scripted",
      deadline = dsprrr:::concurrency_elapsed() - 1
    )
    expect_true(stopped)
    executing_at_reset
  }

  expect_identical(reset_after(busy_polls = 3L), 0L)
  # A worker that never replies cannot hold up the reset.
  expect_identical(reset_after(busy_polls = 1e6), 1L)
})

test_that("mirai teardown ends a worker that missed its stop request", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")

  profile <- dsprrr:::new_dsprrr_mirai_profile()
  mirai::daemons(1L, dispatcher = TRUE, .compute = profile)
  withr::defer(mirai::daemons(0L, .compute = profile))
  started <- withr::local_tempfile()
  finished <- withr::local_tempfile()
  task <- mirai::mirai(
    {
      file.create(started)
      # Short sleeps, because Windows is slow to interrupt a long one.
      for (step in seq_len(70L)) {
        Sys.sleep(0.01)
      }
      file.create(finished)
    },
    started = started,
    finished = finished,
    .compute = profile
  )
  started_by <- Sys.time() + 30
  while (!file.exists(started) && Sys.time() < started_by) {
    Sys.sleep(0.01)
  }
  expect_true(file.exists(started))

  # Leaving the task out sends no stop request, as if mirai had dropped it.
  expect_true(dsprrr:::shutdown_dsprrr_mirai_profile(profile))
  Sys.sleep(1.5)
  expect_false(file.exists(finished))
})

# Workers read this file when they start. Theirs is the only R that does.
local_worker_startup <- function(code, env = parent.frame()) {
  path <- withr::local_tempfile(.local_envir = env)
  writeLines(code, path)
  withr::local_envvar(R_PROFILE_USER = path, .local_envir = env)
}

test_that("workers that die while starting are an error", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  local_worker_startup("quit(status = 1)")
  withr::local_options(dsprrr.mirai_startup_timeout = 1)
  profile <- dsprrr:::new_dsprrr_mirai_profile()

  expect_error(
    dsprrr:::start_dsprrr_mirai_profile(profile, workers = 2L),
    "0 of 2 workers connected",
    class = "dsprrr_mirai_startup_error"
  )
  expect_true(dsprrr:::mirai_profile_is_unoccupied(profile))

  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_chat()
  expect_error(
    run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(backend = "mirai", max_active = 2L),
      .progress = FALSE
    ),
    class = "dsprrr_concurrency_backend_error"
  )
})

test_that("waiting for workers allows for each one that connects", {
  clock <- 0
  connections <- c(0L, 1L, 1L, 2L)
  polls <- 0L
  testthat::local_mocked_bindings(
    concurrency_elapsed = function() clock,
    .package = "dsprrr"
  )
  testthat::local_mocked_bindings(
    daemons = function(...) invisible(TRUE),
    launch_local = function(...) invisible(2L),
    status = function(...) {
      # Each worker takes 50 seconds, which is 100 in total.
      polls <<- polls + 1L
      clock <<- clock + 25
      list(connections = connections[[polls]])
    },
    .package = "mirai"
  )
  expect_true(
    dsprrr:::start_dsprrr_mirai_profile("scripted", workers = 2L, patience = 60)
  )
})

test_that("a total timeout also ends the wait for workers", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  local_worker_startup("Sys.sleep(20)")

  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_chat()
  started <- dsprrr:::concurrency_elapsed()
  expect_warning(
    result <- run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 2L,
        total_timeout = 0.5
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "timed out"
  )
  expect_lt(dsprrr:::concurrency_elapsed() - started, 15)
  for (row in result) {
    expect_identical(row$metadata$cancellation_reason, "total_timeout")
  }
})

test_that("expired mirai batch deadlines launch no worker tasks", {
  skip_on_cran()
  launches <- 0L
  ticks <- c(0, 1)
  tick <- 0L
  testthat::local_mocked_bindings(
    new_dsprrr_mirai_profile = function() "dsprrr-expired-before-launch",
    mirai_profile_is_unoccupied = function(...) TRUE,
    shutdown_dsprrr_mirai_profile = function(...) TRUE,
    concurrency_elapsed = function() {
      tick <<- tick + 1L
      ticks[[min(tick, length(ticks))]]
    },
    .package = "dsprrr"
  )
  testthat::local_mocked_bindings(
    daemons = function(...) invisible(TRUE),
    mirai = function(...) {
      launches <<- launches + 1L
      stop("worker launched after its batch deadline")
    },
    .package = "mirai"
  )

  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_chat()
  expect_warning(
    result <- run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 1L,
        total_timeout = 1e-9
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "timed out"
  )

  expect_identical(launches, 0L)
  expect_length(result, 2L)
  expect_true(all(vapply(
    result,
    function(row) {
      identical(
        row$metadata$cancellation_reason,
        "total_timeout"
      ) &&
        identical(
          row$metadata$error_class,
          "dsprrr_mirai_timeout_error"
        )
    },
    logical(1)
  )))
})

test_that("mirai refuses to claim an occupied named profile", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")

  profile <- paste0(
    "dsprrr-user-owned-",
    Sys.getpid(),
    "-",
    basename(tempfile())
  )
  mirai::daemons(1L, .compute = profile)
  withr::defer(mirai::daemons(0L, sync = TRUE, .compute = profile))
  deadline <- dsprrr:::concurrency_elapsed() + 60
  while (
    mirai::status(.compute = profile)$connections < 1L &&
      dsprrr:::concurrency_elapsed() < deadline
  ) {
    Sys.sleep(0.005)
  }
  before <- mirai::status(.compute = profile)$connections
  expect_identical(before, 1L)
  testthat::local_mocked_bindings(
    new_dsprrr_mirai_profile = function(...) profile,
    .package = "dsprrr"
  )

  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_chat()
  expect_error(
    run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 1L,
        total_timeout = 5
      ),
      .progress = FALSE,
      .cache = FALSE
    ),
    class = "dsprrr_mirai_profile_collision"
  )
  expect_identical(mirai::status(.compute = profile)$connections, before)
})

test_that("unexpected scheduler aborts drain owned profiles observably", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")

  before <- mirai::status()$connections
  if (identical(before, 0L)) {
    mirai::daemons(1L)
    withr::defer(mirai::daemons(0L, sync = TRUE))
    before <- mirai::status()$connections
  }
  profile <- paste0("dsprrr-forced-abort-", Sys.getpid())
  original_shutdown <- dsprrr:::shutdown_dsprrr_mirai_profile
  testthat::local_mocked_bindings(
    new_dsprrr_mirai_profile = function() profile,
    shutdown_dsprrr_mirai_profile = function(...) {
      original_shutdown(...)
      FALSE
    },
    .package = "dsprrr"
  )
  testthat::local_mocked_bindings(
    mirai = function(...) stop("forced scheduler launch failure"),
    .package = "mirai"
  )

  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_chat()
  warnings <- list()
  error <- tryCatch(
    withCallingHandlers(
      run(
        mod,
        text = c("a", "b"),
        .concurrency = concurrency_control(
          backend = "mirai",
          max_active = 1L,
          total_timeout = 60
        ),
        .progress = FALSE,
        .cache = FALSE
      ),
      warning = function(warning) {
        warnings <<- c(warnings, list(warning))
        invokeRestart("muffleWarning")
      }
    ),
    error = identity
  )

  expect_s3_class(error, "error")
  expect_match(conditionMessage(error), "forced scheduler launch failure")
  expect_true(any(vapply(
    warnings,
    inherits,
    logical(1),
    what = "dsprrr_mirai_teardown_warning"
  )))
  expect_identical(mirai::status()$connections, before)
  expect_identical(dsprrr:::mirai_profile_is_drained(profile), TRUE)
})

test_that("mirai cleanup completes before warnings become errors", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")

  profile <- paste0("dsprrr-warn2-", Sys.getpid(), "-", basename(tempfile()))
  testthat::local_mocked_bindings(
    new_dsprrr_mirai_profile = function(...) profile,
    .package = "dsprrr"
  )
  withr::local_options(list(warn = 2L))
  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_slow_chat(delay = 0.01, fail_on = "FAIL")

  expect_error(
    run(
      mod,
      text = c("FAIL", "success"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 1L,
        total_timeout = 60
      ),
      .progress = FALSE,
      .cache = FALSE
    ),
    class = "error"
  )
  expect_identical(dsprrr:::mirai_profile_is_drained(profile), TRUE)
})

test_that("mirai task timeouts halt work before return", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")
  marker <- withr::local_tempfile()
  unlink(marker)
  mod <- module(signature("text -> answer"))
  # Long enough that a slow machine returns before the task could finish.
  mod$chat <- concurrency_test_slow_chat(delay = 1.5, marker = marker)

  expect_warning(
    result <- run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 1L,
        task_timeout = 0.03,
        total_timeout = 60
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "timed out"
  )

  Sys.sleep(1.6)
  expect_false(file.exists(marker))
  expect_length(result, 2L)
  for (row in result) {
    expect_identical(row$metadata$error_class, "dsprrr_mirai_timeout_error")
    expect_identical(row$metadata$cancellation_reason, "task_timeout")
    expect_identical(row$metadata$effective_workers, 1L)
    expect_gte(row$metadata$latency_ms, 20)
    # Returned before the 1.5 second call could have finished
    expect_lt(row$metadata$latency_ms, 1500)
  }
})

test_that("a worker that missed its cancellation does not call the model", {
  calls <- 0L
  chat <- new_test_chat(
    chat_structured = function(...) {
      calls <<- calls + 1L
      "answer"
    }
  )
  work <- function(expires_at) {
    dsprrr:::mirai_batch_worker(
      i = 1L,
      requests = list(list(payload = "hello")),
      output_type = ellmer::type_string(),
      llm_template = chat,
      expires_at = expires_at
    )
  }

  expired <- work(nanonext::mclock() - 1)
  expect_true(dsprrr:::is_mirai_timeout_record(expired))
  expect_identical(calls, 0L)

  expect_true(work(nanonext::mclock() + 60000)$ok)
  expect_true(work(Inf)$ok)
})

test_that("rows that expire in the worker are reported as timed out", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")
  marker <- withr::local_tempfile()
  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_slow_chat(delay = 0, marker = marker)
  # Expire every task on arrival, without mirai timing it out first.
  testthat::local_mocked_bindings(
    mirai_time_limit = function(seconds) list(ms = NULL, expires_at = 0),
    .package = "dsprrr"
  )

  expect_warning(
    result <- run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 1L,
        task_timeout = 60
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "timed out"
  )

  expect_false(file.exists(marker))
  for (row in result) {
    expect_identical(row$metadata$error_class, "dsprrr_mirai_timeout_error")
    expect_identical(row$metadata$cancellation_reason, "task_timeout")
  }
})

test_that("mirai total timeouts cancel active and quarantine queued work", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")
  marker <- withr::local_tempfile()
  unlink(marker)
  mod <- module(signature("text -> answer"))
  # Long enough that a slow machine returns before the task could finish.
  mod$chat <- concurrency_test_slow_chat(delay = 1.5, marker = marker)

  expect_warning(
    result <- run(
      mod,
      text = c("a", "b"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 1L,
        total_timeout = 0.03
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "timed out"
  )

  Sys.sleep(1.6)
  expect_false(file.exists(marker))
  expect_true(all(vapply(
    result,
    function(row) {
      identical(row$metadata$error_class, "dsprrr_mirai_timeout_error") &&
        identical(row$metadata$cancellation_reason, "total_timeout")
    },
    logical(1)
  )))
})

test_that("mirai error budgets cancel active work and preserve row order", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")
  marker <- withr::local_tempfile()
  unlink(marker)
  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_slow_chat(
    fail_on = "FAIL",
    failed = withr::local_tempfile(),
    delay = 1.5,
    marker = marker
  )

  expect_warning(
    result <- run(
      mod,
      text = c("FAIL", "active", "queued"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 2L,
        max_errors = 0L,
        # Includes worker startup, which is slow on a busy machine.
        total_timeout = 60,
        cancel = TRUE
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "error budget"
  )

  Sys.sleep(1.6)
  expect_false(file.exists(marker))
  expect_identical(
    result[[1]]$metadata$error_class,
    "concurrency_test_provider_error"
  )
  expect_true(all(vapply(
    result[2:3],
    function(row) identical(row$metadata$cancellation_reason, "max_errors"),
    logical(1)
  )))
  expect_identical(
    vapply(result, function(row) row$metadata$batch_index, integer(1)),
    1:3
  )
  expect_identical(
    vapply(
      mod$state$traces,
      function(trace) trace$metadata$batch_index,
      integer(1)
    ),
    1:3
  )
})

test_that("mirai cancel false drains active work and quarantines queued rows", {
  skip_on_cran()
  skip_if_not_installed("mirai")
  skip_if(nzchar(Sys.getenv("R_COVR")), "mirai workers interfere with covr")
  marker <- withr::local_tempfile()
  unlink(marker)
  mod <- module(signature("text -> answer"))
  mod$chat <- concurrency_test_slow_chat(
    fail_on = "FAIL",
    failed = withr::local_tempfile(),
    delay = 0.5,
    marker = marker
  )

  expect_warning(
    result <- run(
      mod,
      text = c("FAIL", "active", "queued"),
      .concurrency = concurrency_control(
        backend = "mirai",
        max_active = 2L,
        max_errors = 0L,
        # Includes worker startup, which is slow on a busy machine.
        total_timeout = 60,
        cancel = FALSE
      ),
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    ),
    "error budget"
  )

  expect_true(file.exists(marker))
  expect_identical(
    result[[1]]$metadata$error_class,
    "concurrency_test_provider_error"
  )
  expect_true(is.na(result[[2]]$metadata$error))
  expect_false(result[[2]]$metadata$cancelled)
  expect_identical(result[[3]]$metadata$cancellation_reason, "max_errors")
  expect_true(result[[3]]$metadata$cancelled)
  expect_identical(
    vapply(result, function(row) row$metadata$batch_index, integer(1)),
    1:3
  )
})
