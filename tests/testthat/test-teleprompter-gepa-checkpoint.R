test_that("GEPA checkpoint writes retain nullable schema fields", {
  testthat::local_mocked_bindings(
    optimizer_checkpoint_write = function(...) invisible(NULL),
    .package = "dsprrr"
  )
  program <- gepa_resume_test_program()
  state <- gepa_checkpoint_initial_state(
    program,
    gepa_checkpoint_supported_program(program)
  )
  expect_no_error(gepa_checkpoint_write(list(), state))
  missing_best_key <- state
  missing_best_key$best_record_key <- NULL
  expect_error(
    gepa_checkpoint_write(list(), missing_best_key),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )
})

test_that("checkpointed GEPA completes and terminal resume makes no calls", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  task_chat <- gepa_resume_test_chat("gepa-task-resume")
  reflection_chat <- gepa_resume_test_chat("gepa-reflection-resume")

  result <- gepa_resume_test_compile(
    path,
    task_chat = task_chat,
    reflection_chat = reflection_chat
  )
  expect_identical(gepa_test_metadata(result)$resume_supported, TRUE)
  expect_identical(mocks$eval_calls$n, 4L)
  expect_identical(mocks$proposal_calls$n, 1L)
  checkpoint <- optimizer_checkpoint_read(path)
  expect_identical(checkpoint$progress$phase, "complete")
  expect_identical(checkpoint$budget$provider_calls, 1L)
  expect_identical(checkpoint$budget$metric_calls, 4L)
  expect_true(all(vapply(
    checkpoint$progress$search_state$all_records,
    function(record) isTRUE(record$complete),
    logical(1)
  )))

  resumed <- gepa_resume_test_compile(
    path,
    resume = TRUE,
    task_chat = task_chat,
    reflection_chat = reflection_chat
  )
  expect_identical(mocks$eval_calls$n, 4L)
  expect_identical(mocks$proposal_calls$n, 1L)
  expect_length(task_chat$get_turns(), 0L)
  expect_length(reflection_chat$get_turns(), 0L)
  expect_identical(
    gepa_test_metadata(resumed)$best_scores,
    gepa_test_metadata(result)$best_scores
  )
})

test_that("checkpointed GEPA resumes an already committed proposal", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  original_writer <- optimizer_checkpoint_write
  interrupted <- new.env(parent = emptyenv())
  interrupted$done <- FALSE
  testthat::local_mocked_bindings(
    optimizer_checkpoint_write = function(
      context,
      phase,
      search_state,
      ...
    ) {
      result <- original_writer(context, phase, search_state, ...)
      if (
        !interrupted$done &&
          identical(phase, "evaluating") &&
          length(search_state$population) == 2L &&
          length(search_state$all_records) == 0L &&
          is.null(search_state$active_proposal)
      ) {
        interrupted$done <- TRUE
        stop("injected interruption after proposal commit")
      }
      result
    },
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)

  expect_error(
    gepa_resume_test_compile(path),
    "injected interruption after proposal commit"
  )
  expect_identical(mocks$proposal_calls$n, 1L)
  committed <- optimizer_checkpoint_read(path)
  expect_identical(committed$progress$phase, "evaluating")
  expect_length(committed$progress$search_state$population, 2L)
  expect_null(committed$progress$search_state$active_proposal)

  completed <- gepa_resume_test_compile(path, resume = TRUE)
  expect_identical(mocks$proposal_calls$n, 1L)
  expect_identical(mocks$eval_calls$n, 4L)
  expect_false(gepa_test_metadata(completed)$partial)
})

test_that("checkpointed GEPA retains planned generation decisions and RNG", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  original_writer <- optimizer_checkpoint_write
  interrupted <- new.env(parent = emptyenv())
  interrupted$done <- FALSE
  testthat::local_mocked_bindings(
    optimizer_checkpoint_write = function(
      context,
      phase,
      search_state,
      ...
    ) {
      result <- original_writer(context, phase, search_state, ...)
      plan <- search_state$active_proposal
      if (
        !interrupted$done &&
          identical(phase, "proposing") &&
          !is.null(plan) &&
          isTRUE(plan$mutation)
      ) {
        interrupted$done <- TRUE
        stop("injected interruption after generation plan commit")
      }
      result
    },
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  full_path <- withr::local_tempfile(fileext = ".rds")
  unlink(c(path, full_path))
  teleprompter <- GEPA(
    metric = function(prediction, expected) {
      as.numeric(identical(prediction, expected$answer))
    },
    population_size = 2L,
    generations = 2L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "current_best",
    seed = 86L,
    verbose = FALSE
  )
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )
  withr::local_seed(911L)
  caller_rng <- get(".Random.seed", envir = globalenv())

  expect_error(
    gepa_resume_test_compile(
      path,
      teleprompter = teleprompter,
      trainset = dataset
    ),
    "injected interruption after generation plan commit"
  )
  expect_identical(get(".Random.seed", envir = globalenv()), caller_rng)
  planned <- optimizer_checkpoint_read(path)
  plan <- planned$progress$search_state$active_proposal
  expect_identical(planned$progress$phase, "proposing")
  expect_identical(plan$kind, "generation")
  expect_true(plan$mutation)
  expect_identical(mocks$proposal_calls$n, 1L)

  resumed <- gepa_resume_test_compile(
    path,
    teleprompter = teleprompter,
    trainset = dataset,
    resume = TRUE
  )
  resumed_checkpoint <- optimizer_checkpoint_read(path)
  expect_identical(get(".Random.seed", envir = globalenv()), caller_rng)
  expect_identical(mocks$proposal_calls$n, 3L)
  expect_identical(mocks$eval_calls$n, 8L)

  full_mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = full_mocks$eval_program,
    gepa_propose_component_instructions = full_mocks$propose,
    .package = "dsprrr"
  )
  full <- gepa_resume_test_compile(
    full_path,
    teleprompter = teleprompter,
    trainset = dataset
  )
  full_checkpoint <- optimizer_checkpoint_read(full_path)
  expect_identical(full_mocks$proposal_calls$n, 3L)
  expect_identical(full_mocks$eval_calls$n, 8L)
  expect_identical(
    resumed_checkpoint$progress$search_state$all_records,
    full_checkpoint$progress$search_state$all_records
  )
  expect_identical(
    resumed_checkpoint$rng,
    full_checkpoint$rng
  )
  expect_identical(
    gepa_test_metadata(resumed)$best_scores,
    gepa_test_metadata(full)$best_scores
  )
  expect_identical(
    resumed_checkpoint$budget[c(
      "attempts",
      "successes",
      "total_errors",
      "metric_calls",
      "provider_calls",
      "trials"
    )],
    full_checkpoint$budget[c(
      "attempts",
      "successes",
      "total_errors",
      "metric_calls",
      "provider_calls",
      "trials"
    )]
  )
})

test_that("checkpointed GEPA resumes after a durable validation row", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)

  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 1L)
  )
  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(mocks$eval_calls$n, 1L)
  before <- optimizer_checkpoint_read(path)
  before_state <- before$progress$search_state
  expect_identical(before_state$phase, "evaluating")
  expect_length(before_state$active_evaluation$rows, 1L)
  expect_identical(before_state$active_evaluation$rows[[1L]]$row_index, 1L)
  stopped <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 1L),
    resume = TRUE
  )
  expect_true(gepa_test_metadata(stopped)$partial)
  expect_identical(mocks$eval_calls$n, 1L)
  expect_identical(mocks$proposal_calls$n, 1L)
  lowered <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 0L),
    resume = TRUE
  )
  expect_true(gepa_test_metadata(lowered)$partial)
  expect_identical(mocks$eval_calls$n, 1L)
  expect_identical(mocks$proposal_calls$n, 1L)

  completed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    resume = TRUE
  )
  expect_identical(mocks$eval_calls$n, 4L)
  expect_identical(mocks$proposal_calls$n, 1L)
  expect_false(gepa_test_metadata(completed)$partial)
  expect_identical(
    optimizer_checkpoint_read(path)$budget$metric_calls,
    4L
  )
})

test_that("checkpointed GEPA preserves NULL predictions across resume", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      n <- nrow(dataset)
      EvalResult(
        examples = data.frame(
          score = rep(1, n),
          error = rep(NA_character_, n),
          predicted = I(rep(list(NULL), n)),
          feedback = rep(NA_character_, n)
        ),
        mean_score = 1,
        n_evaluated = as.integer(n),
        n_errors = 0L,
        provider_calls = 0L,
        metric_calls = as.integer(n),
        provider_usage_unknown = FALSE,
        token_usage_unknown = FALSE
      )
    },
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  dataset <- data.frame(question = c("q1", "q2"), answer = c("a1", "a2"))
  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 1L),
    trainset = dataset
  )
  expect_true(gepa_test_metadata(partial)$partial)
  checkpoint <- optimizer_checkpoint_read(path)
  saved_row <- checkpoint$progress$search_state$active_evaluation$rows[[1L]]
  expect_true("predicted" %in% names(saved_row))
  expect_null(saved_row$predicted)

  completed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    trainset = dataset,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(completed)$partial)
  state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_true(all(vapply(
    state$all_records,
    function(record) {
      rows <- record$metric_rows[[1L]]
      length(rows) == nrow(dataset) &&
        all(vapply(
          rows,
          function(row) {
            "predicted" %in% names(row) && is.null(row$predicted)
          },
          logical(1)
        ))
    },
    logical(1)
  )))
})

test_that("checkpointed GEPA validates identity and closed state before work", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )
  gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 1L),
    trainset = dataset
  )
  call_counts <- c(mocks$eval_calls$n, mocks$proposal_calls$n)

  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      trainset = transform(dataset, answer = c("changed", "a2")),
      resume = TRUE
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      trainset = dataset,
      task_model = "changed-task-model",
      resume = TRUE
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      trainset = dataset,
      reflection_system_prompt = "Changed reflection semantics",
      resume = TRUE
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      trainset = dataset,
      teleprompter = GEPA(
        metrics = gepa_resume_test_metrics(),
        population_size = 2L,
        generations = 1L,
        mutation_rate = 1,
        crossover_rate = 0,
        selection = "current_best",
        seed = 21L,
        verbose = FALSE,
        reflection_temperature = 0.8
      ),
      resume = TRUE
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  expect_identical(c(mocks$eval_calls$n, mocks$proposal_calls$n), call_counts)

  checkpoint <- optimizer_checkpoint_read(path)
  legacy <- checkpoint
  legacy$optimizer$version <- 1L
  legacy$integrity <- optimizer_checkpoint_integrity(legacy)
  saveRDS(legacy, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      trainset = dataset,
      resume = TRUE
    ),
    "optimizer.version",
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  expect_identical(c(mocks$eval_calls$n, mocks$proposal_calls$n), call_counts)

  checkpoint$progress$search_state$candidate_index <- 0L
  checkpoint$integrity <- optimizer_checkpoint_integrity(checkpoint)
  saveRDS(checkpoint, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      trainset = dataset,
      resume = TRUE
    ),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )
  expect_identical(c(mocks$eval_calls$n, mocks$proposal_calls$n), call_counts)
})

test_that("checkpointed GEPA rejects tampered scores and winners before work", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  gepa_resume_test_compile(path)
  checkpoint <- optimizer_checkpoint_read(path)
  state <- checkpoint$progress$search_state
  record_keys <- names(state$all_records)
  expect_length(record_keys, 2L)
  expect_false(identical(state$best_record_key, record_keys[[1L]]))
  call_counts <- c(mocks$eval_calls$n, mocks$proposal_calls$n)

  bad_score <- checkpoint
  bad_score$progress$search_state$all_records[[record_keys[[1L]]]]$scores[[
    1L
  ]] <- 999
  bad_score$integrity <- optimizer_checkpoint_integrity(bad_score)
  saveRDS(bad_score, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(path, resume = TRUE),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )

  bad_discovery_count <- checkpoint
  bad_discovery_count$progress$search_state$all_records[[record_keys[[
    1L
  ]]]]$discovery_metric_calls <-
    bad_discovery_count$progress$search_state$all_records[[record_keys[[
      1L
    ]]]]$discovery_metric_calls +
    1L
  bad_discovery_count$integrity <- optimizer_checkpoint_integrity(
    bad_discovery_count
  )
  saveRDS(bad_discovery_count, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(path, resume = TRUE),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )

  bad_summary <- checkpoint
  bad_summary$progress$search_state$all_generations[["1"]]$n_selectable <- 99L
  bad_summary$integrity <- optimizer_checkpoint_integrity(bad_summary)
  saveRDS(bad_summary, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(path, resume = TRUE),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )

  removed_summaries <- checkpoint
  removed_summaries$progress$search_state$all_generations <- list()
  removed_summaries$integrity <- optimizer_checkpoint_integrity(
    removed_summaries
  )
  saveRDS(removed_summaries, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(path, resume = TRUE),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )

  bad_winner <- checkpoint
  bad_winner$progress$search_state$best_record_key <- record_keys[[1L]]
  bad_winner$integrity <- optimizer_checkpoint_integrity(bad_winner)
  saveRDS(bad_winner, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(path, resume = TRUE),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )

  missing_field <- checkpoint
  missing_field$progress$search_state$best_record_key <- NULL
  missing_field$integrity <- optimizer_checkpoint_integrity(
    missing_field
  )
  saveRDS(missing_field, path, version = 3L)
  Sys.chmod(path, mode = "0600")
  expect_error(
    gepa_resume_test_compile(path, resume = TRUE),
    class = "dsprrr_optimizer_checkpoint_malformed"
  )
  expect_identical(c(mocks$eval_calls$n, mocks$proposal_calls$n), call_counts)
})

test_that("checkpointed GEPA refreshes partial summaries at record commits", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  program <- gepa_resume_test_program()
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )
  teleprompter <- GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 2L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "current_best",
    seed = 86L,
    verbose = FALSE,
    track_stats = TRUE
  )
  component_specs <- gepa_checkpoint_supported_program(program)
  interrupt <- new.env(parent = emptyenv())
  interrupt$path <- NULL
  interrupt$record_count <- NA_integer_
  interrupt$generation <- NA_integer_
  writer_observations <- new.env(parent = emptyenv())
  writer_observations$n <- 0L
  original_writer <- optimizer_checkpoint_write
  testthat::local_mocked_bindings(
    optimizer_checkpoint_write = function(
      context,
      phase,
      search_state,
      ...
    ) {
      result <- original_writer(context, phase, search_state, ...)
      checkpoint <- optimizer_checkpoint_read(context$path)
      gepa_checkpoint_state_validate(
        checkpoint$progress$search_state,
        program,
        component_specs,
        names(gepa_resume_test_metrics()),
        dataset,
        dataset,
        teleprompter,
        context$budget
      )
      writer_observations$n <- writer_observations$n + 1L
      if (
        identical(context$path, interrupt$path) &&
          identical(phase, "evaluating") &&
          identical(search_state$generation, interrupt$generation) &&
          identical(
            length(search_state$all_records),
            interrupt$record_count
          ) &&
          is.null(search_state$active_candidate)
      ) {
        interrupt$record_count <- NA_integer_
        stop("injected interruption after durable candidate commit")
      }
      result
    },
    .package = "dsprrr"
  )

  path <- withr::local_tempfile(fileext = ".rds")
  full_path <- withr::local_tempfile(fileext = ".rds")
  unlink(c(path, full_path))
  withr::local_seed(917L)
  caller_rng <- get(".Random.seed", envir = globalenv())

  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 5L),
    program = program,
    trainset = dataset,
    teleprompter = teleprompter
  )
  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(get(".Random.seed", envir = globalenv()), caller_rng)
  partial_state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_length(partial_state$all_generations[["1"]]$record_keys, 2L)
  expect_length(partial_state$all_generations[["2"]]$record_keys, 0L)
  generation_one_summary <- partial_state$all_generations[["1"]]

  interrupt$path <- path
  interrupt$record_count <- 3L
  interrupt$generation <- 2L
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      program = program,
      trainset = dataset,
      teleprompter = teleprompter,
      resume = TRUE
    ),
    "injected interruption after durable candidate commit"
  )
  expect_identical(get(".Random.seed", envir = globalenv()), caller_rng)
  first_commit <- optimizer_checkpoint_read(path)
  first_commit_state <- first_commit$progress$search_state
  expect_length(first_commit_state$all_records, 3L)
  expect_length(first_commit_state$all_generations[["2"]]$record_keys, 1L)
  expect_identical(
    first_commit_state$all_generations[["1"]],
    generation_one_summary
  )

  calls_before_same_limit <- c(mocks$eval_calls$n, mocks$proposal_calls$n)
  stopped <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 6L),
    program = program,
    trainset = dataset,
    teleprompter = teleprompter,
    resume = TRUE
  )
  expect_true(gepa_test_metadata(stopped)$partial)
  expect_identical(
    c(mocks$eval_calls$n, mocks$proposal_calls$n),
    calls_before_same_limit
  )
  second_partial_state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_length(second_partial_state$all_generations[["2"]]$record_keys, 1L)
  expect_identical(
    second_partial_state$all_generations[["1"]],
    generation_one_summary
  )

  interrupt$record_count <- 4L
  expect_error(
    gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 100L),
      program = program,
      trainset = dataset,
      teleprompter = teleprompter,
      resume = TRUE
    ),
    "injected interruption after durable candidate commit"
  )
  expect_identical(get(".Random.seed", envir = globalenv()), caller_rng)
  second_commit_state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_length(second_commit_state$all_records, 4L)
  expect_length(second_commit_state$all_generations[["2"]]$record_keys, 2L)
  expect_identical(
    second_commit_state$all_generations[["1"]],
    generation_one_summary
  )

  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    program = program,
    trainset = dataset,
    teleprompter = teleprompter,
    resume = TRUE
  )
  resumed_checkpoint <- optimizer_checkpoint_read(path)
  calls_after_completion <- c(mocks$eval_calls$n, mocks$proposal_calls$n)
  terminal <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    program = program,
    trainset = dataset,
    teleprompter = teleprompter,
    resume = TRUE
  )
  expect_identical(
    c(mocks$eval_calls$n, mocks$proposal_calls$n),
    calls_after_completion
  )
  expect_false(gepa_test_metadata(terminal)$partial)
  expect_identical(get(".Random.seed", envir = globalenv()), caller_rng)

  full_mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = full_mocks$eval_program,
    gepa_propose_component_instructions = full_mocks$propose,
    .package = "dsprrr"
  )
  full <- gepa_resume_test_compile(
    full_path,
    program = program,
    trainset = dataset,
    teleprompter = teleprompter
  )
  full_checkpoint <- optimizer_checkpoint_read(full_path)

  expect_gt(writer_observations$n, 0L)
  expect_identical(c(mocks$eval_calls$n, mocks$proposal_calls$n), c(8L, 3L))
  expect_identical(
    c(full_mocks$eval_calls$n, full_mocks$proposal_calls$n),
    c(8L, 3L)
  )
  expect_identical(
    resumed_checkpoint$progress$search_state$all_records,
    full_checkpoint$progress$search_state$all_records
  )
  expect_identical(
    resumed_checkpoint$progress$search_state$all_generations,
    full_checkpoint$progress$search_state$all_generations
  )
  expect_identical(resumed_checkpoint$rng, full_checkpoint$rng)
  expect_identical(
    gepa_test_metadata(resumed)$all_generations,
    gepa_test_metadata(full)$all_generations
  )
  expect_identical(
    gepa_test_metadata(resumed)$best_scores,
    gepa_test_metadata(full)$best_scores
  )
  expect_identical(
    resumed_checkpoint$budget[c(
      "attempts",
      "successes",
      "total_errors",
      "metric_calls",
      "provider_calls",
      "trials"
    )],
    full_checkpoint$budget[c(
      "attempts",
      "successes",
      "total_errors",
      "metric_calls",
      "provider_calls",
      "trials"
    )]
  )
})

test_that("checkpointed GEPA rejects empty validation data before work", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  write_calls <- new.env(parent = emptyenv())
  write_calls$n <- 0L
  original_writer <- optimizer_checkpoint_write
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    optimizer_checkpoint_write = function(
      context,
      phase,
      search_state,
      ...
    ) {
      write_calls$n <- write_calls$n + 1L
      original_writer(context, phase, search_state, ...)
    },
    .package = "dsprrr"
  )
  program <- gepa_resume_test_program()
  trainset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )
  empty_dataset <- data.frame(
    question = character(),
    answer = character()
  )
  teleprompter <- GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 1L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "current_best",
    seed = 21L,
    verbose = FALSE
  )
  empty_val_path <- withr::local_tempfile(fileext = ".rds")
  fallback_path <- withr::local_tempfile(fileext = ".rds")
  empty_train_path <- withr::local_tempfile(fileext = ".rds")
  unlink(c(empty_val_path, fallback_path, empty_train_path))

  expect_error(
    gepa_resume_test_compile(
      empty_val_path,
      program = program,
      trainset = trainset,
      valset = empty_dataset,
      teleprompter = teleprompter
    ),
    class = "dsprrr_gepa_config_error"
  )
  expect_identical(c(mocks$eval_calls$n, mocks$proposal_calls$n), c(0L, 0L))
  expect_identical(write_calls$n, 0L)
  expect_false(file.exists(empty_val_path))

  fallback <- gepa_resume_test_compile(
    fallback_path,
    program = program,
    trainset = trainset,
    valset = NULL,
    teleprompter = teleprompter
  )
  expect_false(gepa_test_metadata(fallback)$partial)
  expect_identical(mocks$eval_calls$n, 4L)
  expect_identical(mocks$proposal_calls$n, 1L)
  expect_true(file.exists(fallback_path))

  calls_before_empty_train <- c(mocks$eval_calls$n, mocks$proposal_calls$n)
  writes_before_empty_train <- write_calls$n
  expect_warning(
    empty_train <- gepa_resume_test_compile(
      empty_train_path,
      program = program,
      trainset = empty_dataset,
      valset = NULL,
      teleprompter = teleprompter
    ),
    "Empty trainset provided"
  )
  expect_identical(empty_train, program)
  expect_identical(
    c(mocks$eval_calls$n, mocks$proposal_calls$n),
    calls_before_empty_train
  )
  expect_identical(write_calls$n, writes_before_empty_train)
  expect_false(file.exists(empty_train_path))
})

test_that("checkpointed GEPA rejects infinite metric rows before persistence", {
  skip_on_cran()
  gepa_resume_test_disable_cache()
  mocks <- gepa_resume_test_mocks()
  write_calls <- new.env(parent = emptyenv())
  write_calls$n <- 0L
  task_requests <- new.env(parent = emptyenv())
  task_requests$n <- 0L
  original_writer <- optimizer_checkpoint_write
  testthat::local_mocked_bindings(
    gepa_propose_component_instructions = mocks$propose,
    optimizer_checkpoint_write = function(
      context,
      phase,
      search_state,
      ...
    ) {
      write_calls$n <- write_calls$n + 1L
      original_writer(context, phase, search_state, ...)
    },
    .package = "dsprrr"
  )
  httr2::local_mocked_responses(function(req) {
    task_requests$n <- task_requests$n + 1L
    gepa_resume_test_http_response(req)
  })
  program <- gepa_resume_test_program()
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )

  for (score in c(Inf, -Inf)) {
    metric <- local({
      invalid_score <- score
      function(prediction, expected) {
        if (identical(expected$question[[1L]], "q1")) {
          1
        } else {
          invalid_score
        }
      }
    })
    teleprompter <- GEPA(
      metric = metric,
      population_size = 2L,
      generations = 1L,
      mutation_rate = 1,
      crossover_rate = 0,
      selection = "current_best",
      seed = 21L,
      verbose = FALSE
    )
    path <- withr::local_tempfile(fileext = ".rds")
    unlink(path)
    partial <- gepa_resume_test_compile(
      path,
      control_args = list(max_metric_calls = 1L),
      program = program,
      trainset = dataset,
      teleprompter = teleprompter
    )
    expect_true(gepa_test_metadata(partial)$partial)
    checkpoint_before <- optimizer_checkpoint_read(path)
    state_before <- checkpoint_before$progress$search_state
    expect_length(state_before$active_evaluation$rows, 1L)
    expect_identical(state_before$active_evaluation$rows[[1L]]$row_index, 1L)
    second_row_unit <- paste0(
      state_before$active_evaluation$unit_id,
      ":row:2"
    )
    expect_false(second_row_unit %in% checkpoint_before$budget$completed_units)
    writes_before <- write_calls$n
    requests_before <- task_requests$n

    expect_error(
      gepa_resume_test_compile(
        path,
        control_args = list(max_metric_calls = 100L),
        program = program,
        trainset = dataset,
        teleprompter = teleprompter,
        resume = TRUE
      ),
      class = "dsprrr_optimizer_checkpoint_unsafe_value"
    )
    expect_identical(task_requests$n, requests_before + 1L)
    expect_identical(write_calls$n, writes_before)
    expect_identical(optimizer_checkpoint_read(path), checkpoint_before)

    expect_error(
      gepa_resume_test_compile(
        path,
        control_args = list(max_metric_calls = 100L),
        program = program,
        trainset = dataset,
        teleprompter = teleprompter,
        resume = TRUE
      ),
      class = "dsprrr_optimizer_checkpoint_unsafe_value"
    )
    expect_identical(task_requests$n, requests_before + 2L)
    expect_identical(write_calls$n, writes_before)
    expect_identical(optimizer_checkpoint_read(path), checkpoint_before)
  }
})
