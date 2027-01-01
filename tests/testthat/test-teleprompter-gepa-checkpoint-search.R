test_that("GEPA reports the same multi-metric search with and without a checkpoint", {
  skip_on_cran()
  gepa_resume_test_disable_cache()
  mocks <- gepa_resume_test_mocks()
  local_mocked_bindings(gepa_propose_component_instructions = mocks$propose)
  # Exercise real evaluation. A one-row EvalResult stub would undercount
  # the ordinary path, which can submit an entire batch at once.
  calls <- 0L
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1L
    gepa_resume_test_http_response(req)
  })
  tp <- GEPA(
    metrics = c(
      gepa_resume_test_metrics(),
      list(
        nonempty = function(prediction, expected) as.numeric(nzchar(prediction))
      )
    ),
    population_size = 2L,
    generations = 1L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "pareto",
    seed = 44L,
    verbose = FALSE
  )
  search <- function(path) {
    compiled <- gepa_resume_test_compile(
      path,
      teleprompter = tp,
      trainset = data.frame(question = c("t1", "t2"), answer = c("a1", "a2")),
      valset = data.frame(question = c("v1", "v2"), answer = c("a1", "a2"))
    )
    optimization_result(compiled)
  }
  plain <- search(NULL)
  expect_identical(calls, 8L)
  checkpointed <- search(withr::local_tempfile(fileext = ".rds"))
  expect_identical(calls, 16L)
  expect_identical(plain$trials, checkpointed$trials)
  expect_identical(plain$lineage, checkpointed$lineage)
  expect_identical(plain$best_trial, checkpointed$best_trial)
  expect_identical(plain$best_params, checkpointed$best_params)
  counts <- c("provider_calls", "metric_calls", "known_cost")
  expect_identical(plain$budget[counts], checkpointed$budget[counts])
  expect_identical(plain$budget$metric_calls, 12L)
})

test_that("checkpointed GEPA resumes a partial second metric", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  full_path <- withr::local_tempfile(fileext = ".rds")
  unlink(c(path, full_path))
  teleprompter <- GEPA(
    metrics = list(
      quality = function(prediction, expected) {
        as.numeric(identical(prediction, expected$answer))
      },
      safety = function(prediction, expected) {
        as.numeric(nzchar(prediction))
      }
    ),
    population_size = 2L,
    generations = 1L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "pareto",
    seed = 44L,
    verbose = FALSE
  )
  trainset <- data.frame(
    question = c("train1", "train2"),
    answer = c("a1", "a2")
  )
  valset <- data.frame(
    question = c("valid1", "valid2"),
    answer = c("a1", "a2")
  )

  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 3L),
    teleprompter = teleprompter,
    trainset = trainset,
    valset = valset
  )
  expect_true(gepa_test_metadata(partial)$partial)
  # Single-pass multi-metric scoring: metric 1 ran 2 LLM calls, metric 2 scored
  # row 1 over cached predictions (0 extra LLM calls) before hitting max_metric_calls = 3
  expect_identical(mocks$eval_calls$n, 2L)
  expect_identical(optimization_result(partial)$budget$metric_calls, 3L)
  checkpoint <- optimizer_checkpoint_read(path)
  state <- checkpoint$progress$search_state
  expect_identical(state$active_evaluation$role, "metric")
  expect_identical(state$active_evaluation$metric_index, 2L)
  expect_length(state$active_evaluation$rows, 1L)
  expect_identical(state$active_candidate$completed_metrics, 1L)
  expect_identical(
    lengths(state$active_candidate$metric_rows),
    c(2L, 0L)
  )

  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    teleprompter = teleprompter,
    trainset = trainset,
    valset = valset,
    resume = TRUE
  )
  # 2 candidates x (2 valset rows [metric 1 only] + 2 discovery rows) = 8 LLM calls;
  # secondary metric reused primary predictions with 0 extra LLM calls.
  expect_identical(mocks$eval_calls$n, 8L)
  expect_identical(optimization_result(resumed)$budget$metric_calls, 12L)
  expect_identical(mocks$proposal_calls$n, 1L)
  resumed_checkpoint <- optimizer_checkpoint_read(path)

  full <- gepa_resume_test_compile(
    full_path,
    teleprompter = teleprompter,
    trainset = trainset,
    valset = valset
  )
  full_checkpoint <- optimizer_checkpoint_read(full_path)
  expect_identical(
    names(resumed_checkpoint$progress$search_state$all_records),
    names(full_checkpoint$progress$search_state$all_records)
  )
  expect_identical(
    lapply(
      resumed_checkpoint$progress$search_state$all_records,
      function(record) {
        list(
          candidate_id = record$candidate_id,
          candidate = record$candidate,
          scores = record$scores,
          metric_rows = record$metric_rows,
          discovery_rows = record$discovery_rows
        )
      }
    ),
    lapply(
      full_checkpoint$progress$search_state$all_records,
      function(record) {
        list(
          candidate_id = record$candidate_id,
          candidate = record$candidate,
          scores = record$scores,
          metric_rows = record$metric_rows,
          discovery_rows = record$discovery_rows
        )
      }
    )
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

test_that("checkpointed GEPA resumes partial discovery rows", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  trainset <- data.frame(
    question = c("train1", "train2"),
    answer = c("a1", "a2")
  )
  valset <- data.frame(
    question = c("valid1", "valid2"),
    answer = c("a1", "a2")
  )

  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 3L),
    trainset = trainset,
    valset = valset
  )
  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(mocks$eval_calls$n, 3L)
  expect_identical(optimization_result(partial)$budget$metric_calls, 3L)
  state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(state$active_candidate$completed_metrics, 1L)
  expect_identical(state$active_evaluation$role, "discovery")
  expect_identical(state$active_evaluation$rows[[1L]]$row_index, 1L)

  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    trainset = trainset,
    valset = valset,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(mocks$eval_calls$n, 8L)
  expect_identical(mocks$proposal_calls$n, 1L)
  expect_identical(
    optimizer_checkpoint_read(path)$budget$metric_calls,
    8L
  )
})

test_that("checkpointed GEPA resumes minibatch discovery rows identically", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  path <- withr::local_tempfile(fileext = ".rds")
  full_path <- withr::local_tempfile(fileext = ".rds")
  unlink(c(path, full_path))

  trainset <- data.frame(
    question = paste0("train", 1:6),
    answer = paste0("a", 1:6)
  )
  valset <- data.frame(
    question = c("valid1", "valid2"),
    answer = c("a1", "a2")
  )
  teleprompter <- GEPA(
    metric = function(prediction, expected) {
      as.numeric(identical(prediction$answer, expected$answer[[1L]]))
    },
    population_size = 2L,
    generations = 1L,
    minibatch_size = 2L,
    seed = 51L,
    verbose = FALSE
  )

  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 3L),
    teleprompter = teleprompter,
    trainset = trainset,
    valset = valset
  )
  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(mocks$eval_calls$n, 3L)
  state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(state$active_evaluation$role, "discovery")
  expect_length(state$active_evaluation$rows, 1L)

  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    teleprompter = teleprompter,
    trainset = trainset,
    valset = valset,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  # 2 candidates x (2 valset + 2 discovery minibatch) = 8 calls (vs 16 full)
  expect_identical(mocks$eval_calls$n, 8L)
  expect_identical(
    optimization_result(resumed)$extensions$gepa$minibatch_size,
    2L
  )

  full <- gepa_resume_test_compile(
    full_path,
    teleprompter = teleprompter,
    trainset = trainset,
    valset = valset
  )
  expect_identical(
    optimizer_checkpoint_read(path)$progress$search_state$all_records,
    optimizer_checkpoint_read(full_path)$progress$search_state$all_records
  )
})

test_that("checkpointed GEPA screens children on validation minibatches and resumes mid-screen", {
  dir <- local_private_storage_dir()
  path <- file.path(dir, "gepa-val-screen.rds")
  full_path <- file.path(dir, "gepa-val-screen-full.rds")

  valset <- data.frame(
    question = paste0("q", seq_len(4L)),
    answer = paste0("v", seq_len(4L)),
    stringsAsFactors = FALSE
  )

  # Baseline scores 1 on v1..v2 (0 on v3..v4 -> full 0.5).
  # Mutated child ("Mutated") scores 0 on v1..v2 (1 on v3..v4 -> full 0.5 if not
  # screened, but minibatch on v1..v2 scores 0 < parent 1 so it MUST be screened out).
  eval_calls <- new.env(parent = emptyenv())
  eval_calls$n <- 0L
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      eval_calls$n <- eval_calls$n + 1L
      is_child <- grepl("Mutated", program$signature@instructions, fixed = TRUE)
      ans <- as.character(dataset$answer[[1L]])
      ok <- if (!is_child) {
        ans %in% c("v1", "v2")
      } else {
        ans %in% c("v3", "v4")
      }
      pred <- if (ok) ans else "wrong"
      score <- as.numeric(ok)
      EvalResult(
        examples = data.frame(
          score = score,
          error = NA_character_,
          predicted = pred,
          feedback = NA_character_
        ),
        mean_score = score,
        n_evaluated = 1L,
        n_errors = 0L,
        provider_calls = 0L,
        metric_calls = 1L,
        provider_usage_unknown = FALSE,
        token_usage_unknown = FALSE
      )
    },
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )

  teleprompter <- GEPA(
    metric = gepa_resume_test_metrics()[[1L]],
    population_size = 2L,
    generations = 1L,
    minibatch_size = 2L,
    seed = 99L,
    verbose = FALSE
  )

  # Uninterrupted checkpointed run: baseline runs 4 val rows, child runs ONLY
  # 2 minibatch rows and is screened out (6 total eval calls, NOT 8).
  eval_calls$n <- 0L
  res_full <- gepa_resume_test_compile(
    full_path,
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset
  )
  expect_identical(eval_calls$n, 6L)
  expect_identical(
    optimization_result(res_full)$extensions$gepa$minibatch_rejections,
    1L
  )

  # Interrupted mid-minibatch (5 metric calls = 4 baseline + 1 of 2 minibatch rows)
  eval_calls$n <- 0L
  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 5L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset
  )
  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(eval_calls$n, 5L)
  saved_state <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(saved_state$active_evaluation$role, "minibatch_screen")
  expect_length(saved_state$active_evaluation$rows, 1L)

  # Resume completes the 2nd minibatch row, rejects child, and matches full run
  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(eval_calls$n, 6L)
  expect_identical(
    optimization_result(resumed)$extensions$gepa$minibatch_rejections,
    1L
  )
  expect_identical(
    optimizer_checkpoint_read(path)$progress$search_state$all_records,
    optimizer_checkpoint_read(full_path)$progress$search_state$all_records
  )
})

test_that("checkpointed GEPA sorts rotated promoted minibatch rows before persisting", {
  dir <- local_private_storage_dir()
  path <- file.path(dir, "gepa-rotated-promote.rds")

  valset <- data.frame(
    question = paste0("q", seq_len(6L)),
    answer = paste0("v", seq_len(6L)),
    stringsAsFactors = FALSE
  )

  # Candidate 1 (baseline): scores 0.5 on rows 1..6.
  # Candidate 2 (first child): screened on rows 1..2 -> scores 0 (rejected).
  # Candidate 3 (second child): screened on rotated rows 3..4 -> scores 1 (promoted!).
  # Promotion runs remaining rows 1, 2, 5, 6; interrupting after row 1 gives
  # rows {3, 4, 1}, which must be persisted strictly sorted as {1, 3, 4} so
  # resume succeeds cleanly.
  eval_calls <- new.env(parent = emptyenv())
  eval_calls$n <- 0L
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      eval_calls$n <- eval_calls$n + 1L
      instr <- program$signature@instructions
      score <- if (grepl("Child2", instr, fixed = TRUE)) {
        1
      } else if (grepl("Child1", instr, fixed = TRUE)) {
        0
      } else {
        0.5
      }
      EvalResult(
        examples = data.frame(
          score = score,
          error = NA_character_,
          predicted = as.character(dataset$answer[[1L]]),
          feedback = NA_character_
        ),
        mean_score = score,
        n_evaluated = 1L,
        n_errors = 0L,
        provider_calls = 0L,
        metric_calls = 1L,
        provider_usage_unknown = FALSE,
        token_usage_unknown = FALSE
      )
    },
    gepa_propose_component_instructions = function(
      instruction,
      failed_examples,
      .llm,
      verbose,
      budget,
      unit_id
    ) {
      res <- mocks$propose(
        instruction,
        failed_examples,
        .llm,
        verbose,
        budget,
        unit_id
      )
      if (!is.null(res)) {
        paste0("Child", mocks$proposal_calls$n)
      } else {
        NULL
      }
    },
    .package = "dsprrr"
  )

  teleprompter <- GEPA(
    metric = gepa_resume_test_metrics()[[1L]],
    population_size = 3L,
    generations = 1L,
    minibatch_size = 2L,
    seed = 41L,
    verbose = FALSE
  )

  # 6 (baseline) + 2 (Child1 screen rejected) + 2 (Child2 rotated screen rows 3,4)
  # + 1 (promoted row 1) = 11 metric calls
  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 11L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset
  )
  expect_true(gepa_test_metadata(partial)$partial)
  saved_rows <- optimizer_checkpoint_read(
    path
  )$progress$search_state$active_evaluation$rows
  row_indices <- vapply(
    saved_rows,
    function(r) as.integer(r$row_index),
    integer(1)
  )
  expect_identical(row_indices, c(1L, 3L, 4L))

  # Resume must validate rows cleanly and finish remaining rows 2, 5, 6
  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(resumed$signature@instructions, "Child2")
  expect_identical(eval_calls$n, 14L)
})

test_that("checkpointed GEPA continues searching when every child in a generation fails screening", {
  dir <- local_private_storage_dir()
  path <- file.path(dir, "gepa-all-screened-gen.rds")

  valset <- data.frame(
    question = paste0("q", 1:4),
    answer = rep("good", 4),
    stringsAsFactors = FALSE
  )

  mocks <- gepa_resume_test_mocks()
  proposals <- c(
    "InitChild",
    "BadChild1",
    "BadChild2",
    "GoodChild",
    "GoodChild"
  )
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      instr <- program$signature@instructions
      q <- as.character(dataset$question[[1L]])
      score <- if (identical(instr, "GoodChild")) {
        1
      } else if (grepl("^BadChild", instr)) {
        0
      } else if (q %in% c("q1", "q3")) {
        1
      } else {
        0
      }
      EvalResult(
        examples = data.frame(
          score = score,
          error = NA_character_,
          predicted = if (score == 1) "good" else "bad",
          feedback = NA_character_
        ),
        mean_score = score,
        n_evaluated = 1L,
        n_errors = 0L,
        provider_calls = 0L,
        metric_calls = 1L,
        provider_usage_unknown = FALSE,
        token_usage_unknown = FALSE
      )
    },
    gepa_propose_component_instructions = function(
      instruction,
      failed_examples,
      .llm,
      verbose,
      budget,
      unit_id
    ) {
      res <- mocks$propose(
        instruction,
        failed_examples,
        .llm,
        verbose,
        budget,
        unit_id
      )
      if (!is.null(res)) {
        proposals[[min(mocks$proposal_calls$n, length(proposals))]]
      } else {
        NULL
      }
    },
    .package = "dsprrr"
  )

  teleprompter <- GEPA(
    metric = gepa_resume_test_metrics()[[1L]],
    population_size = 2L,
    generations = 3L,
    mutation_rate = 1,
    crossover_rate = 0,
    minibatch_size = 2L,
    seed = 13L,
    verbose = FALSE
  )

  # Interrupt right after gen 2 fails screening (4 Base + 4 InitChild + 2 + 2 = 12)
  partial <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 12L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset
  )
  expect_true(gepa_test_metadata(partial)$partial)

  # Interrupt again mid-evaluation of gen 3 to confirm generation_screened_out
  # was reset on the proposal-completion transition and checkpoint resumes cleanly.
  partial_gen3 <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 13L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset,
    resume = TRUE
  )
  expect_true(gepa_test_metadata(partial_gen3)$partial)
  saved_gen3 <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(saved_gen3$generation, 3L)
  expect_identical(saved_gen3$phase, "evaluating")
  expect_identical(saved_gen3$generation_screened_out, 0L)

  # Resume must continue to finish gen 3 from retained gen-1 parents and find GoodChild
  resumed <- gepa_resume_test_compile(
    path,
    control_args = list(max_metric_calls = 100L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(resumed$signature@instructions, "GoodChild")
  ext <- optimization_result(resumed)$extensions$gepa
  expect_identical(ext$minibatch_rejections, 2L)
  expect_identical(ext$search_state$generations_run, 3L)
  expect_identical(
    optimizer_checkpoint_read(path)$progress$search_state$termination,
    "generation_limit"
  )
})

test_that("checkpointed GEPA defers max_trials exhaustion until minibatch promotion finishes", {
  dir <- local_private_storage_dir()
  path <- file.path(dir, "gepa-val-promote-max-trials.rds")

  valset <- data.frame(
    question = paste0("q", seq_len(4L)),
    answer = paste0("v", seq_len(4L)),
    stringsAsFactors = FALSE
  )

  eval_calls <- new.env(parent = emptyenv())
  eval_calls$n <- 0L
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      eval_calls$n <- eval_calls$n + 1L
      is_child <- grepl("Mutated", program$signature@instructions, fixed = TRUE)
      score <- if (is_child) 1 else 0
      EvalResult(
        examples = data.frame(
          score = score,
          error = NA_character_,
          predicted = if (is_child) {
            as.character(dataset$answer[[1L]])
          } else {
            "wrong"
          },
          feedback = NA_character_
        ),
        mean_score = score,
        n_evaluated = 1L,
        n_errors = 0L,
        provider_calls = 0L,
        metric_calls = 1L,
        provider_usage_unknown = FALSE,
        token_usage_unknown = FALSE
      )
    },
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )

  teleprompter <- GEPA(
    metric = gepa_resume_test_metrics()[[1L]],
    population_size = 3L,
    generations = 1L,
    minibatch_size = 2L,
    seed = 99L,
    verbose = FALSE
  )

  compiled <- gepa_resume_test_compile(
    path,
    control_args = list(max_trials = 2L),
    teleprompter = teleprompter,
    trainset = valset,
    valset = valset
  )
  # 4 baseline rows + 2 screening rows + 2 remaining promoted rows = 8 calls
  expect_identical(eval_calls$n, 8L)
  expect_match(compiled$signature@instructions, "Mutated", fixed = TRUE)
  expect_identical(optimization_result(compiled)$budget$trials, 2L)
})
