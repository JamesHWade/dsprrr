test_that("checkpointed GEPA isolates a configured default Chat during real eval", {
  skip_on_cran()
  gepa_resume_test_disable_cache()
  proposal_calls <- new.env(parent = emptyenv())
  proposal_calls$n <- 0L
  task_requests <- new.env(parent = emptyenv())
  task_requests$n <- 0L
  task_requests$input_lengths <- integer()
  task_requests$models <- character()
  testthat::local_mocked_bindings(
    gepa_propose_component_instructions = function(
      instruction,
      failed_examples,
      .llm,
      verbose,
      budget,
      unit_id
    ) {
      proposal_chat <- gepa_clone_reflection_chat(.llm)
      request <- optimizer_budgeted_provider_call(
        budget = budget,
        model = proposal_chat,
        stage = "gepa_reflection",
        unit_id = unit_id,
        call = function() {
          proposal_calls$n <- proposal_calls$n + 1L
          "Mutated instructions"
        },
        success = function(value, condition) {
          is.null(condition) && is.character(value)
        }
      )
      if (isTRUE(request$started)) request$value else instruction
    },
    .package = "dsprrr"
  )
  httr2::local_mocked_responses(function(req) {
    task_requests$n <- task_requests$n + 1L
    task_requests$input_lengths <- c(
      task_requests$input_lengths,
      length(req$body$data$input)
    )
    task_requests$models <- c(task_requests$models, req$body$data$model)
    gepa_resume_test_http_response(req)
  })
  default_chat <- gepa_resume_test_chat("gepa-default-task")
  withr::local_options(dsprrr.default_chat = default_chat)
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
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
  run_checkpoint <- function(resume, max_metric_calls) {
    compile(
      gepa_resume_test_program(),
      teleprompter,
      data.frame(
        question = c("q1", "q2", "q3"),
        answer = c("a1", "a2", "a3")
      ),
      .llm = NULL,
      .reflection_llm = gepa_resume_test_chat("gepa-reflection-resume"),
      control = optimizer_control(
        checkpoint_path = path,
        resume = resume,
        max_metric_calls = max_metric_calls,
        progress = FALSE
      )
    )
  }

  partial <- run_checkpoint(resume = FALSE, max_metric_calls = 1L)

  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(task_requests$n, 1L)
  expect_length(default_chat$get_turns(), 0L)

  resumed <- run_checkpoint(resume = TRUE, max_metric_calls = 3L)

  # Rows two and three each start from a clean Chat in the resumed run. The
  # mixed pipeline test below follows the same isolation to completion.
  expect_identical(optimization_result(resumed)$budget$metric_calls, 3L)
  expect_identical(task_requests$n, 3L)
  expect_identical(task_requests$input_lengths, rep(1L, 3L))
  expect_identical(task_requests$models, rep("gepa-default-task", 3L))
  expect_length(default_chat$get_turns(), 0L)
})

test_that("checkpointed GEPA isolates attached Chats for every evaluation row", {
  skip_on_cran()
  gepa_resume_test_disable_cache()
  mocks <- gepa_resume_test_mocks()
  task_requests <- new.env(parent = emptyenv())
  task_requests$n <- 0L
  task_requests$input_lengths <- integer()
  task_requests$models <- character()
  testthat::local_mocked_bindings(
    get_default_chat = function(create = TRUE) NULL,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  httr2::local_mocked_responses(function(req) {
    task_requests$n <- task_requests$n + 1L
    task_requests$input_lengths <- c(
      task_requests$input_lengths,
      length(req$body$data$input)
    )
    task_requests$models <- c(task_requests$models, req$body$data$model)
    gepa_resume_test_http_response(req)
  })
  attached_chat <- gepa_resume_test_chat("attached-task-chat")
  program <- gepa_resume_test_program()
  program$chat <- attached_chat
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
  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  dataset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("a1", "a2", "a3")
  )
  run_checkpoint <- function(resume, max_metric_calls) {
    compile(
      program,
      teleprompter,
      dataset,
      .llm = NULL,
      .reflection_llm = gepa_resume_test_chat("gepa-reflection-attached"),
      control = optimizer_control(
        checkpoint_path = path,
        resume = resume,
        max_metric_calls = max_metric_calls,
        progress = FALSE
      )
    )
  }

  partial <- run_checkpoint(resume = FALSE, max_metric_calls = 1L)

  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(task_requests$n, 1L)
  expect_length(attached_chat$get_turns(), 0L)

  resumed <- run_checkpoint(resume = TRUE, max_metric_calls = 3L)

  # Rows two and three each start from a clean Chat in the resumed run. The
  # mixed pipeline test below follows the same isolation to completion.
  expect_identical(optimization_result(resumed)$budget$metric_calls, 3L)
  expect_identical(task_requests$n, 3L)
  expect_identical(task_requests$input_lengths, rep(1L, 3L))
  expect_identical(task_requests$models, rep("attached-task-chat", 3L))
  expect_length(attached_chat$get_turns(), 0L)
})

test_that("checkpointed GEPA isolates mixed pipeline Chats per row", {
  skip_on_cran()
  gepa_resume_test_disable_cache()
  mocks <- gepa_resume_test_mocks()
  task_requests <- new.env(parent = emptyenv())
  task_requests$n <- 0L
  task_requests$input_lengths <- integer()
  task_requests$models <- character()
  testthat::local_mocked_bindings(
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  httr2::local_mocked_responses(function(req) {
    task_requests$n <- task_requests$n + 1L
    task_requests$input_lengths <- c(
      task_requests$input_lengths,
      length(req$body$data$input)
    )
    task_requests$models <- c(task_requests$models, req$body$data$model)
    output_field <- if (task_requests$n %% 2L == 1L) "middle" else "answer"
    gepa_resume_test_http_response(req, output_field = output_field)
  })
  attached_chat <- gepa_resume_test_chat("attached-pipeline-task")
  default_chat <- gepa_resume_test_chat("default-pipeline-task")
  withr::local_options(dsprrr.default_chat = default_chat)
  first <- module(signature("question -> middle"))
  first$chat <- attached_chat
  second <- module(signature("middle -> answer"))
  program <- pipeline(first, second)
  teleprompter <- GEPA(
    metric = function(prediction, expected) 1,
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
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )
  run_checkpoint <- function(resume, max_metric_calls) {
    compile(
      program,
      teleprompter,
      dataset,
      .llm = NULL,
      .reflection_llm = gepa_resume_test_chat("gepa-reflection-mixed"),
      control = optimizer_control(
        checkpoint_path = path,
        resume = resume,
        max_metric_calls = max_metric_calls,
        progress = FALSE
      )
    )
  }

  partial <- run_checkpoint(resume = FALSE, max_metric_calls = 1L)

  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(task_requests$n, 2L)
  expect_length(attached_chat$get_turns(), 0L)
  expect_length(default_chat$get_turns(), 0L)

  resumed <- run_checkpoint(resume = TRUE, max_metric_calls = 100L)

  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(task_requests$n, 8L)
  expect_identical(task_requests$input_lengths, rep(1L, 8L))
  expect_identical(
    task_requests$models,
    rep(c("attached-pipeline-task", "default-pipeline-task"), 4L)
  )
  expect_length(attached_chat$get_turns(), 0L)
  expect_length(default_chat$get_turns(), 0L)
})

test_that("GEPA fingerprints the effective Chat of a function module", {
  withr::local_options(dsprrr.default_chat = NULL)
  rlang::local_bindings(default_chat = NULL, .env = .dsprrr_env)
  step <- module_fn("question -> middle", function(question, .llm) {
    list(middle = .llm$chat(question))
  })
  predictor <- module(signature("middle -> answer"))
  predictor$chat <- gepa_resume_test_chat("predictor")
  program <- pipeline(step, predictor)
  step_identity <- function() {
    gepa_checkpoint_task_runtime_identity(program, .llm = NULL)$nodes[[1L]]
  }

  expect_identical(step_identity(), list(kind = "deterministic_fn"))
  step$chat <- gepa_resume_test_chat("task", system_prompt = "Original")
  original <- step_identity()
  expect_identical(original$kind, "ellmer_chat_v1")
  step$chat <- gepa_resume_test_chat("task", system_prompt = "Changed")
  expect_false(identical(step_identity(), original))

  withr::local_options(dsprrr.default_chat = step$chat)
  changed <- step_identity()
  step$chat <- NULL
  expect_identical(step_identity(), changed)
})

test_that("GEPA fingerprints a separate recursive Chat even with a task override", {
  task <- gepa_resume_test_chat("outer")
  inner <- rlm_module(
    "question -> draft",
    interpreter_factory = function() stop("not used"),
    chat = task,
    sub_lm = gepa_resume_test_chat("recursive", system_prompt = "Original")
  )
  predictor <- module(signature("draft -> answer"), chat = task)
  program <- pipeline(inner, predictor)
  fingerprint <- function(override) {
    gepa_checkpoint_task_runtime_identity(program, override)
  }
  attached <- fingerprint(NULL)
  overridden <- fingerprint(task)
  inner$sub_lm <- gepa_resume_test_chat("recursive", system_prompt = "Changed")
  expect_false(identical(fingerprint(NULL), attached))
  expect_false(identical(fingerprint(task), overridden))
  inner$max_llm_calls <- 0L
  disabled <- fingerprint(task)
  inner$sub_lm <- NULL
  expect_identical(fingerprint(task), disabled)
})

test_that("checkpointed GEPA uses a parallel parent's Chat for unbound branches", {
  skip_on_cran()
  gepa_resume_test_disable_cache()
  withr::local_options(dsprrr.default_chat = NULL)
  rlang::local_bindings(default_chat = NULL, .env = .dsprrr_env)
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  requests <- new.env(parent = emptyenv())
  requests$models <- character()
  httr2::local_mocked_responses(function(req) {
    requests$models <- c(requests$models, req$body$data$model)
    gepa_resume_test_http_response(req)
  })
  parent <- gepa_resume_test_chat("parent")
  second <- gepa_resume_test_program()
  second$chat <- gepa_resume_test_chat("attached")
  program <- parallel(
    first = gepa_resume_test_program(),
    second = second,
    .chat = parent
  )
  result <- compile(
    program,
    GEPA(
      metric = function(prediction, expected) 1,
      population_size = 2L,
      generations = 1L,
      seed = 21L,
      verbose = FALSE
    ),
    data.frame(question = c("q1", "q2"), answer = c("a1", "a2")),
    .llm = NULL,
    .reflection_llm = gepa_resume_test_chat("reflection"),
    control = optimizer_control(
      checkpoint_path = withr::local_tempfile(fileext = ".rds"),
      max_metric_calls = 1L,
      progress = FALSE
    )
  )

  expect_true(gepa_test_metadata(result)$partial)
  expect_identical(requests$models, c("parent", "attached"))
  expect_identical(
    unname(gepa_effective_task_models(program, NULL)),
    requests$models
  )
  expect_length(parent$get_turns(), 0L)
  expect_length(second$chat$get_turns(), 0L)

  withr::local_options(dsprrr.default_chat = gepa_resume_test_chat("default"))
  nested <- parallel(
    inner = program,
    other = gepa_resume_test_program(),
    .chat = gepa_resume_test_chat("outer")
  )
  expect_identical(
    unname(gepa_effective_task_models(
      gepa_checkpoint_attach_default_chats(nested),
      NULL
    )),
    c("parent", "attached", "outer")
  )
})

test_that("checkpointed GEPA preserves attached Chat precedence", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  defaults <- new.env(parent = emptyenv())
  defaults$chat <- NULL
  observed_models <- new.env(parent = emptyenv())
  observed_models$by_eval <- list()
  testthat::local_mocked_bindings(
    get_default_chat = function(create = TRUE) defaults$chat,
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      graph <- gepa_checkpoint_leaf_modules(program)
      observed_models$by_eval[[length(observed_models$by_eval) + 1L]] <-
        vapply(
          graph$module,
          function(module) gepa_chat_model_name(module$chat),
          character(1)
        )
      n <- nrow(dataset)
      EvalResult(
        examples = data.frame(
          score = rep(1, n),
          error = rep(NA_character_, n),
          predicted = rep("output", n),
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
  attached_chat <- gepa_resume_test_chat("attached-task-chat")
  configured_default <- gepa_resume_test_chat("configured-default-chat")
  program <- gepa_resume_test_program()
  program$chat <- attached_chat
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
  run_checkpoint <- function(path, max_metric_calls = NULL) {
    compile(
      program,
      teleprompter,
      data.frame(question = "q1", answer = "a1"),
      .llm = NULL,
      .reflection_llm = gepa_resume_test_chat("gepa-reflection-attached"),
      control = optimizer_control(
        checkpoint_path = path,
        max_metric_calls = max_metric_calls,
        progress = FALSE
      )
    )
  }

  absent_default_path <- withr::local_tempfile(fileext = ".rds")
  unlink(absent_default_path)
  run_checkpoint(absent_default_path, max_metric_calls = 1L)
  expect_length(observed_models$by_eval, 1L)
  expect_true(all(vapply(
    observed_models$by_eval,
    function(models) all(models == "attached-task-chat"),
    logical(1)
  )))

  defaults$chat <- configured_default
  precedence_path <- withr::local_tempfile(fileext = ".rds")
  unlink(precedence_path)
  precedence_result <- run_checkpoint(precedence_path)
  expect_false(gepa_test_metadata(precedence_result)$partial)
  expect_length(observed_models$by_eval, 3L)
  expect_true(all(vapply(
    observed_models$by_eval,
    function(models) all(models == "attached-task-chat"),
    logical(1)
  )))

  first <- gepa_resume_test_program("First")
  second <- module(signature("question -> answer", instructions = "Second"))
  first$chat <- attached_chat
  mixed <- pipeline(first, second)
  mixed_with_default <- gepa_checkpoint_attach_default_chats(mixed)
  mixed_leaves <- gepa_checkpoint_leaf_modules(mixed_with_default)
  mixed_models <- vapply(
    mixed_leaves$module,
    function(module) gepa_chat_model_name(module$chat),
    character(1)
  )
  expect_identical(
    mixed_models,
    c("attached-task-chat", "configured-default-chat")
  )
  expect_true(identical(mixed_leaves$module[[1L]]$chat, attached_chat))
  expect_length(attached_chat$get_turns(), 0L)
})

test_that("checkpointed reflection evidence respects metric_threshold", {
  skip_on_cran()
  capture <- new.env(parent = emptyenv())
  capture$examples <- list()
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      n <- nrow(dataset)
      EvalResult(
        examples = data.frame(
          score = rep(0.75, n),
          error = rep(NA_character_, n),
          predicted = rep("prediction", n),
          feedback = rep(NA_character_, n)
        ),
        mean_score = 0.75,
        n_evaluated = as.integer(n),
        n_errors = 0L,
        provider_calls = 0L,
        metric_calls = as.integer(n),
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
      capture$examples[[length(capture$examples) + 1L]] <- failed_examples
      proposal_chat <- gepa_clone_reflection_chat(.llm)
      request <- optimizer_budgeted_provider_call(
        budget = budget,
        model = proposal_chat,
        stage = "gepa_reflection",
        unit_id = unit_id,
        call = function() "Mutated instructions",
        success = function(value, condition) {
          is.null(condition) && is.character(value)
        }
      )
      if (isTRUE(request$started)) request$value else instruction
    },
    .package = "dsprrr"
  )
  teleprompter <- GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 2L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "current_best",
    metric_threshold = 0.5,
    seed = 21L,
    verbose = FALSE
  )
  run_compile <- function(control) {
    compile(
      gepa_resume_test_program(),
      teleprompter,
      data.frame(question = "q1", answer = "a1"),
      .llm = gepa_resume_test_chat("gepa-task-threshold"),
      .reflection_llm = gepa_resume_test_chat("gepa-reflection-threshold"),
      control = control
    )
  }

  checkpoint_path <- withr::local_tempfile(fileext = ".rds")
  unlink(checkpoint_path)
  run_compile(optimizer_control(
    checkpoint_path = checkpoint_path,
    progress = FALSE
  ))
  checkpoint_examples <- capture$examples
  capture$examples <- list()

  run_compile(optimizer_control(progress = FALSE))
  ordinary_examples <- capture$examples

  expect_length(checkpoint_examples, 3L)
  expect_identical(checkpoint_examples, ordinary_examples)
  expect_true(all(
    lengths(checkpoint_examples) == 0L
  ))
})

test_that("checkpointed GEPA supports component_selector = 'all' and custom selectors with resume", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  step1 <- module(signature("question -> draft", instructions = "Step 1 base"))
  step2 <- module(signature("draft -> answer", instructions = "Step 2 base"))
  program <- pipeline(step1, step2)
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  )

  # 1. component_selector = "all"
  path_all <- withr::local_tempfile(fileext = ".rds")
  full_all <- withr::local_tempfile(fileext = ".rds")
  unlink(c(path_all, full_all))
  tp_all <- GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 1L,
    component_selector = "all",
    seed = 61L,
    verbose = FALSE
  )
  partial_all <- gepa_resume_test_compile(
    path_all,
    control_args = list(max_metric_calls = 1L),
    program = program,
    trainset = dataset,
    teleprompter = tp_all
  )
  expect_true(gepa_test_metadata(partial_all)$partial)
  resumed_all <- gepa_resume_test_compile(
    path_all,
    control_args = list(max_metric_calls = 100L),
    program = program,
    trainset = dataset,
    teleprompter = tp_all,
    resume = TRUE
  )
  expect_false(gepa_test_metadata(resumed_all)$partial)
  # Both pipeline steps were mutated atomically
  expect_identical(mocks$proposal_calls$n, 2L)
  expect_identical(
    gepa_test_metadata(resumed_all)$component_selector,
    "all"
  )
  full_run <- gepa_resume_test_compile(
    full_all,
    program = program,
    trainset = dataset,
    teleprompter = tp_all
  )
  expect_identical(
    optimizer_checkpoint_read(path_all)$progress$search_state$all_records,
    optimizer_checkpoint_read(full_all)$progress$search_state$all_records
  )

  # 2. Custom selector function + fingerprint mismatch check
  path_custom <- withr::local_tempfile(fileext = ".rds")
  unlink(path_custom)
  sel_last <- function(component_ids, candidate, failed_examples, context) {
    component_ids[[length(component_ids)]]
  }
  sel_first <- function(component_ids, candidate, failed_examples, context) {
    component_ids[[1L]]
  }
  tp_custom <- GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 1L,
    component_selector = sel_last,
    seed = 62L,
    verbose = FALSE
  )
  partial_custom <- gepa_resume_test_compile(
    path_custom,
    control_args = list(max_metric_calls = 1L),
    program = program,
    trainset = dataset,
    teleprompter = tp_custom
  )
  expect_true(gepa_test_metadata(partial_custom)$partial)
  components <- optimizer_checkpoint_read(
    path_custom
  )$progress$search_state$population[[2L]]$components
  expect_identical(
    unname(vapply(components, `[[`, character(1), "value")),
    c("Step 1 base", "Mutated instructions")
  )
  # Different selector function must fail compatibility check on resume
  tp_other <- GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 1L,
    component_selector = sel_first,
    seed = 62L,
    verbose = FALSE
  )
  expect_error(
    gepa_resume_test_compile(
      path_custom,
      control_args = list(max_metric_calls = 100L),
      program = program,
      trainset = dataset,
      teleprompter = tp_other,
      resume = TRUE
    ),
    class = "dsprrr_optimizer_checkpoint_incompatible"
  )
  # Matching selector function resumes the same search
  evals_before <- mocks$eval_calls$n
  resumed_custom <- gepa_resume_test_compile(
    path_custom,
    control_args = list(max_metric_calls = 2L),
    program = program,
    trainset = dataset,
    teleprompter = tp_custom,
    resume = TRUE
  )
  expect_identical(mocks$eval_calls$n, evals_before + 1L)
  expect_identical(
    optimization_result(resumed_custom)$budget$metric_calls,
    2L
  )
})

test_that("checkpointed GEPA rejects opaque and stateful Chats before work", {
  skip_on_cran()
  mocks <- gepa_resume_test_mocks()
  testthat::local_mocked_bindings(
    eval_program = mocks$eval_program,
    gepa_propose_component_instructions = mocks$propose,
    .package = "dsprrr"
  )
  custom_path <- withr::local_tempfile(fileext = ".rds")
  turns_path <- withr::local_tempfile(fileext = ".rds")
  unlink(c(custom_path, turns_path))

  expect_error(
    gepa_resume_test_compile(
      custom_path,
      task_chat = new_test_chat()
    ),
    class = "dsprrr_optimizer_checkpoint_unsupported_optimizer"
  )
  reflection_chat <- gepa_resume_test_chat("stateful-reflection-chat")
  reflection_chat$set_turns(list(ellmer::UserTurn("prior session")))
  expect_error(
    gepa_resume_test_compile(
      turns_path,
      reflection_chat = reflection_chat
    ),
    class = "dsprrr_optimizer_checkpoint_unsupported_optimizer"
  )
  expect_identical(mocks$eval_calls$n, 0L)
  expect_identical(mocks$proposal_calls$n, 0L)
  expect_false(file.exists(custom_path))
  expect_false(file.exists(turns_path))
})

test_that("checkpointed GEPA resumes FlexModule searches cleanly", {
  skip_on_cran()
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  program <- suppressWarnings(flex("question -> answer"))
  improved_src <- jsonlite::toJSON(
    list(
      schema_version = 1L,
      steps = list(list(
        name = "solve",
        primitive = "predict",
        signature = "$outer",
        instructions = "Answer directly and accurately.",
        inputs = list(question = "$input.question")
      )),
      outputs = list(answer = "$step.solve.answer")
    ),
    auto_unbox = TRUE
  )

  task_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      if (grepl("Answer directly", prompt, fixed = TRUE)) {
        list(answer = "a1")
      } else {
        list(answer = "wrong")
      }
    }
  )
  reflection_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      list(module_src = as.character(improved_src))
    }
  )
  registry <- list(task_chat = task_chat, reflection_chat = reflection_chat)

  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)
  dataset <- data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a1")
  )
  tp <- GEPA(
    metric = metric_exact_match(field = "answer"),
    population_size = 2L,
    generations = 1L,
    seed = 73L,
    verbose = FALSE
  )

  partial <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = reflection_chat,
    control = optimizer_control(
      checkpoint_path = path,
      checkpoint_registry = registry,
      max_metric_calls = 1L
    )
  )
  expect_true(gepa_test_metadata(partial)$partial)

  resumed <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = reflection_chat,
    control = optimizer_control(
      checkpoint_path = path,
      checkpoint_registry = registry,
      resume = TRUE,
      max_metric_calls = 100L
    )
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(gepa_test_metadata(resumed)$mutable_flex_paths, "$")
  expect_true(grepl("Answer directly", resumed$module_src, fixed = TRUE))
})

test_that("checkpointed GEPA supports num_threads > 1 and deterministic resume", {
  skip_on_cran()
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  task_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      if (grepl("Improved", prompt, fixed = TRUE)) {
        list(answer = "yes")
      } else {
        list(answer = "no")
      }
    }
  )
  reflection_chat <- gepa_test_reflection_chat("Improved")
  registry <- list(task_chat = task_chat, reflection_chat = reflection_chat)

  path <- withr::local_tempfile(fileext = ".rds")
  unlink(path)

  dataset <- data.frame(
    question = paste0("q", 1:4),
    answer = rep("yes", 4)
  )
  program <- module(signature("question -> answer", instructions = "Base"))
  tp <- GEPA(
    metric = metric_exact_match(field = "answer"),
    population_size = 2L,
    generations = 1L,
    seed = 81L,
    verbose = FALSE
  )

  partial <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = reflection_chat,
    control = optimizer_control(
      checkpoint_path = path,
      checkpoint_registry = registry,
      num_threads = 2L,
      max_metric_calls = 2L
    )
  )
  expect_true(gepa_test_metadata(partial)$partial)
  expect_identical(optimization_result(partial)$budget$metric_calls, 2L)

  resumed <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = reflection_chat,
    control = optimizer_control(
      checkpoint_path = path,
      checkpoint_registry = registry,
      num_threads = 2L,
      resume = TRUE,
      max_metric_calls = 100L
    )
  )
  expect_false(gepa_test_metadata(resumed)$partial)
  expect_identical(resumed$signature@instructions, "Improved")

  seq_full <- compile(
    program,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = reflection_chat,
    control = optimizer_control(
      num_threads = 1L,
      max_metric_calls = 100L
    )
  )
  expect_identical(
    gepa_test_metadata(resumed)$best_scores,
    gepa_test_metadata(seq_full)$best_scores
  )
  expect_identical(
    resumed$signature@instructions,
    seq_full$signature@instructions
  )
  # Resuming must not score the two saved rows again.
  expect_identical(optimization_result(resumed)$budget$metric_calls, 8L)
  expect_identical(optimization_result(seq_full)$budget$metric_calls, 8L)
})

test_that("checkpointed GEPA stages multi-component mutations across provider budget stops", {
  skip_on_cran()
  dir <- local_private_storage_dir()
  path <- file.path(dir, "gepa-multi-comp-stage.rds")

  s1 <- module(signature("x -> mid", instructions = "Step 1 baseline"))
  s2 <- module(signature("mid -> y", instructions = "Step 2 baseline"))
  pipe <- pipeline(s1, s2)
  dataset <- data.frame(x = "a", y = "a", stringsAsFactors = FALSE)

  proposal_log <- character()
  testthat::local_mocked_bindings(
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      EvalResult(
        examples = data.frame(
          score = 1,
          error = NA_character_,
          predicted = "a",
          feedback = NA_character_
        ),
        mean_score = 1,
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
      proposal_chat <- gepa_clone_reflection_chat(.llm)
      req <- optimizer_budgeted_provider_call(
        budget = budget,
        model = proposal_chat,
        stage = "gepa_reflection",
        unit_id = unit_id,
        call = function() {
          proposal_log <<- c(proposal_log, paste0(unit_id, "::", instruction))
          paste0("MUTATED(", instruction, ")")
        },
        success = function(value, condition) {
          is.null(condition) && is.character(value)
        }
      )
      if (isTRUE(req$started)) req$value else instruction
    },
    .package = "dsprrr"
  )

  task_chat <- gepa_resume_test_chat("task-model")
  refl_chat <- gepa_resume_test_chat("refl-model")
  metric <- function(pred, expected) 1
  registry <- list(task = task_chat, refl = refl_chat, metric = metric)

  tp <- GEPA(
    metric = metric,
    population_size = 2L,
    generations = 1L,
    component_selector = "all",
    seed = 11L,
    verbose = FALSE
  )

  # First run: cap at 1 provider call -> finishes component 1, stops before component 2
  partial1 <- compile(
    pipe,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = refl_chat,
    control = optimizer_control(
      max_provider_calls = 1L,
      checkpoint_path = path,
      checkpoint_registry = registry
    )
  )
  expect_true(gepa_test_metadata(partial1)$partial)
  expect_length(proposal_log, 1L)
  st1 <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(st1$active_proposal$next_component_index, 2L)
  expect_false(is.null(st1$active_proposal$staged_candidate))

  # Resume with +1 provider call (total 2): must ONLY run component 2, never repeat component 1!
  resumed2 <- compile(
    pipe,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = refl_chat,
    control = optimizer_control(
      max_provider_calls = 2L,
      checkpoint_path = path,
      checkpoint_registry = registry,
      resume = TRUE
    )
  )
  expect_length(proposal_log, 2L)
  expect_match(proposal_log[[1L]], ":component:1::Step 1 baseline")
  expect_match(proposal_log[[2L]], ":component:2::Step 2 baseline")

  # Both mutated components were preserved in population[[2]] and phase advanced to evaluating
  st_mid <- optimizer_checkpoint_read(path)$progress$search_state
  expect_identical(st_mid$phase, "evaluating")
  expect_null(st_mid$active_proposal)
  child_comps <- st_mid$population[[2L]]$components
  expect_identical(child_comps[[1L]]$value, "MUTATED(Step 1 baseline)")
  expect_identical(child_comps[[2L]]$value, "MUTATED(Step 2 baseline)")

  # Final resume finishes evaluation cleanly without any extra proposal calls
  resumed_done <- compile(
    pipe,
    tp,
    dataset,
    .llm = task_chat,
    .reflection_llm = refl_chat,
    control = optimizer_control(
      max_provider_calls = 10L,
      checkpoint_path = path,
      checkpoint_registry = registry,
      resume = TRUE
    )
  )
  expect_false(gepa_test_metadata(resumed_done)$partial)
  expect_length(proposal_log, 2L)
})
