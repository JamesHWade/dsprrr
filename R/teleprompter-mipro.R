# MIPROv2 Teleprompter
#
# Implements a lightweight MIPROv2 optimizer with demo bootstrapping,
# instruction candidate generation, and discrete BO over combinations.

#' MIPROv2: search instructions and demonstrations together
#'
#' @include teleprompter.R teleprompter-bootstrap.R optimizer-core.R
#' @include optimizer-logging.R optimizer-discrete-bo.R
#'
#' @description
#' `MIPROv2()` builds a few candidate demonstration sets and candidate
#' instructions, then searches their combinations: most trials score a small
#' minibatch of training rows, and every few trials a combination is scored on
#' the full validation set. [compile()] returns a copy of the program with the
#' best combination.
#'
#' @details
#' ## Candidates
#'
#' * Demonstration sets: one [LabeledFewShot()] set of `max_labeled_demos`
#'   rows, plus [BootstrapFewShot()] runs with different seeds. Because
#'   BootstrapFewShot does not currently shuffle rows, the bootstrapped sets
#'   are often identical.
#' * Instructions: the program's own instructions, plus candidate rewrites.
#'   When `prompt_model` is provided or `propose_instructions = TRUE`, MIPROv2
#'   uses a grounded LLM proposer (calling `prompt_model %||% .llm` on a fresh,
#'   turn-cleared clone with `init_temperature`) that summarizes the dataset,
#'   inspects sampled demonstrations and signature fields, and proposes diverse
#'   task-specific instructions. When disabled (`propose_instructions = FALSE`)
#'   or when no prompt Chat is available or a proposal fails, MIPROv2 falls back
#'   cleanly to deterministic tip-based variants (up to 6 distinct candidates).
#'
#' ## Search
#'
#' Every pairing of a demonstration set and an instruction is a candidate.
#' DSPy searches these with Bayesian optimization; dsprrr uses a UCB1 bandit.
#' Each candidate is first tried once, in random order. After that, each trial
#' picks the candidate with the highest mean score plus an exploration bonus
#' of `sqrt(2 * log(t) / n)`, where `t` is the trial number and `n` is how
#' often the candidate was tried. Most trials score a random minibatch of
#' `trainset`; at a fixed interval (see Presets) a trial scores the whole
#' `valset` instead, or `trainset` when no `valset` is given. The winner is
#' the candidate with the best full evaluation, or, with a warning, the best
#' minibatch score when no full evaluation finished. A scheduled full
#' evaluation prioritizes the highest mean-scoring candidate that has not yet
#' completed a successful full evaluation, even when untried candidates
#' remain. Full-only schedules retain the initial untried-candidate
#' exploration, and failed or `NA` full evaluations remain eligible for retry.
#'
#' ## Presets
#'
#' | `auto` | Trials | Minibatch rows | Full evaluation every | Demo sets | Instructions |
#' |---|---|---|---|---|---|
#' | `"light"` (default) | 20 | 5 | 5 trials | 3 | 5 |
#' | `"medium"` | 50 | 10 | 10 trials | 5 | 6 |
#' | `"heavy"` | 100 | 20 | 20 trials | 7 | 6 |
#' | `NULL` | `num_candidates` (20 if `NULL`) | 10 | 5 trials | 4 | `num_candidates`, at most 6 |
#'
#' Demo sets and instructions are upper bounds: a bootstrap run that collects
#' no demonstrations adds no set. Minibatches never exceed `nrow(trainset)`.
#' The training set needs more rows
#' than `max_labeled_demos`: otherwise the run currently stops before the first
#' trial and returns the program unchanged, with status `"partial"` in
#' [optimization_result()].
#'
#' ## Nested predictors
#'
#' For programs with nested predictors, such as an RLM, MIPROv2 tunes each
#' inner predictor's instructions and keeps their demonstrations. Set
#' `max_bootstrapped_demos = 0L` for these programs.
#'
#' @param metric A metric function (required), such as
#'   `metric_exact_match(field = "answer")`.
#' @param metric_threshold Passed to the [BootstrapFewShot()] demonstration
#'   runs: the minimum score for a bootstrapped output to become a
#'   demonstration. `NULL` (the default) keeps any output that scores above 0.
#' @param max_errors Integer; stop after this many consecutive failed
#'   evaluations when [compile()] gets no `control` (default `5L`).
#' @param task_model Optional ellmer Chat used to score candidates during the
#'   search. `NULL` (the default) uses the `.llm` passed to [compile()]. The
#'   demonstration runs always use `.llm`, and the compiled program does not
#'   keep `task_model`.
#' @param prompt_model Optional ellmer Chat used to summarize the dataset and
#'   propose grounded instruction candidates. Each proposal uses a fresh,
#'   turn-cleared clone so the supplied Chat is never mutated. When `NULL` (the
#'   default) and `propose_instructions = TRUE`, `.llm` is used instead.
#' @param init_temperature Optional sampling temperature applied to cloned
#'   `prompt_model` calls during instruction proposal (default `1.0`). Set to
#'   `NULL` to keep the prompt Chat's configured temperature unchanged.
#' @param propose_instructions Optional logical controlling whether MIPROv2
#'   calls an LLM to propose grounded instruction candidates. `NULL` (the
#'   default) enables LLM proposals automatically when `prompt_model` is
#'   supplied and uses static tips otherwise. `TRUE` enables LLM proposals using
#'   `prompt_model %||% .llm` (falling back cleanly to static tips if
#'   unavailable); `FALSE` always uses static tips.
#' @param trial_temperature Optional temperature for scoring candidates. The
#'   default `NULL` preserves each predictor's settings. The override applies
#'   only during search. Each trial has a separate response cache entry,
#'   including when a later trial scores the same candidate again.
#' @param teacher_settings Passed to the [BootstrapFewShot()] demonstration
#'   runs. These settings do not affect candidate scoring.
#' @param max_bootstrapped_demos,max_labeled_demos Integer settings for the
#'   demonstration candidates (defaults `4L` and `4L`), with the same meaning
#'   as in [BootstrapFewShot()].
#' @param auto Search preset: `"light"` (the default), `"medium"`, `"heavy"`,
#'   or `NULL` to size the search with `num_candidates`. See Presets.
#' @param num_candidates Used only when `auto = NULL`: sets both the number of
#'   trials and the number of instruction candidates.
#' @param num_threads Integer number of rows scored at the same time
#'   (default `1L`). Ignored when [compile()] gets a `control`.
#' @param seed Integer seed (default `9L`) for the candidate order, minibatches,
#'   tip choice and bootstrap seeds. It must be an integer such as `42L`; a
#'   double such as `42` currently makes compilation fail.
#' @param track_stats Whether to keep the trial history in
#'   `optimization_result()$trials` (default `TRUE`).
#' @param log_dir Directory for a [TrialLog] with one trial per search step, or
#'   `NULL` (the default).
#'
#' @return A `MIPROv2` object to pass to [compile()].
#' @family teleprompters
#' @export
#'
#' @examples
#' tp <- MIPROv2(
#'   metric = metric_exact_match(field = "answer"),
#'   auto = "light",
#'   max_labeled_demos = 2L,
#'   max_bootstrapped_demos = 2L
#' )
#' tp
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   qa <- module(signature("question -> answer"))
#'   # Use a few dozen rows in practice
#'   trainset <- data.frame(
#'     question = c(
#'       "Capital of France?", "Capital of Peru?", "Capital of Chad?",
#'       "Capital of Cuba?", "Capital of Laos?", "Capital of Oman?"
#'     ),
#'     answer = c("Paris", "Lima", "N'Djamena", "Havana", "Vientiane", "Muscat")
#'   )
#'   compiled <- compile(
#'     qa,
#'     tp,
#'     trainset,
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   optimization_result(compiled)
#' }
#' }
MIPROv2 <- S7::new_class(
  "MIPROv2",
  parent = Teleprompter,
  properties = list(
    task_model = prop_optional_chat("task_model"),
    prompt_model = prop_optional_chat("prompt_model"),
    init_temperature = prop_optional_temperature(
      "init_temperature",
      default = 1.0
    ),
    propose_instructions = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (!is.null(value) && !rlang::is_bool(value)) {
          return("propose_instructions must be TRUE, FALSE, or NULL")
        }
        NULL
      }
    ),
    teacher_settings = prop_bootstrap_teacher_settings(),
    max_bootstrapped_demos = prop_scalar_int(
      "max_bootstrapped_demos",
      default = 4L,
      min = 0L
    ),
    max_labeled_demos = prop_scalar_int(
      "max_labeled_demos",
      default = 4L,
      min = 0L
    ),
    auto = S7::new_property(
      S7::class_any,
      default = "light",
      validator = function(value) {
        valid <- c("light", "medium", "heavy")
        if (
          !is.null(value) && (!rlang::is_string(value) || !value %in% valid)
        ) {
          return("auto must be NULL or one of: light, medium, heavy")
        }
        NULL
      }
    ),
    num_candidates = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (!is.null(value)) {
          if (
            !is.numeric(value) ||
              length(value) != 1L ||
              is.na(value) ||
              value < 1
          ) {
            return("num_candidates must be a positive integer or NULL")
          }
        }
        NULL
      }
    ),
    num_threads = prop_scalar_int("num_threads", default = 1L, min = 1L),
    seed = prop_optional_seed(default = 9L),
    track_stats = prop_scalar_bool(
      "track_stats",
      default = TRUE,
      message = "track_stats must be a single logical value"
    ),
    log_dir = prop_optional_log_dir(),
    trial_temperature = prop_optional_temperature("trial_temperature")
  )
)

#' Compile method for MIPROv2
#' @noRd
mipro_named_predictors <- function(program, boundaries = "respect") {
  parameters <- named_parameters(
    program,
    include_root = TRUE,
    boundaries = boundaries
  )
  parameters[vapply(
    parameters,
    inherits,
    logical(1),
    what = "PredictModule"
  )]
}

mipro_uses_component_candidates <- function(program) {
  predictors <- mipro_named_predictors(program, boundaries = "cross")
  length(predictors) > 0L &&
    !(length(predictors) == 1L &&
      identical(names(predictors), "$") &&
      identical(predictors[[1L]], program))
}

mipro_apply_candidate <- function(program, candidate) {
  compiled <- copy_module(program)

  if (!is.null(candidate$components)) {
    predictors <- mipro_named_predictors(compiled, boundaries = "respect")
    component_paths <- names(candidate$components)
    predictor_paths <- names(predictors)
    if (
      is.null(component_paths) ||
        !setequal(component_paths, predictor_paths)
    ) {
      cli::cli_abort(
        c(
          "MIPROv2 component candidate does not match the program graph",
          "x" = "Candidate paths: {toString(component_paths)}",
          "x" = "Predictor paths: {toString(predictor_paths)}"
        ),
        class = "dsprrr_mipro_component_mismatch"
      )
    }

    for (path in predictor_paths) {
      component <- candidate$components[[path]]
      predictor <- predictors[[path]]
      if (!is.null(component$demos)) {
        predictor$demos <- lapply(component$demos, identity)
      }
      if (!is.null(component$instructions)) {
        predictor$apply_optimization_params(list(
          instructions = component$instructions
        ))
      }
    }
    return(compiled)
  }

  compiled$demos <- candidate$demos %||% list()
  compiled$signature <- Signature(
    inputs = compiled$signature@inputs,
    output_type = compiled$signature@output_type,
    instructions = candidate$instructions %||%
      compiled$signature@instructions
  )
  compiled
}

mipro_result_best_params <- function(candidate) {
  params <- candidate$params %||% list()
  params$instructions <- NULL
  params
}

mipro_finalize_program <- function(
  compiled,
  settings,
  minibatch_size,
  demo_candidates,
  instruction_candidates,
  bo_result,
  partial = FALSE,
  component_mode = FALSE
) {
  budget_summary <- bo_result$budget_summary
  trials <- bo_result$trial_history %||% tibble::tibble()
  best_candidate <- bo_result$best_candidate
  best_score <- bo_result$best_score %||% NA_real_
  best_trial <- bo_result$best_trial
  details <- list(
    auto = settings$auto,
    planned_trials = settings$trials,
    minibatch_size = minibatch_size,
    full_eval_every = settings$full_eval_every,
    demo_candidates = lapply(demo_candidates, function(x) x$params),
    instruction_candidates = lapply(
      instruction_candidates,
      function(x) x$params
    ),
    candidate_scope = if (component_mode) {
      "predictor_components"
    } else {
      "root_program"
    },
    demo_mode = if (component_mode) "preserved" else "optimized",
    effective_labeled_demos = if (component_mode) 0L else NULL,
    effective_bootstrapped_demos = if (component_mode) 0L else NULL
  )
  record_optimization_result(
    compiled,
    optimizer = "MIPROv2",
    status = if (isTRUE(partial)) "partial" else "completed",
    best_score = best_score,
    best_trial = best_trial,
    best_params = mipro_result_best_params(best_candidate),
    trials = trials,
    lineage = list(best_candidate_id = best_candidate$id %||% NULL),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = details
  )
  compiled
}

#' Compile method for MIPROv2 with deterministic checkpoint resume
#' @noRd
compile_mipro <- function(
  teleprompter,
  program,
  trainset,
  valset = NULL,
  .llm = NULL,
  control = NULL,
  ...
) {
  if (!inherits(program, "Module")) {
    cli::cli_abort("MIPROv2 currently only supports Module objects")
  }
  if (!is.data.frame(trainset)) {
    cli::cli_abort("{.arg trainset} must be a data frame")
  }
  if (nrow(trainset) == 0L) {
    cli::cli_warn("Empty trainset provided, returning unmodified program")
    return(program)
  }
  if (is.null(teleprompter@metric)) {
    cli::cli_abort("MIPROv2 requires a metric function")
  }

  component_mode <- mipro_uses_component_candidates(program)
  if (component_mode && teleprompter@max_bootstrapped_demos > 0L) {
    cli::cli_abort(
      c(
        "MIPROv2 cannot bootstrap demonstrations for nested predictors yet",
        "x" = paste(
          "The root trace does not provide bounded predictor-local inputs and",
          "outputs for each child."
        ),
        "i" = paste(
          "Set {.arg max_bootstrapped_demos = 0} to optimize child",
          "instructions without changing their demonstrations."
        )
      ),
      class = "dsprrr_mipro_graph_bootstrap_unsupported"
    )
  }

  evalset <- valset %||% trainset
  control <- optimizer_control_for_teleprompter(
    teleprompter,
    control = control,
    num_threads = teleprompter@num_threads
  )
  settings <- resolve_mipro_settings(
    auto = teleprompter@auto,
    num_candidates = teleprompter@num_candidates,
    n_train = nrow(trainset)
  )
  settings$auto <- teleprompter@auto
  settings$trial_temperature <- teleprompter@trial_temperature
  minibatch_size <- min(settings$minibatch_size, nrow(trainset))

  checkpoint_context <- NULL
  if (optimizer_checkpoint_enabled(control)) {
    registry <- artifact_validate_registry(control@checkpoint_registry)
    checkpoint_context <- optimizer_checkpoint_begin(
      optimizer_name = "MIPROv2",
      optimizer_version = 2L,
      program = program,
      data = list(trainset = trainset, valset = valset),
      metric = teleprompter@metric,
      config = list(
        auto = teleprompter@auto,
        num_candidates = teleprompter@num_candidates,
        max_bootstrapped_demos = teleprompter@max_bootstrapped_demos,
        max_labeled_demos = teleprompter@max_labeled_demos,
        teacher_settings = teleprompter@teacher_settings,
        metric_threshold = teleprompter@metric_threshold,
        seed = teleprompter@seed,
        candidate_scope = if (component_mode) {
          "predictor_components"
        } else {
          "root"
        },
        settings = settings,
        demo_runtime = optimizer_checkpoint_effective_runtime_identity(
          program,
          .llm = .llm,
          registry = registry,
          path = "demo_runtime"
        ),
        task_runtime = optimizer_checkpoint_effective_runtime_identity(
          program,
          .llm = teleprompter@task_model %||% .llm,
          registry = registry,
          path = "task_runtime"
        ),
        propose_instructions = mipro_use_llm_proposer(teleprompter),
        init_temperature = if (mipro_use_llm_proposer(teleprompter)) {
          teleprompter@init_temperature
        } else {
          NULL
        },
        prompt_runtime = if (mipro_use_llm_proposer(teleprompter)) {
          optimizer_checkpoint_effective_runtime_identity(
            program,
            .llm = teleprompter@prompt_model %||% .llm,
            registry = registry,
            path = "prompt_runtime"
          )
        } else {
          NULL
        },
        prompt_config = if (mipro_use_llm_proposer(teleprompter)) {
          mipro_prompt_chat_config_identity(
            teleprompter@prompt_model %||%
              .llm %||%
              program$chat %||%
              get_default_chat(create = FALSE),
            init_temperature = teleprompter@init_temperature
          )
        } else {
          NULL
        }
      ),
      control = control,
      initial_state = list(
        kind = "mipro_v1",
        demo_generation = NULL,
        instruction_generation = NULL,
        instruction_candidates = list(),
        bo = NULL
      ),
      initial_phase = "demo_candidates"
    )
    if (identical(checkpoint_context$phase, "complete")) {
      return(checkpoint_context$best_program)
    }
  }

  budget <- checkpoint_context$budget %||% new_optimizer_budget(control)
  state <- checkpoint_context$search_state %||%
    list(
      kind = "mipro_v1",
      demo_generation = NULL,
      instruction_generation = NULL,
      instruction_candidates = list(),
      bo = NULL
    )
  valid_mipro_state_names <- is.list(state) &&
    identical(state$kind, "mipro_v1") &&
    (setequal(
      names(state),
      c("kind", "demo_generation", "instruction_candidates", "bo")
    ) ||
      setequal(
        names(state),
        c(
          "kind",
          "demo_generation",
          "instruction_generation",
          "instruction_candidates",
          "bo"
        )
      ))
  if (!valid_mipro_state_names) {
    cli::cli_abort(
      "MIPRO checkpoint search state is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  if (!"instruction_generation" %in% names(state)) {
    state$instruction_generation <- NULL
  }

  if (!is.null(checkpoint_context) && isTRUE(checkpoint_context$resumed)) {
    outer_rng <- optimizer_checkpoint_capture_rng()
    optimizer_checkpoint_restore_rng(checkpoint_context$rng)
    on.exit(optimizer_checkpoint_restore_rng(outer_rng), add = TRUE)
  }

  best_partial <- checkpoint_context$best_program %||% copy_module(program)
  write_checkpoint <- function(phase, best_program = best_partial) {
    best_partial <<- best_program
    if (!is.null(checkpoint_context)) {
      optimizer_checkpoint_write(
        checkpoint_context,
        phase = phase,
        search_state = state,
        lineage = list(),
        best_program = best_program
      )
    }
    invisible(NULL)
  }

  demo_result <- if (component_mode) {
    generate_mipro_component_demo_candidates(
      program = program,
      teleprompter = teleprompter,
      budget = budget,
      resume_state = state$demo_generation
    )
  } else {
    generate_mipro_demo_candidates(
      program = program,
      trainset = trainset,
      teleprompter = teleprompter,
      .llm = .llm,
      max_candidates = settings$demo_candidates,
      control = control,
      budget = budget,
      resume_state = state$demo_generation,
      on_progress = function(...) {
        update <- list(...)
        state$demo_generation <<- update$state
        write_checkpoint("demo_candidates", update$best_program)
      },
      return_state = TRUE
    )
  }
  required_demo_fields <- c("candidates", "state", "complete", "budget")
  if (
    !is.list(demo_result) ||
      !all(required_demo_fields %in% names(demo_result)) ||
      !is.logical(demo_result$complete) ||
      length(demo_result$complete) != 1L ||
      is.na(demo_result$complete)
  ) {
    cli::cli_abort(
      "Internal MIPRO demo generation returned an invalid result",
      class = "dsprrr_mipro_internal_error"
    )
  }
  demo_candidates <- demo_result$candidates
  state$demo_generation <- demo_result$state

  if (!isTRUE(demo_result$complete) || optimizer_budget_stopped(budget)) {
    summary <- optimizer_budget_summary(budget)
    partial_result <- list(
      best_candidate = NULL,
      trial_history = tibble::tibble(),
      budget_summary = summary
    )
    partial <- mipro_finalize_program(
      best_partial,
      settings,
      minibatch_size,
      demo_candidates,
      list(),
      partial_result,
      partial = TRUE,
      component_mode = component_mode
    )
    write_checkpoint("demo_candidates", partial)
    return(partial)
  }

  instruction_candidates <- state$instruction_candidates
  if (length(instruction_candidates) == 0L) {
    inst_raw <- if (component_mode) {
      generate_mipro_component_instruction_candidates(
        program = program,
        trainset = trainset,
        teleprompter = teleprompter,
        max_candidates = settings$instruction_candidates,
        .llm = .llm,
        budget = budget,
        resume_state = state$instruction_generation,
        on_progress = function(inst_state) {
          state$instruction_generation <<- inst_state
          write_checkpoint("instruction_candidates", best_partial)
        },
        return_state = TRUE
      )
    } else {
      generate_mipro_instruction_candidates(
        program = program,
        trainset = trainset,
        demo_candidates = demo_candidates,
        teleprompter = teleprompter,
        max_candidates = settings$instruction_candidates,
        .llm = .llm,
        budget = budget,
        resume_state = state$instruction_generation,
        on_progress = function(inst_state) {
          state$instruction_generation <<- inst_state
          write_checkpoint("instruction_candidates", best_partial)
        },
        return_state = TRUE
      )
    }
    inst_result <- if (
      is.list(inst_raw) && all(c("candidates", "complete") %in% names(inst_raw))
    ) {
      inst_raw
    } else {
      list(candidates = inst_raw, state = NULL, complete = TRUE)
    }
    state$instruction_generation <- inst_result$state

    if (!isTRUE(inst_result$complete) || optimizer_budget_stopped(budget)) {
      summary <- optimizer_budget_summary(budget)
      partial_result <- list(
        best_candidate = NULL,
        trial_history = tibble::tibble(),
        budget_summary = summary
      )
      partial <- mipro_finalize_program(
        best_partial,
        settings,
        minibatch_size,
        demo_candidates,
        inst_result$candidates,
        partial_result,
        partial = TRUE,
        component_mode = component_mode
      )
      if (isTRUE(inst_result$complete)) {
        state$instruction_candidates <- inst_result$candidates
        write_checkpoint("discrete_bo", partial)
      } else {
        write_checkpoint("instruction_candidates", partial)
      }
      return(partial)
    }

    instruction_candidates <- inst_result$candidates
    state$instruction_candidates <- instruction_candidates
    write_checkpoint("discrete_bo", best_partial)
  }

  candidate_grid <- if (component_mode) {
    expand_mipro_component_candidates(
      demo_candidates = demo_candidates,
      instruction_candidates = instruction_candidates
    )
  } else {
    expand_mipro_candidates(
      demo_candidates = demo_candidates,
      instruction_candidates = instruction_candidates
    )
  }
  if (length(candidate_grid) == 0L) {
    cli::cli_abort(
      c(
        "No valid candidate configurations generated",
        "i" = "Demo candidates: {length(demo_candidates)}",
        "i" = "Instruction candidates: {length(instruction_candidates)}",
        "!" = "Check if trainset has sufficient examples for bootstrapping"
      ),
      class = "dsprrr_mipro_no_candidates"
    )
  }

  trial_log <- teleprompter_init_trial_log(control, "MIPROv2")

  eval_fn <- function(
    candidate,
    eval_type,
    trial_idx,
    budget,
    unit_id,
    partial_records,
    on_progress
  ) {
    data <- if (eval_type == "full") {
      evalset
    } else {
      sample_dataset(
        trainset,
        n = minibatch_size,
        seed = if (is.null(teleprompter@seed)) {
          NULL
        } else {
          teleprompter@seed + trial_idx
        }
      )
    }
    compiled <- mipro_apply_candidate(program, candidate)
    if (!is.null(teleprompter@trial_temperature)) {
      predictors <- if (component_mode) {
        mipro_named_predictors(compiled)
      } else {
        list(compiled)
      }
      for (predictor in predictors) {
        predictor$config$params$temperature <- teleprompter@trial_temperature
      }
    }
    with_rollout_scope(
      unit_id,
      optimizer_eval_program(
        compiled,
        data,
        teleprompter@metric,
        .llm = teleprompter@task_model %||% .llm,
        control = control,
        budget = budget,
        stage = paste0("discrete_bo_", eval_type),
        unit_id = unit_id,
        partial_records = partial_records,
        on_progress = on_progress
      )
    )
  }

  bo_result <- run_discrete_bo(
    candidates = candidate_grid,
    eval_fn = eval_fn,
    control = control,
    max_trials = settings$trials,
    minibatch_size = minibatch_size,
    full_eval_every = settings$full_eval_every,
    trial_log = trial_log,
    seed = teleprompter@seed,
    track_stats = teleprompter@track_stats,
    budget = budget,
    resume_state = state$bo,
    resumable_eval = TRUE,
    on_progress = function(...) {
      update <- list(...)
      state$bo <<- update$state
      candidate <- update$best_candidate %||% candidate_grid[[1L]]
      write_checkpoint("discrete_bo", mipro_apply_candidate(program, candidate))
    }
  )
  state$bo <- bo_result$resume_state %||% state$bo

  best_candidate <- bo_result$best_candidate
  if (is.null(best_candidate)) {
    if (optimizer_budget_stopped(budget)) {
      best_candidate <- candidate_grid[[1L]]
    } else {
      cli::cli_abort("MIPROv2 failed to select a best candidate")
    }
  }
  compiled <- mipro_apply_candidate(program, best_candidate)
  bo_result$best_candidate <- best_candidate
  compiled <- mipro_finalize_program(
    compiled,
    settings,
    minibatch_size,
    demo_candidates,
    instruction_candidates,
    bo_result,
    partial = !isTRUE(bo_result$complete),
    component_mode = component_mode
  )
  write_checkpoint(
    if (isTRUE(bo_result$complete)) "complete" else "discrete_bo",
    compiled
  )
  compiled
}

resolve_mipro_settings <- function(auto, num_candidates, n_train) {
  if (is.null(auto)) {
    list(
      trials = as.integer(num_candidates %||% 20L),
      minibatch_size = min(10L, n_train),
      full_eval_every = 5L,
      demo_candidates = 4L,
      instruction_candidates = as.integer(num_candidates %||% 6L)
    )
  } else if (auto == "light") {
    list(
      trials = 20L,
      minibatch_size = min(5L, n_train),
      full_eval_every = 5L,
      demo_candidates = 3L,
      instruction_candidates = 5L
    )
  } else if (auto == "medium") {
    list(
      trials = 50L,
      minibatch_size = min(10L, n_train),
      full_eval_every = 10L,
      demo_candidates = 5L,
      instruction_candidates = 8L
    )
  } else {
    list(
      trials = 100L,
      minibatch_size = min(20L, n_train),
      full_eval_every = 20L,
      demo_candidates = 7L,
      instruction_candidates = 12L
    )
  }
}

generate_mipro_component_demo_candidates <- function(
  program,
  teleprompter,
  budget,
  resume_state = NULL
) {
  predictors <- mipro_named_predictors(program)
  if (length(predictors) == 0L) {
    cli::cli_abort(
      "MIPROv2 found no mutable Predict children in the program graph",
      class = "dsprrr_mipro_no_component_predictors"
    )
  }

  state <- resume_state %||%
    list(
      kind = "mipro_component_demos_v1",
      candidates = NULL
    )
  if (
    !is.list(state) ||
      !setequal(names(state), c("kind", "candidates")) ||
      !identical(state$kind, "mipro_component_demos_v1")
  ) {
    cli::cli_abort(
      "MIPRO component demo-candidate state is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }

  if (is.null(state$candidates)) {
    demo_counts <- vapply(predictors, function(x) length(x$demos), integer(1))
    state$candidates <- list(list(
      id = "preserved_component_demos",
      params = list(
        id = "preserved_component_demos",
        type = "component_instruction_only",
        demo_counts = as.list(demo_counts),
        requested_labeled_demos = teleprompter@max_labeled_demos,
        effective_labeled_demos = 0L,
        effective_bootstrapped_demos = 0L
      )
    ))
  }

  list(
    candidates = state$candidates,
    state = state,
    complete = TRUE,
    budget = budget
  )
}

generate_mipro_demo_candidates <- function(
  program,
  trainset,
  teleprompter,
  .llm,
  max_candidates,
  control = NULL,
  budget = NULL,
  resume_state = NULL,
  on_progress = NULL,
  return_state = FALSE
) {
  control <- optimizer_control_for_teleprompter(
    teleprompter,
    control = control
  )
  budget <- budget %||% new_optimizer_budget(control)
  state <- resume_state %||%
    list(
      candidates = list(),
      bootstrap_states = list(),
      bootstrap_phases = list(),
      completed_seeds = integer(),
      seeds = NULL
    )
  required <- c(
    "candidates",
    "bootstrap_states",
    "bootstrap_phases",
    "completed_seeds",
    "seeds"
  )
  if (!is.list(state) || !setequal(names(state), required)) {
    cli::cli_abort(
      "MIPRO demo-candidate resume state is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  candidates <- state$candidates

  report_progress <- function(best_program = program) {
    state$candidates <<- candidates
    if (is.function(on_progress)) {
      on_progress(
        state = state,
        best_program = best_program,
        budget = budget
      )
    }
    invisible(NULL)
  }

  candidate_ids <- vapply(
    candidates,
    function(candidate) candidate$id %||% NA_character_,
    character(1)
  )
  if (!"labeled" %in% candidate_ids) {
    labeled_tp <- LabeledFewShot(
      k = teleprompter@max_labeled_demos,
      sample = TRUE,
      seed = as.integer(teleprompter@seed %||% 123L)
    )
    labeled_module <- compile_labeled(
      labeled_tp,
      program,
      trainset,
      .llm = .llm
    )
    candidates[[length(candidates) + 1L]] <- list(
      id = "labeled",
      demos = labeled_module$demos,
      params = list(
        id = "labeled",
        type = "labeled",
        n_demos = length(labeled_module$demos)
      )
    )
    report_progress(labeled_module)
  }

  n_bootstrap <- max(0L, max_candidates - 1L)
  if (is.null(state$seeds)) {
    state$seeds <- mipro_bootstrap_seeds(teleprompter@seed, n_bootstrap)
    report_progress()
  }
  seeds <- as.integer(state$seeds)
  if (length(seeds) != n_bootstrap) {
    cli::cli_abort(
      "MIPRO bootstrap seed state is incompatible with this run",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  if (length(seeds) > 0L) {
    for (seed in seeds) {
      if (seed %in% state$completed_seeds) {
        next
      }
      if (optimizer_budget_stopped(budget)) {
        break
      }
      key <- as.character(seed)
      bootstrap_tp <- BootstrapFewShot(
        metric = teleprompter@metric,
        metric_threshold = teleprompter@metric_threshold,
        max_bootstrapped_demos = teleprompter@max_bootstrapped_demos,
        max_labeled_demos = teleprompter@max_labeled_demos,
        max_rounds = 1L,
        teacher_settings = teleprompter@teacher_settings,
        seed = as.integer(seed)
      )
      boot_result <- tryCatch(
        {
          compile_bootstrap(
            bootstrap_tp,
            program,
            trainset,
            .llm = .llm,
            control = control,
            .optimizer_budget = budget,
            .checkpoint_namespace = paste0("mipro:demo:seed:", seed),
            .resume_state = state$bootstrap_states[[key]],
            .checkpoint_callback = function(...) {
              update <- list(...)
              state$bootstrap_states[[key]] <<- update$state
              state$bootstrap_phases[[key]] <<- update$phase
              report_progress(update$best_program)
            }
          )
        },
        error = function(e) {
          cli::cli_warn(
            c(
              "Bootstrap compilation failed for seed {seed}",
              "x" = conditionMessage(e),
              "i" = "This candidate will be skipped"
            ),
            class = "dsprrr_mipro_bootstrap_warning"
          )
          NULL
        }
      )

      bootstrap_complete <- identical(
        state$bootstrap_phases[[key]],
        "complete"
      )
      if (is.null(boot_result) && !optimizer_budget_stopped(budget)) {
        bootstrap_complete <- TRUE
      }
      if (!bootstrap_complete) {
        break
      }
      state$completed_seeds <- unique(c(state$completed_seeds, seed))
      if (!is.null(boot_result) && length(boot_result$demos) > 0L) {
        candidates[[length(candidates) + 1L]] <- list(
          id = paste0("bootstrap_", seed),
          demos = boot_result$demos,
          params = list(
            id = paste0("bootstrap_", seed),
            type = "bootstrap",
            seed = seed,
            n_demos = length(boot_result$demos)
          )
        )
      }
      report_progress(boot_result %||% program)
    }
  }

  state$candidates <- candidates
  complete <- all(seeds %in% state$completed_seeds)
  if (return_state) {
    return(list(
      candidates = candidates,
      state = state,
      complete = complete,
      budget = budget
    ))
  }
  candidates
}

mipro_bootstrap_seeds <- function(seed, n) {
  if (n <= 0L) {
    return(integer())
  }
  outer_rng <- optimizer_checkpoint_capture_rng()
  on.exit(optimizer_checkpoint_restore_rng(outer_rng), add = TRUE)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  as.integer(sample.int(10000L, n))
}

mipro_use_llm_proposer <- function(teleprompter) {
  if (!is.null(teleprompter@propose_instructions)) {
    return(isTRUE(teleprompter@propose_instructions))
  }
  !is.null(teleprompter@prompt_model)
}

mipro_prompt_chat_config_identity <- function(chat, init_temperature = NULL) {
  if (is.null(chat)) {
    return(NULL)
  }
  canonicalize <- function(x) {
    if (is.list(x) && !is.null(names(x)) && length(x) > 1L) {
      x <- x[order(names(x))]
    }
    x
  }
  sys_prompt <- tryCatch(
    {
      fn <- chat[["get_system_prompt"]]
      if (is.function(fn)) fn() else NULL
    },
    error = function(e) NULL
  )
  state <- tryCatch(
    ellmer_chat_private_state(chat, "reading prompt Chat configuration"),
    error = function(e) NULL
  )
  model_params <- if (!is.null(state)) {
    tryCatch(S7::prop(state$model, "params") %||% list(), error = function(e) {
      list()
    })
  } else {
    tryCatch(
      {
        fn <- chat[["get_params"]]
        if (is.function(fn)) fn() %||% list() else list()
      },
      error = function(e) list()
    )
  }
  extra_args <- if (!is.null(state)) {
    tryCatch(
      S7::prop(state$model, "extra_args") %||% list(),
      error = function(e) list()
    )
  } else {
    list()
  }
  if (!is.null(init_temperature)) {
    model_params$temperature <- init_temperature
  }
  list(
    system_prompt_sha256 = digest::digest(
      sys_prompt,
      algo = "sha256",
      serialize = TRUE
    ),
    params_sha256 = digest::digest(
      list(
        params = canonicalize(model_params),
        extra_args = canonicalize(extra_args)
      ),
      algo = "sha256",
      serialize = TRUE
    )
  )
}

mipro_clone_prompt_chat <- function(chat, temperature = NULL) {
  cloned <- clone_ellmer_chat(chat, arg = "prompt_model", reset_turns = TRUE)
  if (!is.null(temperature)) {
    cloned <- apply_chat_params(cloned, list(temperature = temperature))
  }
  cloned
}

mipro_prompt_chat_call <- function(
  chat,
  prompt,
  temperature = NULL,
  budget = NULL,
  unit_id = NULL
) {
  if (!is.null(budget) && optimizer_budget_stopped(budget)) {
    return(list(status = "stopped", value = NULL))
  }
  cloned <- mipro_clone_prompt_chat(chat, temperature = temperature)
  invoke <- function() {
    chat_formals <- names(formals(cloned$chat))
    args <- list(prompt)
    if ("echo" %in% chat_formals) {
      args$echo <- "none"
    }
    tryCatch(
      do.call(cloned$chat, args),
      error = function(e) {
        cli::cli_warn(
          "MIPROv2 instruction proposal call failed; falling back to static candidate: {conditionMessage(e)}",
          class = "dsprrr_mipro_proposal_warning"
        )
        NULL
      }
    )
  }

  if (!is.null(budget)) {
    req <- optimizer_budgeted_provider_call(
      budget = budget,
      model = cloned,
      stage = "mipro_instruction_proposal",
      unit_id = unit_id %||% "mipro:propose",
      call = invoke,
      success = function(value, condition) {
        is.null(condition) &&
          is.character(value) &&
          length(value) == 1L &&
          !is.na(value) &&
          nzchar(trimws(value))
      }
    )
    if (!isTRUE(req$started)) {
      return(list(status = "stopped", value = NULL))
    }
    response <- req$value
  } else {
    response <- invoke()
  }

  if (!is.character(response) || length(response) != 1L || is.na(response)) {
    return(list(status = "failed", value = NULL))
  }
  cleaned <- trimws(response)
  if (grepl("^```", cleaned) && grepl("```$", cleaned)) {
    cleaned <- sub(
      "^```(?:[A-Za-z0-9_-]+)?[ \\t]*\\r?\\n?",
      "",
      cleaned,
      perl = TRUE
    )
    cleaned <- sub("\\r?\\n?```$", "", cleaned, perl = TRUE)
    cleaned <- trimws(cleaned)
  }
  if (nzchar(cleaned)) {
    list(status = "ok", value = cleaned)
  } else {
    list(status = "failed", value = NULL)
  }
}

mipro_format_sample_rows <- function(trainset, signature, max_rows = 4L) {
  n <- min(nrow(trainset), as.integer(max_rows))
  if (n <= 0L) {
    return("(no rows)")
  }
  input_names <- get_input_names(signature)
  output_col <- find_output_column(trainset, input_names)
  cols <- unique(c(
    intersect(input_names, names(trainset)),
    if (!is.null(output_col) && output_col %in% names(trainset)) output_col
  ))
  if (length(cols) == 0L) {
    cols <- names(trainset)[seq_len(min(ncol(trainset), 4L))]
  }

  lines <- vapply(
    seq_len(n),
    function(i) {
      fields <- vapply(
        cols,
        function(col) {
          val <- format_prompt_value(trainset[[col]][[i]])
          if (nchar(val) > 120L) {
            val <- paste0(substr(val, 1L, 117L), "...")
          }
          paste0(col, ": ", val)
        },
        character(1)
      )
      paste0("- ", paste(fields, collapse = " | "))
    },
    character(1)
  )
  paste(lines, collapse = "\n")
}

mipro_sample_demos_excerpt <- function(
  demo_candidates,
  signature,
  max_demos = 3L
) {
  if (!is.list(demo_candidates) || length(demo_candidates) == 0L) {
    return("")
  }
  demos <- list()
  for (cand in demo_candidates) {
    if (is.list(cand$demos) && length(cand$demos) > 0L) {
      demos <- c(demos, cand$demos)
    }
    if (length(demos) >= max_demos) {
      break
    }
  }
  if (length(demos) == 0L) {
    return("")
  }
  demos <- demos[seq_len(min(length(demos), max_demos))]
  format_demos(demos, signature)
}

mipro_proposal_tips <- function() {
  c(
    "Be concise and accurate.",
    "Reason step-by-step before answering.",
    "Only use information in the inputs.",
    "Avoid assumptions; stick to the data.",
    "Return only the final output field.",
    "Adopt a domain-expert perspective tailored to this dataset.",
    "Explicitly handle edge cases and ambiguous inputs carefully.",
    "Keep formatting strict and consistent across every example.",
    "Prioritize high-precision criteria that separate closely related outputs.",
    "Verify the answer against all supplied input fields before responding.",
    "Use clear, concrete decision rules grounded in the examples."
  )
}

generate_mipro_instruction_candidates <- function(
  program,
  trainset,
  demo_candidates,
  teleprompter,
  max_candidates,
  .llm = NULL,
  budget = NULL,
  resume_state = NULL,
  on_progress = NULL,
  return_state = FALSE
) {
  prompt_chat <- if (mipro_use_llm_proposer(teleprompter)) {
    teleprompter@prompt_model %||% .llm
  } else {
    NULL
  }
  generate_mipro_instruction_candidates_for_signature(
    signature = program$signature,
    summary_signature = program$signature,
    trainset = trainset,
    max_candidates = max_candidates,
    seed = teleprompter@seed,
    demo_candidates = demo_candidates,
    prompt_chat = prompt_chat,
    init_temperature = teleprompter@init_temperature,
    budget = budget,
    resume_state = resume_state,
    on_progress = on_progress,
    return_state = return_state
  )
}

generate_mipro_instruction_candidates_for_signature <- function(
  signature,
  summary_signature,
  trainset,
  max_candidates,
  seed,
  demo_candidates = list(),
  prompt_chat = NULL,
  init_temperature = 1.0,
  budget = NULL,
  component_path = "$",
  resume_state = NULL,
  on_progress = NULL,
  return_state = FALSE
) {
  base <- signature@instructions
  if (!nzchar(base)) {
    base <- "Use the inputs to produce the requested output."
  }

  static_summary <- summarize_mipro_dataset(trainset, summary_signature)
  static_tips <- c(
    "Be concise and accurate.",
    "Reason step-by-step before answering.",
    "Only use information in the inputs.",
    "Avoid assumptions; stick to the data.",
    "Return only the final output field."
  )

  base_candidates <- list(
    list(
      id = "base",
      instructions = base,
      params = list(id = "base", tip = NA_character_, source = "base")
    )
  )

  wrap_return <- function(candidates, state = NULL, complete = TRUE) {
    if (isTRUE(return_state)) {
      list(candidates = candidates, state = state, complete = isTRUE(complete))
    } else {
      candidates
    }
  }

  target_proposals <- max(0L, as.integer(max_candidates) - 1L)
  if (target_proposals == 0L) {
    return(wrap_return(base_candidates, state = NULL, complete = TRUE))
  }

  # Grounded LLM instruction proposer (DSPy GroundedProposer-style)
  if (!is.null(prompt_chat)) {
    state <- resume_state %||%
      list(
        kind = "mipro_instruction_gen_v1",
        summary_done = FALSE,
        grounded_summary = NULL,
        tip_order = NULL,
        candidates = base_candidates,
        next_proposal = 1L,
        complete = FALSE
      )
    required <- c(
      "kind",
      "summary_done",
      "grounded_summary",
      "tip_order",
      "candidates",
      "next_proposal",
      "complete"
    )
    if (
      !is.list(state) ||
        !setequal(names(state), required) ||
        !identical(state$kind, "mipro_instruction_gen_v1")
    ) {
      cli::cli_abort(
        "MIPRO instruction-generation resume state is malformed",
        class = "dsprrr_optimizer_checkpoint_malformed"
      )
    }

    report_progress <- function() {
      if (is.function(on_progress)) {
        on_progress(state)
      }
      invisible(NULL)
    }

    if (isTRUE(state$complete)) {
      return(wrap_return(state$candidates, state = state, complete = TRUE))
    }

    sample_rows <- mipro_format_sample_rows(trainset, summary_signature)
    demos_excerpt <- mipro_sample_demos_excerpt(demo_candidates, signature)

    if (!isTRUE(state$summary_done)) {
      summary_prompt <- paste(
        "Summarize the following task dataset in 2-3 concise sentences.",
        "Describe the domain, input patterns, and output conventions.",
        "",
        static_summary,
        "",
        "Sample rows:",
        sample_rows,
        sep = "\n"
      )
      summary_res <- mipro_prompt_chat_call(
        chat = prompt_chat,
        prompt = summary_prompt,
        temperature = init_temperature,
        budget = budget,
        unit_id = paste0("mipro:dataset_summary:", component_path)
      )
      if (identical(summary_res$status, "stopped")) {
        report_progress()
        return(wrap_return(state$candidates, state = state, complete = FALSE))
      }
      state$grounded_summary <- summary_res$value %||% static_summary
      state$summary_done <- TRUE
      report_progress()
    }
    grounded_summary <- state$grounded_summary %||% static_summary

    if (is.null(state$tip_order)) {
      all_tips <- mipro_proposal_tips()
      state$tip_order <- if (!is.null(seed)) {
        withr::with_seed(
          as.integer(seed),
          sample(
            all_tips,
            size = target_proposals,
            replace = target_proposals > length(all_tips)
          )
        )
      } else {
        sample(
          all_tips,
          size = target_proposals,
          replace = target_proposals > length(all_tips)
        )
      }
      report_progress()
    }
    tip_order <- state$tip_order

    seen_instructions <- vapply(
      state$candidates,
      function(cand) cand$instructions %||% "",
      character(1)
    )
    next_idx <- as.integer(state$next_proposal %||% 1L)
    while (next_idx <= target_proposals) {
      if (!is.null(budget) && optimizer_budget_stopped(budget)) {
        state$next_proposal <- next_idx
        report_progress()
        return(wrap_return(state$candidates, state = state, complete = FALSE))
      }
      tip <- tip_order[[next_idx]]
      proposal_prompt <- paste(
        c(
          "You are an expert prompt engineer optimizing instructions for an LLM module.",
          "",
          "Dataset summary:",
          grounded_summary,
          "",
          paste0(
            "Target module inputs: ",
            paste(get_input_names(signature), collapse = ", ")
          ),
          paste0(
            "Target module outputs: ",
            paste(
              signature_output_field_names(signature@output_type),
              collapse = ", "
            )
          ),
          "",
          "Current base instructions:",
          base,
          if (nzchar(demos_excerpt)) {
            c("", "Sample demonstrations:", demos_excerpt)
          },
          "",
          paste0("Guidance tip for candidate ", next_idx, ": ", tip),
          "",
          "Write one improved, self-contained system instruction for this module.",
          "Return ONLY the instruction text."
        ),
        collapse = "\n"
      )

      prop_res <- mipro_prompt_chat_call(
        chat = prompt_chat,
        prompt = proposal_prompt,
        temperature = init_temperature,
        budget = budget,
        unit_id = paste0("mipro:propose:", component_path, ":", next_idx)
      )
      if (identical(prop_res$status, "stopped")) {
        state$next_proposal <- next_idx
        report_progress()
        return(wrap_return(state$candidates, state = state, complete = FALSE))
      }

      proposed <- prop_res$value
      if (!is.null(proposed) && !proposed %in% seen_instructions) {
        seen_instructions <- c(seen_instructions, proposed)
        state$candidates[[length(state$candidates) + 1L]] <- list(
          id = sprintf("proposed_%02d", next_idx),
          instructions = proposed,
          params = list(
            id = sprintf("proposed_%02d", next_idx),
            tip = tip,
            source = "llm",
            dataset_summary = grounded_summary
          )
        )
      } else {
        fallback_tip <- static_tips[[
          ((next_idx - 1L) %% length(static_tips)) + 1L
        ]]
        fallback_instr <- paste(
          base,
          static_summary,
          fallback_tip,
          sep = "\n\n"
        )
        if (!fallback_instr %in% seen_instructions) {
          seen_instructions <- c(seen_instructions, fallback_instr)
          state$candidates[[length(state$candidates) + 1L]] <- list(
            id = paste0(
              "tip_",
              gsub("[^a-z]+", "_", tolower(fallback_tip))
            ),
            instructions = fallback_instr,
            params = list(
              id = fallback_tip,
              tip = fallback_tip,
              source = "static_fallback"
            )
          )
        }
      }

      next_idx <- next_idx + 1L
      state$next_proposal <- next_idx
      report_progress()
    }

    state$complete <- TRUE
    report_progress()
    return(wrap_return(state$candidates, state = state, complete = TRUE))
  }

  # Deterministic static tip candidates when LLM proposer is disabled/unavailable
  candidates <- base_candidates
  sampled_tips <- if (!is.null(seed)) {
    withr::with_seed(
      as.integer(seed),
      sample(static_tips, size = min(target_proposals, length(static_tips)))
    )
  } else {
    sample(static_tips, size = min(target_proposals, length(static_tips)))
  }

  for (tip in sampled_tips) {
    candidates[[length(candidates) + 1L]] <- list(
      id = paste0("tip_", gsub("[^a-z]+", "_", tolower(tip))),
      instructions = paste(base, static_summary, tip, sep = "\n\n"),
      params = list(id = tip, tip = tip, source = "static")
    )
  }

  wrap_return(candidates, state = NULL, complete = TRUE)
}

generate_mipro_component_instruction_candidates <- function(
  program,
  trainset,
  teleprompter,
  max_candidates,
  .llm = NULL,
  budget = NULL,
  resume_state = NULL,
  on_progress = NULL,
  return_state = FALSE
) {
  predictors <- mipro_named_predictors(program)
  if (length(predictors) == 0L) {
    cli::cli_abort(
      "MIPROv2 found no mutable Predict children in the program graph",
      class = "dsprrr_mipro_no_component_predictors"
    )
  }

  prompt_chat <- if (mipro_use_llm_proposer(teleprompter)) {
    teleprompter@prompt_model %||% .llm
  } else {
    NULL
  }

  paths <- names(predictors)
  state <- resume_state %||%
    list(
      kind = "mipro_component_instruction_gen_v1",
      by_path_states = stats::setNames(vector("list", length(paths)), paths),
      by_path_candidates = stats::setNames(vector("list", length(paths)), paths)
    )
  if (
    !is.list(state) ||
      !setequal(
        names(state),
        c("kind", "by_path_states", "by_path_candidates")
      ) ||
      !identical(state$kind, "mipro_component_instruction_gen_v1")
  ) {
    cli::cli_abort(
      "MIPRO component instruction-generation resume state is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }

  complete_all <- TRUE
  for (index in seq_along(paths)) {
    path <- paths[[index]]
    if (
      !is.null(state$by_path_candidates[[path]]) &&
        (is.null(state$by_path_states[[path]]) ||
          isTRUE(state$by_path_states[[path]]$complete))
    ) {
      next
    }
    seed <- if (is.null(teleprompter@seed)) {
      NULL
    } else {
      as.integer(teleprompter@seed + index - 1L)
    }
    predictor_demos <- predictors[[path]]$demos %||% list()
    predictor_demo_candidates <- if (
      is.list(predictor_demos) && length(predictor_demos) > 0L
    ) {
      list(list(demos = predictor_demos))
    } else {
      list()
    }
    res <- generate_mipro_instruction_candidates_for_signature(
      signature = predictors[[path]]$signature,
      summary_signature = program$signature,
      trainset = trainset,
      demo_candidates = predictor_demo_candidates,
      max_candidates = max_candidates,
      seed = seed,
      prompt_chat = prompt_chat,
      init_temperature = teleprompter@init_temperature,
      budget = budget,
      component_path = path,
      resume_state = state$by_path_states[[path]],
      on_progress = function(path_state) {
        state$by_path_states[[path]] <<- path_state
        state$by_path_candidates[[path]] <<- path_state$candidates
        if (is.function(on_progress)) {
          on_progress(state)
        }
      },
      return_state = TRUE
    )
    state$by_path_states[[path]] <- res$state
    state$by_path_candidates[[path]] <- res$candidates
    if (!isTRUE(res$complete)) {
      complete_all <- FALSE
      break
    }
  }

  by_path <- state$by_path_candidates[paths]
  candidates <- list(list(
    id = "component_instruction_candidates",
    by_path = by_path,
    params = list(
      id = "component_instruction_candidates",
      type = "predictor_components",
      paths = lapply(by_path, function(cands) {
        lapply(cands %||% list(), function(candidate) candidate$params)
      })
    )
  ))

  if (isTRUE(return_state)) {
    list(candidates = candidates, state = state, complete = complete_all)
  } else {
    candidates
  }
}

summarize_mipro_dataset <- function(trainset, signature) {
  input_names <- get_input_names(signature)
  output_col <- find_output_column(trainset, input_names)

  input_preview <- if (length(input_names) > 0) {
    paste(input_names, collapse = ", ")
  } else {
    "(none)"
  }

  output_preview <- output_col %||% "(unknown)"

  paste0(
    "Dataset summary:\n",
    "Inputs: ",
    input_preview,
    "\n",
    "Output: ",
    output_preview
  )
}

expand_mipro_candidates <- function(demo_candidates, instruction_candidates) {
  candidates <- list()
  idx <- 1L

  for (demo in demo_candidates) {
    for (inst in instruction_candidates) {
      candidates[[idx]] <- list(
        id = paste(demo$id, inst$id, sep = "__"),
        demo_id = demo$id,
        instruction_id = inst$id,
        demos = demo$demos,
        instructions = inst$instructions,
        params = list(
          demo_id = demo$id,
          instruction_id = inst$id,
          instructions = inst$instructions,
          n_demos = length(demo$demos)
        )
      )
      idx <- idx + 1L
    }
  }

  candidates
}

mipro_component_instruction_index_sets <- function(by_path) {
  candidate_counts <- lengths(by_path)
  if (length(candidate_counts) == 0L || any(candidate_counts == 0L)) {
    return(list())
  }

  # RLM has two predictors, so its complete component product remains small.
  # Bound generic graphs before materializing their Cartesian product.
  if (prod(as.double(candidate_counts)) <= 512) {
    grid <- do.call(
      expand.grid,
      c(
        unname(lapply(candidate_counts, seq_len)),
        list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
      )
    )
    names(grid) <- names(by_path)
    return(lapply(seq_len(nrow(grid)), function(index) {
      values <- as.integer(grid[index, , drop = TRUE])
      stats::setNames(values, names(by_path))
    }))
  }

  index_sets <- list(stats::setNames(
    rep.int(1L, length(by_path)),
    names(by_path)
  ))

  for (path in names(by_path)) {
    if (candidate_counts[[path]] < 2L) {
      next
    }
    for (index in seq.int(2L, candidate_counts[[path]])) {
      coordinate <- index_sets[[1L]]
      coordinate[[path]] <- index
      index_sets[[length(index_sets) + 1L]] <- coordinate
    }
  }

  max_count <- max(candidate_counts)
  if (max_count >= 2L) {
    for (index in seq.int(2L, max_count)) {
      aligned <- vapply(
        candidate_counts,
        function(count) min(index, count),
        integer(1)
      )
      index_sets[[length(index_sets) + 1L]] <- aligned
    }
  }

  keys <- vapply(index_sets, paste, character(1), collapse = ",")
  index_sets[!duplicated(keys)]
}

expand_mipro_component_candidates <- function(
  demo_candidates,
  instruction_candidates
) {
  if (
    length(instruction_candidates) != 1L ||
      is.null(instruction_candidates[[1L]]$by_path)
  ) {
    cli::cli_abort(
      "MIPRO component instruction candidates are malformed",
      class = "dsprrr_mipro_component_mismatch"
    )
  }

  by_path <- instruction_candidates[[1L]]$by_path
  index_sets <- mipro_component_instruction_index_sets(by_path)
  candidates <- list()
  candidate_index <- 1L

  for (demo in demo_candidates) {
    for (indices in index_sets) {
      selected <- Map(
        function(path, index) by_path[[path]][[index]],
        path = names(by_path),
        index = unname(indices)
      )
      names(selected) <- names(by_path)
      components <- lapply(selected, function(candidate) {
        list(instructions = candidate$instructions)
      })
      instruction_ids <- vapply(selected, `[[`, character(1), "id")
      aggregate_instruction_id <- paste(
        paste(names(instruction_ids), instruction_ids, sep = "="),
        collapse = "|"
      )
      demo_counts <- demo$params$demo_counts %||% list()

      candidates[[candidate_index]] <- list(
        id = sprintf("components_%03d", candidate_index),
        demo_id = demo$id,
        instruction_id = aggregate_instruction_id,
        components = components,
        params = list(
          demo_id = demo$id,
          instruction_ids = as.list(instruction_ids),
          instructions = lapply(selected, `[[`, "instructions"),
          n_demos = sum(unlist(demo_counts), na.rm = TRUE)
        )
      )
      candidate_index <- candidate_index + 1L
    }
  }

  candidates
}

#' Print method for MIPROv2
#' @noRd
print_miprov2 <- function(x, ...) {
  cli::cli_h3("MIPROv2 Teleprompter")
  cli::cli_text("{.field auto}: {x@auto %||% 'NULL'}")
  cli::cli_text("{.field max_bootstrapped_demos}: {x@max_bootstrapped_demos}")
  cli::cli_text("{.field max_labeled_demos}: {x@max_labeled_demos}")
  cli::cli_text("{.field seed}: {x@seed %||% 'NULL'}")
  cli::cli_text("{.field num_threads}: {x@num_threads}")
  if (!is.null(x@metric)) {
    cli::cli_text("{.field metric}: <function>")
  }
  if (!is.null(x@log_dir)) {
    cli::cli_text("{.field log_dir}: {x@log_dir}")
  }
  invisible(x)
}
