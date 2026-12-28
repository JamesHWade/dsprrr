# SIMBA Teleprompter
#
# Stochastic introspective mini-batch ascent, adapted to dsprrr.

#' SIMBA: stochastic introspective mini-batch ascent
#'
#' @include teleprompter.R optimizer-core.R optimizer-logging.R
#'
#' @description
#' `SIMBA()` finds the training rows the program struggles with, turns them
#' into an instruction rule and demonstrations, and keeps the change when the
#' program's score improves. Each step works on a random mini-batch, which is
#' where the name (stochastic introspective mini-batch ascent) comes from.
#'
#' @details
#' Works on single modules as well as composite programs (pipelines, parallel
#' modules, wrappers, ensembles, and custom [module_graph()] composites),
#' updating unfrozen parameter modules across the graph while respecting
#' [freeze_modules()].
#'
#' The program is first scored on `valset` (or `trainset`). Each of up to
#' `max_steps` steps then:
#'
#' 1. Samples `bsize` rows of `trainset` and runs the current program on them
#'    `num_candidates` times.
#' 2. Rates each row's difficulty as one minus its mean score plus the share
#'    of runs that disagree with the most common output, and takes the
#'    hardest rows (at most `max_demos`).
#' 3. Asks `prompt_model` for a rule based on those rows and appends it to the
#'    instructions. Without `prompt_model`, the rule is the first hard row
#'    written out, as in `SIMBA rule: question: ..., expected: ...`.
#' 4. Adds the hard rows as demonstrations, keeping the latest `max_demos`.
#' 5. Scores the changed program and keeps it only if the score improves.
#'
#' The search continues for up to `patience` consecutive steps that do not
#' improve the score, resetting the count after an improvement. With
#' `patience = 1L`, it stops at the first non-improving step.
#'
#' Each mini-batch run has its own cache entry, keyed by step and sample.
#' Repeating the same search can reuse those entries. To draw new samples
#' across searches, use [clear_cache()] first.
#'
#' Fine-grained deterministic checkpoint resume is supported via
#' `optimizer_control(checkpoint_path = ..., resume = TRUE)`. Checkpoints
#' persist baseline rows, step/minibatch/variability candidate cursors,
#' partial row evaluations, hard examples, generated rules and demos, patience
#' state, best program, lineage, and RNG state. A partially scored candidate
#' appears in `optimization_result()$trials` with `complete = FALSE`. Resuming
#' updates the same trial. Only completed candidates can replace the baseline.
#'
#' Resume with the same task and prompt Chats, including their settings,
#' system prompts, and initial conversation. If SIMBA cannot inspect a Chat
#' reliably, register it in `checkpoint_registry`. Use a new registry ID
#' whenever the registered Chat's behavior or starting context changes.
#'
#' ## Differences from DSPy's SIMBA
#'
#' This is an adapted implementation. It mines hard examples and asks a model
#' for improvement rules, but it does not reproduce every detail of DSPy's
#' SIMBA, such as introspection over trajectories of several candidate
#' programs. Expect similar behavior, not identical results.
#'
#' @param metric A metric function (required), such as
#'   `metric_exact_match(field = "answer")`. Its `field` also names the column
#'   that supplies the demonstrations' outputs.
#' @param metric_threshold Accepted for consistency with the other optimizers
#'   (see [Teleprompter()]). SIMBA prints it but does not use it.
#' @param max_errors Integer; stop after this many consecutive failed
#'   evaluations when [compile()] gets no `control` (default `5L`).
#' @param bsize Integer mini-batch size (default `32L`, capped at the number
#'   of training rows).
#' @param num_candidates Integer number of runs per mini-batch (default `6L`).
#' @param max_steps Integer maximum number of steps (default `8L`).
#' @param max_demos Integer maximum number of demonstrations kept, and of hard
#'   rows taken per step (default `4L`).
#' @param prompt_model Optional ellmer Chat that writes the rules. SIMBA calls
#'   its `$chat()` method directly, so its conversation history grows during
#'   the run. `NULL` (the default) uses the fixed rule described in Details.
#' @param seed Seed for the mini-batch samples (default `0L`), or `NULL`.
#' @param log_dir Directory for a [TrialLog] with one trial per kept step, or
#'   `NULL` (the default).
#' @param variability_temperature Optional sampling temperature for the
#'   repeated mini-batch runs. The default `NULL` keeps the model's settings.
#'   Baseline and candidate scoring always use the original settings.
#' @param patience Number of consecutive non-improving steps allowed
#'   before stopping (default `3L`).
#'
#' @return A `SIMBA` object to pass to [compile()].
#' @family teleprompters
#' @export
#'
#' @examples
#' tp <- SIMBA(
#'   metric = metric_exact_match(field = "answer"),
#'   bsize = 8L,
#'   num_candidates = 4L,
#'   max_steps = 4L,
#'   max_demos = 2L
#' )
#' tp
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   qa <- module(signature("question -> answer"))
#'   trainset <- data.frame(
#'     question = c("Capital of France?", "Capital of Peru?", "Capital of Chad?"),
#'     answer = c("Paris", "Lima", "N'Djamena")
#'   )
#'   tp <- SIMBA(
#'     metric = metric_exact_match(field = "answer"),
#'     bsize = 8L,
#'     prompt_model = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   compiled <- compile(
#'     qa,
#'     tp,
#'     trainset,
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   optimization_result(compiled)$extensions$simba$rules
#' }
#' }
SIMBA <- S7::new_class(
  "SIMBA",
  parent = Teleprompter,
  properties = list(
    bsize = prop_scalar_int("bsize", default = 32L, min = 1L),
    num_candidates = prop_scalar_int("num_candidates", default = 6L, min = 1L),
    max_steps = prop_scalar_int("max_steps", default = 8L, min = 1L),
    max_demos = prop_scalar_int("max_demos", default = 4L, min = 0L),
    prompt_model = prop_optional_chat("prompt_model"),
    seed = prop_optional_seed(default = 0L),
    log_dir = prop_optional_log_dir(),
    patience = prop_scalar_int(
      "patience",
      default = 3L,
      min = 1L,
      message = "patience must be a positive integer"
    ),
    variability_temperature = prop_optional_temperature(
      "variability_temperature"
    )
  )
)

#' Compile method for SIMBA
#' @noRd
compile_simba <- function(
  teleprompter,
  program,
  trainset,
  valset = NULL,
  .llm = NULL,
  control = NULL,
  ...
) {
  if (!inherits(program, "Module")) {
    cli::cli_abort("SIMBA currently only supports Module objects")
  }

  if (!is.data.frame(trainset)) {
    cli::cli_abort("{.arg trainset} must be a data frame")
  }

  if (nrow(trainset) == 0) {
    cli::cli_warn("Empty trainset provided, returning unmodified program")
    return(program)
  }

  if (is.null(teleprompter@metric)) {
    cli::cli_abort("SIMBA requires a metric function")
  }

  instruction_targets <- graph_instruction_targets(
    program,
    boundaries = "respect"
  )
  demo_targets <- graph_demo_targets(program, boundaries = "respect")
  target_paths <- unique(c(names(instruction_targets), names(demo_targets)))

  if (length(target_paths) == 0L) {
    all_targets <- graph_optimizer_parameters(program, boundaries = "cross")
    if (length(all_targets) > 0L) {
      cli::cli_warn(
        "All tunable modules in the program graph are frozen or protected; returning unmodified copy"
      )
      unchanged <- copy_module(program)
      record_optimization_result(
        unchanged,
        optimizer = "SIMBA",
        status = "completed",
        baseline_score = NA_real_,
        best_score = NA_real_,
        best_trial = NULL,
        best_params = list(rules_added = 0L, demos_added = 0L),
        trials = tibble::tibble(),
        stop_reason = "no_mutable_parameters",
        extensions = list(
          steps = teleprompter@max_steps,
          patience = teleprompter@patience,
          target_paths = character(),
          rules = character(),
          demos = list()
        )
      )
      return(unchanged)
    }
    cli::cli_abort(
      "SIMBA requires at least one mutable module in the program graph",
      class = "dsprrr_optimizer_ineligible_error"
    )
  }

  is_single_root <- length(target_paths) == 1L && identical(target_paths, "$")

  control <- optimizer_control_for_teleprompter(
    teleprompter,
    control = control
  )
  if (optimizer_checkpoint_enabled(control)) {
    return(compile_simba_checkpointed(
      teleprompter = teleprompter,
      program = program,
      trainset = trainset,
      valset = valset,
      instruction_targets = instruction_targets,
      demo_targets = demo_targets,
      target_paths = target_paths,
      is_single_root = is_single_root,
      .llm = .llm,
      control = control,
      ...
    ))
  }
  budget <- new_optimizer_budget(control)

  trial_log <- teleprompter_init_trial_log(control, "SIMBA")

  # Save and restore RNG state to avoid side effects
  if (!is.null(teleprompter@seed) && !is.na(teleprompter@seed)) {
    withr::local_seed(as.integer(teleprompter@seed))
  }

  input_names <- get_input_names(program$signature)
  # First try to get field from metric, then fall back to auto-detection
  output_col <- get_metric_field(teleprompter@metric) %||%
    find_output_column(trainset, input_names)

  if (is.null(output_col)) {
    cli::cli_warn(
      c(
        "No output column found in trainset",
        "i" = "Metric will receive NULL as expected value for all examples"
      ),
      class = "dsprrr_missing_output_column"
    )
  }

  eval_dataset <- valset %||% trainset
  best_program <- copy_module(program)
  best_eval <- optimizer_eval_candidate(
    best_program,
    eval_dataset,
    metric = teleprompter@metric,
    .llm = .llm,
    control = control,
    budget = budget,
    stage = "simba_baseline",
    unit_id = "simba:baseline",
    ...
  )
  best_score <- best_eval@mean_score
  best_complete <- optimizer_budget_unit_completed(budget, "simba:baseline")
  trial_records <- list(tibble::tibble(
    trial_id = 1L,
    step = 0L,
    module_path = if (is_single_root) "$" else NA_character_,
    score = best_score,
    complete = best_complete,
    rule = NA_character_,
    demos_added = 0L
  ))

  rules <- character()
  added_demos <- list()
  no_improvement <- 0L
  steps_completed <- 0L

  for (step in seq_len(teleprompter@max_steps)) {
    if (optimizer_budget_stopped(budget)) {
      break
    }
    minibatch <- sample_dataset(
      trainset,
      n = min(teleprompter@bsize, nrow(trainset)),
      seed = if (!is.null(teleprompter@seed)) {
        teleprompter@seed + step
      } else {
        NULL
      }
    )

    variability <- simba_variability(
      best_program,
      minibatch,
      output_col = output_col,
      metric = teleprompter@metric,
      num_candidates = teleprompter@num_candidates,
      .llm = .llm,
      control = control,
      budget = budget,
      stage = paste0("simba_variability_", step),
      unit_prefix = paste0("simba:step:", step, ":variability"),
      temperature = teleprompter@variability_temperature
    )

    hard_examples <- select_simba_hard_examples(
      minibatch,
      variability,
      max_examples = max(1L, min(teleprompter@max_demos, nrow(minibatch)))
    )

    if (nrow(hard_examples) == 0) {
      cli::cli_warn("No hard examples identified; stopping early")
      break
    }

    rule_text <- generate_simba_rule(
      teleprompter@prompt_model,
      hard_examples,
      input_names = input_names,
      output_col = output_col,
      budget = budget,
      unit_id = paste0("simba:step:", step, ":rule")
    )

    step_best_program <- NULL
    step_best_score <- if (best_complete) best_score else NA_real_
    step_best_complete <- FALSE
    step_best_eval <- NULL
    step_best_demos <- list()
    step_any_change <- FALSE
    step_stopped_incomplete <- FALSE

    for (path in target_paths) {
      if (optimizer_budget_stopped(budget)) {
        step_stopped_incomplete <- TRUE
        break
      }

      candidate <- copy_module(best_program)
      target_mod <- graph_target_module(candidate, path)
      path_rule_applied <- FALSE

      if (
        path %in%
          names(instruction_targets) &&
          !is.null(rule_text) &&
          nzchar(rule_text)
      ) {
        existing_instr <- target_mod$signature@instructions
        updated_instr <- if (nzchar(existing_instr)) {
          paste(existing_instr, rule_text, sep = "\n\n")
        } else {
          rule_text
        }
        graph_set_module_instructions(target_mod, updated_instr)
        path_rule_applied <- TRUE
      }

      new_demos <- list()
      if (
        path %in%
          names(demo_targets) &&
          !is.null(output_col) &&
          teleprompter@max_demos > 0
      ) {
        demo_match <- if (is_single_root) {
          list(matched = TRUE, output_col = output_col)
        } else {
          graph_signature_matches_trainset(
            target_mod$signature,
            hard_examples,
            root_signature = program$signature,
            output_col = output_col
          )
        }
        if (isTRUE(demo_match$matched)) {
          new_demos <- format_trainset_as_demos(
            hard_examples,
            target_mod$signature,
            output_col = demo_match$output_col
          )
          for (i in seq_along(new_demos)) {
            new_demos[[i]]$source <- "simba"
            new_demos[[i]]$step <- step
          }
          target_mod$demos <- apply_simba_demos(
            target_mod$demos,
            new_demos,
            teleprompter@max_demos
          )
        }
      }

      if (!path_rule_applied && length(new_demos) == 0L) {
        next
      }
      step_any_change <- TRUE
      if (!is_single_root) {
        module_graph_refresh_all(candidate)
      }

      candidate_unit_id <- if (is_single_root) {
        paste0("simba:step:", step, ":candidate")
      } else {
        paste0("simba:step:", step, ":path:", path, ":candidate")
      }
      eval_result <- optimizer_eval_candidate(
        candidate,
        eval_dataset,
        metric = teleprompter@metric,
        .llm = .llm,
        control = control,
        budget = budget,
        stage = "simba_candidate",
        unit_id = candidate_unit_id,
        ...
      )
      score <- eval_result@mean_score
      candidate_complete <- optimizer_budget_unit_completed(
        budget,
        candidate_unit_id
      )
      trial_records[[length(trial_records) + 1L]] <- tibble::tibble(
        trial_id = length(trial_records) + 1L,
        step = step,
        module_path = path,
        score = score,
        complete = candidate_complete,
        rule = if (path_rule_applied) rule_text else NA_character_,
        demos_added = length(new_demos)
      )

      if (!candidate_complete) {
        step_stopped_incomplete <- TRUE
        break
      }

      if (
        !is.na(score) &&
          (!step_best_complete ||
            is.na(step_best_score) ||
            score > step_best_score)
      ) {
        step_best_program <- candidate
        step_best_score <- score
        step_best_complete <- TRUE
        step_best_eval <- eval_result
        step_best_demos <- new_demos
      }
    }

    if (!step_any_change) {
      cli::cli_warn("No rule or demos generated; stopping early")
      break
    }

    if (step_stopped_incomplete && !step_best_complete) {
      break
    }

    if (!step_stopped_incomplete) {
      steps_completed <- step
    }
    improved <- step_best_complete &&
      !is.na(step_best_score) &&
      (!best_complete || is.na(best_score) || step_best_score > best_score)
    if (!improved) {
      no_improvement <- no_improvement + 1L
      if (no_improvement >= teleprompter@patience) {
        cli::cli_alert_info(
          "No improvement for {no_improvement} step{?s}. Stopping early."
        )
        break
      }
      next
    }

    no_improvement <- 0L
    best_program <- step_best_program
    best_score <- step_best_score
    best_complete <- TRUE
    if (!is.null(rule_text) && nzchar(rule_text)) {
      rules <- c(rules, rule_text)
    }
    if (length(step_best_demos) > 0) {
      added_demos <- c(added_demos, step_best_demos)
    }

    if (!is.null(trial_log)) {
      trial <- create_trial(
        optimizer_name = "SIMBA",
        params = list(
          step = step,
          bsize = teleprompter@bsize,
          num_candidates = teleprompter@num_candidates,
          hard_examples = nrow(hard_examples),
          rule = rule_text,
          demos_added = length(step_best_demos)
        )
      )
      trial <- complete_trial(
        trial,
        step_best_eval,
        compiled_artifact_ref = NULL
      )
      trial_log$add_trial(trial)
    }
  }

  simba_finalize_result(
    best_program,
    teleprompter,
    target_paths,
    budget,
    trials = purrr::list_rbind(trial_records),
    baseline_score = best_eval@mean_score,
    best = list(
      score = best_score,
      complete = best_complete,
      rules = rules,
      added_demos = added_demos
    ),
    steps_completed = steps_completed,
    complete = !optimizer_budget_stopped(budget),
    checkpointed = FALSE
  )
}

simba_finalize_result <- function(
  best_program,
  teleprompter,
  target_paths,
  budget,
  trials,
  baseline_score,
  best,
  steps_completed,
  complete,
  checkpointed
) {
  budget_summary <- optimizer_budget_summary(budget)
  best_trial <- simba_selected_trial(trials, best$score, best$complete)
  record_optimization_result(
    best_program,
    optimizer = "SIMBA",
    status = if (complete) "completed" else "partial",
    baseline_score = baseline_score,
    best_score = best$score,
    best_trial = best_trial,
    best_params = list(
      rules_added = length(best$rules),
      demos_added = length(best$added_demos)
    ),
    trials = trials,
    lineage = list(steps_completed = as.integer(steps_completed)),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = list(
      steps = teleprompter@max_steps,
      patience = teleprompter@patience,
      target_paths = target_paths,
      best_complete = best$complete,
      resume_supported = checkpointed,
      rules = best$rules,
      demos = best$added_demos
    )
  )
  best_program
}

simba_variability <- function(
  program,
  minibatch,
  output_col,
  metric,
  num_candidates,
  .llm = NULL,
  control = NULL,
  budget = NULL,
  stage = "simba_variability",
  unit_prefix = "simba:variability",
  temperature = NULL
) {
  if (!is.null(temperature)) {
    program <- copy_module(program)
    for (node in named_modules(
      program,
      include_root = TRUE,
      boundaries = "cross"
    )) {
      params <- node$config$params %||% list()
      params$temperature <- temperature
      node$config$params <- params
    }
  }
  outputs <- vector("list", num_candidates)
  score_outputs <- vector("list", num_candidates)
  successful_runs <- 0L

  for (i in seq_len(num_candidates)) {
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      break
    }
    unit_id <- paste0(unit_prefix, ":", i)
    results <- tryCatch(
      with_rollout_scope(
        unit_id,
        optimizer_eval_candidate(
          program,
          minibatch,
          metric = metric,
          .llm = .llm,
          control = control,
          budget = budget,
          stage = stage,
          unit_id = unit_id
        )
      ),
      error = function(e) {
        cli::cli_warn(
          c(
            "SIMBA candidate run {i}/{num_candidates} failed",
            "x" = "{conditionMessage(e)}",
            "i" = "Continuing with remaining candidates"
          ),
          class = "dsprrr_simba_candidate_warning"
        )
        NULL
      }
    )

    if (!is.null(results) && results@n_evaluated > 0L) {
      predictions_i <- rep(list(NA), nrow(minibatch))
      scores_i <- rep(NA_real_, nrow(minibatch))
      row_ids <- results@examples$row_id
      predictions_i[row_ids] <- results@examples$predicted
      scores_i[row_ids] <- results@examples$score
      outputs[[i]] <- predictions_i
      score_outputs[[i]] <- scores_i
      successful_runs <- successful_runs + 1L
    }
  }

  # Check if we have enough successful candidates
  if (successful_runs == 0L) {
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      return(tibble::tibble(
        row_id = integer(),
        variability = numeric(),
        mean_score = numeric(),
        difficulty = numeric()
      ))
    }
    cli::cli_abort(
      c(
        "All {num_candidates} SIMBA candidate runs failed",
        "i" = "Check LLM configuration and network connectivity"
      ),
      class = "dsprrr_simba_all_candidates_failed"
    )
  }

  # Filter out NULL outputs from failed runs
  valid_outputs <- purrr::compact(outputs)
  valid_scores <- purrr::compact(score_outputs)

  simba_variability_from_outputs(
    minibatch,
    valid_outputs,
    valid_scores,
    output_col
  )
}

simba_selected_trial <- function(trials, score, complete) {
  if (!nrow(trials)) {
    return(NULL)
  }
  if (!isTRUE(complete)) {
    return(1L)
  }
  # Ties retain the first accepted program.
  matches <- which(trials$complete & trials$score == score)
  if (length(matches)) matches[[1L]] else NULL
}

select_simba_hard_examples <- function(minibatch, variability, max_examples) {
  if (nrow(variability) == 0) {
    return(minibatch[0, , drop = FALSE])
  }

  ordered <- order(variability$difficulty, decreasing = TRUE)
  ordered <- ordered[seq_len(min(max_examples, length(ordered)))]
  minibatch[variability$row_id[ordered], , drop = FALSE]
}

simba_build_rule_prompt <- function(hard_examples, input_names, output_col) {
  example_lines <- vector("character", nrow(hard_examples))
  for (i in seq_len(nrow(hard_examples))) {
    row <- hard_examples[i, , drop = FALSE]
    inputs <- vapply(
      input_names,
      function(name) {
        if (name %in% names(row)) {
          paste0(name, ": ", row[[name]])
        } else {
          ""
        }
      },
      character(1)
    )
    inputs <- inputs[nzchar(inputs)]
    expected <- if (!is.null(output_col) && output_col %in% names(row)) {
      paste0("expected: ", row[[output_col]])
    } else {
      "expected: (unknown)"
    }
    example_lines[i] <- paste(c(inputs, expected), collapse = ", ")
  }

  prompt <- paste(
    "You are optimizing an LLM program.",
    "Given these hard examples, provide a concise instruction rule to improve performance.",
    "Return only the rule text.",
    paste(example_lines, collapse = "\n"),
    sep = "\n\n"
  )
  list(prompt = prompt, example_lines = example_lines)
}

generate_simba_rule <- function(
  prompt_model,
  hard_examples,
  input_names,
  output_col,
  budget = NULL,
  unit_id = "simba:rule"
) {
  if (nrow(hard_examples) == 0) {
    return(NULL)
  }

  built <- simba_build_rule_prompt(hard_examples, input_names, output_col)
  prompt <- built$prompt
  example_lines <- built$example_lines

  rule <- NULL

  if (!is.null(budget) && !is.null(prompt_model)) {
    request <- optimizer_budgeted_provider_call(
      budget = budget,
      model = prompt_model,
      stage = "simba_rule",
      unit_id = unit_id,
      call = function() {
        generate_simba_rule(
          prompt_model,
          hard_examples,
          input_names,
          output_col,
          budget = NULL
        )
      },
      success = function(value, condition) {
        is.null(condition) && is.character(value) && nzchar(value)
      }
    )
    return(request$value)
  }

  if (!is.null(prompt_model)) {
    rule <- tryCatch(
      prompt_model$chat(prompt),
      error = function(e) {
        cli::cli_warn(
          c(
            "SIMBA prompt_model Chat$chat() call failed",
            "x" = conditionMessage(e),
            "i" = "Falling back to example-based rule"
          ),
          class = "dsprrr_simba_rule_warning"
        )
        NULL
      }
    )
  }

  if (is.null(rule) || !nzchar(rule)) {
    rule <- paste(
      "SIMBA rule:",
      example_lines[1]
    )
    if (!is.null(prompt_model)) {
      cli::cli_alert_info(
        "Using example-based rule (prompt_model returned empty)"
      )
    }
  }

  as.character(rule)
}

apply_simba_demos <- function(existing_demos, new_demos, max_demos) {
  combined <- c(existing_demos, new_demos)
  if (length(combined) > max_demos) {
    combined <- utils::tail(combined, max_demos)
  }
  combined
}

normalize_simba_output <- function(output) {
  if (is.null(output)) {
    return(NA_character_)
  }
  if (is.list(output) && !is.data.frame(output)) {
    return(tryCatch(
      jsonlite::toJSON(output, auto_unbox = TRUE, null = "null"),
      error = function(e) {
        cli::cli_warn(
          c(
            "Could not serialize SIMBA output to JSON",
            "x" = conditionMessage(e),
            "i" = "Using fallback string representation"
          ),
          class = "dsprrr_simba_serialize_warning"
        )
        paste0("<non-serializable: ", class(output)[1], ">")
      }
    ))
  }
  tryCatch(
    as.character(output),
    error = function(e) {
      cli::cli_warn(
        c(
          "Could not convert SIMBA output to character",
          "x" = conditionMessage(e)
        ),
        class = "dsprrr_simba_convert_warning"
      )
      paste0("<unconvertible: ", class(output)[1], ">")
    }
  )
}

simba_checkpoint_project_rows <- function(records) {
  lapply(seq_along(records), function(index) {
    record <- records[[index]]
    if (!is.list(record) || is.null(record$row_index)) {
      cli::cli_abort(
        "SIMBA evaluation returned a malformed checkpoint row",
        class = "dsprrr_optimizer_checkpoint_malformed"
      )
    }
    sanitized_pred <- tryCatch(
      optimizer_checkpoint_sanitize(
        record$predicted,
        paste0("progress.evaluation_rows[[", index, "]].predicted")
      ),
      error = function(e) NA_character_
    )
    record["predicted"] <- list(sanitized_pred)
    record$program_trace <- NULL
    record
  })
}

simba_sample_indices <- function(total_rows, n, seed = NULL) {
  if (total_rows <= 0L) {
    return(integer())
  }
  if (is.null(n) || n >= total_rows) {
    return(seq_len(total_rows))
  }
  if (!is.null(seed)) {
    withr::local_seed(as.integer(seed))
  }
  as.integer(sample(total_rows, size = min(as.integer(n), total_rows)))
}

simba_variability_from_outputs <- function(
  minibatch,
  valid_outputs,
  valid_scores,
  output_col
) {
  successful_runs <- length(valid_outputs)
  if (successful_runs == 0L || nrow(minibatch) == 0L) {
    return(tibble::tibble(
      row_id = integer(),
      variability = numeric(),
      mean_score = numeric(),
      difficulty = numeric()
    ))
  }
  variability <- vector("list", nrow(minibatch))
  for (i in seq_len(nrow(minibatch))) {
    predictions <- lapply(valid_outputs, function(x) x[[i]])
    normalized <- vapply(predictions, normalize_simba_output, character(1))
    variation <- if (successful_runs > 1L) {
      freqs <- table(normalized)
      1 - max(freqs) / successful_runs
    } else {
      0
    }
    mean_score <- NA_real_
    if (!is.null(output_col)) {
      scores <- vapply(valid_scores, function(x) x[[i]], numeric(1))
      mean_score <- if (all(is.na(scores))) {
        NA_real_
      } else {
        mean(scores, na.rm = TRUE)
      }
    }
    difficulty <- if (is.na(mean_score)) {
      variation
    } else {
      (1 - mean_score) + variation
    }
    variability[[i]] <- tibble::tibble(
      row_id = as.integer(i),
      variability = as.numeric(variation),
      mean_score = as.numeric(mean_score),
      difficulty = as.numeric(difficulty)
    )
  }
  purrr::list_rbind(variability)
}

simba_apply_state_to_program <- function(
  program,
  instructions_by_path,
  demos_by_path,
  is_single_root
) {
  out <- copy_module(program)
  for (path in names(instructions_by_path)) {
    target <- graph_target_module(out, path)
    graph_set_module_instructions(target, instructions_by_path[[path]])
  }
  for (path in names(demos_by_path)) {
    target <- graph_target_module(out, path)
    target$demos <- demos_by_path[[path]]
  }
  if (!is_single_root) {
    module_graph_refresh_all(out)
  }
  out
}

simba_checkpoint_initial_state <- function(
  init_instructions_by_path,
  init_demos_by_path
) {
  list(
    kind = "simba_v1",
    phase = "baseline",
    baseline = list(
      partial_rows = list(),
      score = NA_real_,
      complete = FALSE
    ),
    best_instructions_by_path = init_instructions_by_path,
    best_demos_by_path = init_demos_by_path,
    best_score = NA_real_,
    best_complete = FALSE,
    step = 1L,
    steps_completed = 0L,
    no_improvement = 0L,
    step_stage = "minibatch",
    minibatch_indices = NULL,
    var_cursor = list(
      next_candidate = 1L,
      active_rows = list(),
      completed_outputs = list(),
      completed_scores = list(),
      successful_runs = 0L
    ),
    hard_row_indices = integer(),
    rule_text = NULL,
    rule_generated = FALSE,
    rule_history = list(),
    path_index = 1L,
    active_eval_rows = list(),
    step_best_path = NULL,
    step_best_score = NA_real_,
    step_best_complete = FALSE,
    step_best_instructions = NULL,
    step_best_demos_full = NULL,
    step_best_new_demos = list(),
    step_best_eval_summary = NULL,
    step_any_change = FALSE,
    rules = character(),
    added_demos = list(),
    trial_records = list(),
    termination = NULL
  )
}

simba_eval_summary_from_result <- function(eval_result) {
  list(
    mean_score = as.numeric(eval_result@mean_score),
    std_error = if (is.null(eval_result@std_error)) {
      NA_real_
    } else {
      as.numeric(eval_result@std_error)
    },
    n_evaluated = as.integer(eval_result@n_evaluated),
    n_errors = as.integer(eval_result@n_errors),
    input_tokens = as.integer(eval_result@input_tokens),
    output_tokens = as.integer(eval_result@output_tokens),
    total_tokens = as.integer(eval_result@total_tokens),
    total_cost = as.numeric(eval_result@total_cost),
    provider_calls = as.integer(eval_result@provider_calls),
    metric_calls = as.integer(eval_result@metric_calls),
    provider_usage_unknown = isTRUE(eval_result@provider_usage_unknown),
    tokens_unknown = isTRUE(eval_result@token_usage_unknown),
    total_latency_ms = as.numeric(eval_result@total_latency_ms)
  )
}

simba_eval_result_from_summary <- function(
  summary,
  fallback_score = NA_real_
) {
  if (!is.list(summary)) {
    return(EvalResult(mean_score = fallback_score))
  }
  EvalResult(
    mean_score = as.numeric(summary$mean_score %||% fallback_score),
    std_error = as.numeric(summary$std_error %||% NA_real_),
    n_evaluated = as.integer(summary$n_evaluated %||% 0L),
    n_errors = as.integer(summary$n_errors %||% 0L),
    input_tokens = as.integer(summary$input_tokens %||% 0L),
    output_tokens = as.integer(summary$output_tokens %||% 0L),
    total_tokens = as.integer(summary$total_tokens %||% 0L),
    total_cost = as.numeric(summary$total_cost %||% 0),
    provider_calls = as.integer(summary$provider_calls %||% 0L),
    metric_calls = as.integer(summary$metric_calls %||% 0L),
    provider_usage_unknown = isTRUE(summary$provider_usage_unknown),
    token_usage_unknown = isTRUE(summary$tokens_unknown),
    total_latency_ms = as.numeric(summary$total_latency_ms %||% 0)
  )
}

simba_build_checkpoint_result_program <- function(
  program,
  teleprompter,
  state,
  budget,
  target_paths,
  is_single_root,
  eff_best
) {
  best_program <- simba_apply_state_to_program(
    program,
    eff_best$instructions_by_path,
    eff_best$demos_by_path,
    is_single_root
  )
  simba_finalize_result(
    best_program,
    teleprompter,
    target_paths,
    budget,
    trials = simba_trial_records_tibble(state$trial_records),
    baseline_score = state$baseline$score,
    best = eff_best,
    steps_completed = state$steps_completed,
    complete = identical(state$phase, "complete"),
    checkpointed = TRUE
  )
}

simba_validate_checkpoint_state <- function(
  state,
  instruction_paths,
  demo_paths
) {
  expected_fields <- c(
    "kind",
    "phase",
    "baseline",
    "best_instructions_by_path",
    "best_demos_by_path",
    "best_score",
    "best_complete",
    "step",
    "steps_completed",
    "no_improvement",
    "step_stage",
    "minibatch_indices",
    "var_cursor",
    "hard_row_indices",
    "rule_text",
    "rule_generated",
    "rule_history",
    "path_index",
    "active_eval_rows",
    "step_best_path",
    "step_best_score",
    "step_best_complete",
    "step_best_instructions",
    "step_best_demos_full",
    "step_best_new_demos",
    "step_best_eval_summary",
    "step_any_change",
    "rules",
    "added_demos",
    "trial_records",
    "termination"
  )
  instr_names <- names(state$best_instructions_by_path) %||% character()
  demo_names <- names(state$best_demos_by_path) %||% character()
  if (
    !is.list(state) ||
      !identical(names(state), expected_fields) ||
      !identical(state$kind, "simba_v1") ||
      !state$phase %in% c("baseline", "search", "complete") ||
      !identical(instr_names, instruction_paths) ||
      !identical(demo_names, demo_paths)
  ) {
    cli::cli_abort(
      "SIMBA checkpoint search state is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  invisible(state)
}

simba_trial_records_tibble <- function(records) {
  if (length(records) == 0L) {
    return(tibble::tibble(
      trial_id = integer(),
      step = integer(),
      module_path = character(),
      score = numeric(),
      complete = logical(),
      rule = character(),
      demos_added = integer()
    ))
  }
  tibble::tibble(
    trial_id = vapply(records, function(x) as.integer(x$trial_id), integer(1)),
    step = vapply(records, function(x) as.integer(x$step), integer(1)),
    module_path = vapply(
      records,
      function(x) as.character(x$module_path %||% NA_character_),
      character(1)
    ),
    score = vapply(records, function(x) as.numeric(x$score), numeric(1)),
    complete = vapply(records, function(x) isTRUE(x$complete), logical(1)),
    rule = vapply(
      records,
      function(x) as.character(x$rule %||% NA_character_),
      character(1)
    ),
    demos_added = vapply(
      records,
      function(x) as.integer(x$demos_added %||% 0L),
      integer(1)
    )
  )
}

simba_checkpoint_chat_identity <- function(chat, registry, path) {
  if (!is.null(artifact_registry_find(chat, registry))) {
    return(optimizer_checkpoint_runtime_identity(chat, registry, path))
  }
  fingerprint <- tryCatch(
    cache_chat_fingerprint(chat),
    error = function(e) {
      cli::cli_abort(
        c(
          "Cannot identify the Chat at {.field {path}} for SIMBA checkpointing",
          "i" = "Register it in {.arg checkpoint_registry} with a stable ID."
        ),
        class = "dsprrr_optimizer_checkpoint_fingerprint_error",
        parent = e
      )
    }
  )
  list(
    kind = "ellmer_chat_v1",
    request_sha256 = optimizer_checkpoint_hash(fingerprint)
  )
}

compile_simba_checkpointed <- function(
  teleprompter,
  program,
  trainset,
  valset,
  instruction_targets,
  demo_targets,
  target_paths,
  is_single_root,
  .llm = NULL,
  control,
  ...
) {
  outer_rng <- optimizer_checkpoint_capture_rng()
  on.exit(optimizer_checkpoint_restore_rng(outer_rng), add = TRUE)

  runtime_registry <- artifact_validate_registry(control@checkpoint_registry)
  task_runtime <- optimizer_checkpoint_effective_runtime_identity(
    program,
    .llm = .llm,
    registry = runtime_registry,
    path = "task_runtime",
    identify = simba_checkpoint_chat_identity
  )
  prompt_runtime <- if (!is.null(teleprompter@prompt_model)) {
    simba_checkpoint_chat_identity(
      teleprompter@prompt_model,
      registry = runtime_registry,
      path = "prompt_model"
    )
  } else {
    NULL
  }

  instruction_paths <- names(instruction_targets) %||% character()
  demo_paths <- names(demo_targets) %||% character()

  init_instructions_by_path <- stats::setNames(
    vapply(
      instruction_paths,
      function(path) instruction_targets[[path]]$signature@instructions,
      character(1)
    ),
    instruction_paths
  )
  init_demos_by_path <- stats::setNames(
    lapply(demo_paths, function(path) demo_targets[[path]]$demos %||% list()),
    demo_paths
  )

  eval_options <- list(...)
  if (length(eval_options) > 0L) {
    opt_names <- names(eval_options)
    if (is.null(opt_names) || !all(nzchar(opt_names))) {
      cli::cli_abort(
        "All extra evaluation options passed through {.arg ...} to checkpointed SIMBA must be named",
        class = "dsprrr_optimizer_checkpoint_unsupported"
      )
    }
    eval_options <- eval_options[order(opt_names)]
  }

  config <- list(
    schema_version = 1L,
    bsize = as.integer(teleprompter@bsize),
    num_candidates = as.integer(teleprompter@num_candidates),
    max_steps = as.integer(teleprompter@max_steps),
    max_demos = as.integer(teleprompter@max_demos),
    patience = as.integer(teleprompter@patience),
    variability_temperature = teleprompter@variability_temperature,
    seed = teleprompter@seed,
    target_paths = target_paths,
    task_runtime = task_runtime,
    prompt_runtime = prompt_runtime,
    eval_options = eval_options
  )

  initial_state <- simba_checkpoint_initial_state(
    init_instructions_by_path,
    init_demos_by_path
  )
  checkpoint_context <- optimizer_checkpoint_begin(
    optimizer_name = "SIMBA",
    optimizer_version = 1L,
    program = program,
    data = list(trainset = trainset, valset = valset),
    metric = teleprompter@metric,
    config = config,
    control = control,
    initial_state = initial_state,
    initial_phase = "baseline"
  )
  if (identical(checkpoint_context$phase, "complete")) {
    completed_state <- checkpoint_context$search_state
    simba_validate_checkpoint_state(
      completed_state,
      instruction_paths,
      demo_paths
    )
    return(simba_build_checkpoint_result_program(
      program = program,
      teleprompter = teleprompter,
      state = completed_state,
      budget = checkpoint_context$budget,
      target_paths = target_paths,
      is_single_root = is_single_root,
      eff_best = list(
        instructions_by_path = completed_state$best_instructions_by_path,
        demos_by_path = completed_state$best_demos_by_path,
        score = completed_state$best_score,
        complete = isTRUE(completed_state$best_complete),
        rules = completed_state$rules,
        added_demos = completed_state$added_demos
      )
    ))
  }

  state <- checkpoint_context$search_state
  simba_validate_checkpoint_state(state, instruction_paths, demo_paths)
  budget <- checkpoint_context$budget
  trial_log <- teleprompter_init_trial_log(control, "SIMBA")

  if (isTRUE(checkpoint_context$resumed)) {
    optimizer_checkpoint_restore_rng(checkpoint_context$rng)
  } else if (!is.null(teleprompter@seed) && !is.na(teleprompter@seed)) {
    set.seed(as.integer(teleprompter@seed))
  }

  input_names <- get_input_names(program$signature)
  output_col <- get_metric_field(teleprompter@metric) %||%
    find_output_column(trainset, input_names)
  if (is.null(output_col)) {
    cli::cli_warn(
      c(
        "No output column found in trainset",
        "i" = "Metric will receive NULL as expected value for all examples"
      ),
      class = "dsprrr_missing_output_column"
    )
  }
  eval_dataset <- valset %||% trainset

  effective_best <- function() {
    instr_map <- state$best_instructions_by_path
    demos_map <- state$best_demos_by_path
    best_score <- state$best_score
    best_complete <- isTRUE(state$best_complete)
    rules <- state$rules
    added_demos <- state$added_demos

    if (
      identical(state$phase, "search") &&
        identical(state$step_stage, "evaluate") &&
        isTRUE(state$step_best_complete) &&
        !is.na(state$step_best_score) &&
        (!best_complete ||
          is.na(best_score) ||
          state$step_best_score > best_score)
    ) {
      win_path <- state$step_best_path
      if (!is.null(win_path) && !is.null(state$step_best_instructions)) {
        instr_map[[win_path]] <- state$step_best_instructions
      }
      if (!is.null(win_path) && !is.null(state$step_best_demos_full)) {
        demos_map[[win_path]] <- state$step_best_demos_full
      }
      best_score <- state$step_best_score
      best_complete <- TRUE
      if (!is.null(state$rule_text) && nzchar(state$rule_text)) {
        rules <- c(rules, state$rule_text)
      }
      if (length(state$step_best_new_demos) > 0L) {
        added_demos <- c(added_demos, state$step_best_new_demos)
      }
    }

    list(
      instructions_by_path = instr_map,
      demos_by_path = demos_map,
      score = best_score,
      complete = best_complete,
      rules = rules,
      added_demos = added_demos
    )
  }

  current_best_program <- function(include_active_step = FALSE) {
    if (isTRUE(include_active_step)) {
      eff <- effective_best()
      return(simba_apply_state_to_program(
        program,
        eff$instructions_by_path,
        eff$demos_by_path,
        is_single_root
      ))
    }
    simba_apply_state_to_program(
      program,
      state$best_instructions_by_path,
      state$best_demos_by_path,
      is_single_root
    )
  }

  save_checkpoint <- function(
    best_prog = current_best_program(include_active_step = TRUE)
  ) {
    optimizer_checkpoint_write(
      checkpoint_context,
      phase = state$phase,
      search_state = state,
      lineage = list(
        steps_completed = as.integer(state$steps_completed),
        target_paths = target_paths,
        rules = state$rules,
        demos_added = length(state$added_demos)
      ),
      best_program = best_prog
    )
    invisible(NULL)
  }

  reset_step_state <- function(next_step) {
    state$step <<- as.integer(next_step)
    state$step_stage <<- "minibatch"
    state["minibatch_indices"] <<- list(NULL)
    state$var_cursor <<- list(
      next_candidate = 1L,
      active_rows = list(),
      completed_outputs = list(),
      completed_scores = list(),
      successful_runs = 0L
    )
    state$hard_row_indices <<- integer()
    state["rule_text"] <<- list(NULL)
    state$rule_generated <<- FALSE
    state$path_index <<- 1L
    state$active_eval_rows <<- list()
    state["step_best_path"] <<- list(NULL)
    state$step_best_score <<- NA_real_
    state$step_best_complete <<- FALSE
    state["step_best_instructions"] <<- list(NULL)
    state["step_best_demos_full"] <<- list(NULL)
    state$step_best_new_demos <<- list()
    state["step_best_eval_summary"] <<- list(NULL)
    state$step_any_change <<- FALSE
  }

  if (!isTRUE(checkpoint_context$resumed)) {
    save_checkpoint()
  }

  # Phase 1: Baseline evaluation
  if (identical(state$phase, "baseline") && !optimizer_budget_stopped(budget)) {
    baseline_eval <- optimizer_eval_program(
      current_best_program(),
      eval_dataset,
      metric = teleprompter@metric,
      .llm = .llm,
      control = control,
      budget = budget,
      stage = "simba_baseline",
      unit_id = "simba:baseline",
      partial_records = state$baseline$partial_rows,
      on_progress = function(rows, row_index, current_budget) {
        state$baseline$partial_rows <<- rows
        save_checkpoint()
      },
      checkpoint_projection = simba_checkpoint_project_rows,
      ...
    )
    baseline_complete <- optimizer_budget_unit_completed(
      budget,
      "simba:baseline"
    )
    state$baseline$score <- baseline_eval@mean_score
    state$baseline$complete <- baseline_complete
    if (
      baseline_complete ||
        !optimizer_budget_stopped(budget) ||
        length(state$baseline$partial_rows) > 0L ||
        !is.na(baseline_eval@mean_score)
    ) {
      state$best_score <- baseline_eval@mean_score
      state$best_complete <- baseline_complete
      state$trial_records <- list(list(
        trial_id = 1L,
        step = 0L,
        module_path = if (is_single_root) "$" else NA_character_,
        score = state$best_score,
        complete = state$best_complete,
        rule = NA_character_,
        demos_added = 0L
      ))
    }
    if (baseline_complete || !optimizer_budget_stopped(budget)) {
      state$phase <- "search"
    }
    save_checkpoint()
  }

  # Phase 2: Step loop
  while (
    identical(state$phase, "search") &&
      !optimizer_budget_stopped(budget) &&
      state$step <= teleprompter@max_steps
  ) {
    step <- as.integer(state$step)

    # 2a: Sample minibatch indices once per step
    if (identical(state$step_stage, "minibatch")) {
      state$minibatch_indices <- simba_sample_indices(
        nrow(trainset),
        n = min(teleprompter@bsize, nrow(trainset)),
        seed = if (!is.null(teleprompter@seed)) {
          teleprompter@seed + step
        } else {
          NULL
        }
      )
      state$step_stage <- "variability"
      save_checkpoint()
    }
    minibatch <- trainset[state$minibatch_indices, , drop = FALSE]

    # 2b: Variability sampling (num_candidates runs on minibatch)
    if (identical(state$step_stage, "variability")) {
      var_program <- current_best_program()
      if (!is.null(teleprompter@variability_temperature)) {
        for (node in named_modules(
          var_program,
          include_root = TRUE,
          boundaries = "cross"
        )) {
          params <- node$config$params %||% list()
          params$temperature <- teleprompter@variability_temperature
          node$config$params <- params
        }
      }

      while (
        state$var_cursor$next_candidate <= teleprompter@num_candidates &&
          !optimizer_budget_stopped(budget)
      ) {
        c_idx <- as.integer(state$var_cursor$next_candidate)
        var_unit_id <- paste0("simba:step:", step, ":variability:", c_idx)
        var_eval <- tryCatch(
          with_rollout_scope(
            var_unit_id,
            optimizer_eval_program(
              var_program,
              minibatch,
              metric = teleprompter@metric,
              .llm = .llm,
              control = control,
              budget = budget,
              stage = paste0("simba_variability_", step),
              unit_id = var_unit_id,
              partial_records = state$var_cursor$active_rows,
              on_progress = function(rows, row_index, current_budget) {
                state$var_cursor$active_rows <<- rows
                save_checkpoint()
              },
              checkpoint_projection = simba_checkpoint_project_rows
            )
          ),
          error = function(e) {
            cli::cli_warn(
              c(
                "SIMBA candidate run {c_idx}/{teleprompter@num_candidates} failed",
                "x" = "{conditionMessage(e)}",
                "i" = "Continuing with remaining candidates"
              ),
              class = "dsprrr_simba_candidate_warning"
            )
            NULL
          }
        )

        var_complete <- optimizer_budget_unit_completed(budget, var_unit_id)
        if (
          !is.null(var_eval) &&
            !var_complete &&
            optimizer_budget_stopped(budget)
        ) {
          save_checkpoint()
          break
        }

        if (!is.null(var_eval) && var_eval@n_evaluated > 0L) {
          preds_i <- rep(list(NA), nrow(minibatch))
          scores_i <- rep(NA_real_, nrow(minibatch))
          for (row in state$var_cursor$active_rows) {
            r_idx <- as.integer(row$row_index)
            if (!is.na(r_idx) && r_idx >= 1L && r_idx <= nrow(minibatch)) {
              preds_i[[r_idx]] <- row$predicted
              scores_i[[r_idx]] <- as.numeric(row$score)
            }
          }
          state$var_cursor$completed_outputs[[
            length(state$var_cursor$completed_outputs) + 1L
          ]] <- preds_i
          state$var_cursor$completed_scores[[
            length(state$var_cursor$completed_scores) + 1L
          ]] <- scores_i
          state$var_cursor$successful_runs <- as.integer(
            state$var_cursor$successful_runs + 1L
          )
        }

        state$var_cursor$active_rows <- list()
        state$var_cursor$next_candidate <- as.integer(c_idx + 1L)
        save_checkpoint()
      }

      if (
        state$var_cursor$next_candidate <= teleprompter@num_candidates ||
          optimizer_budget_stopped(budget)
      ) {
        break
      }

      if (state$var_cursor$successful_runs == 0L) {
        cli::cli_abort(
          c(
            "All {teleprompter@num_candidates} SIMBA candidate runs failed",
            "i" = "Check LLM configuration and network connectivity"
          ),
          class = "dsprrr_simba_all_candidates_failed"
        )
      }

      variability <- simba_variability_from_outputs(
        minibatch,
        state$var_cursor$completed_outputs,
        state$var_cursor$completed_scores,
        output_col = output_col
      )
      max_hard <- max(1L, min(teleprompter@max_demos, nrow(minibatch)))
      if (nrow(variability) == 0L) {
        cli::cli_warn("No hard examples identified; stopping early")
        state$phase <- "complete"
        state$termination <- "no_hard_examples"
        save_checkpoint()
        break
      }
      ordered <- order(variability$difficulty, decreasing = TRUE)
      ordered <- ordered[seq_len(min(max_hard, length(ordered)))]
      state$hard_row_indices <- as.integer(variability$row_id[ordered])
      state$step_stage <- "rule"
      save_checkpoint()
    }

    hard_examples <- minibatch[state$hard_row_indices, , drop = FALSE]

    # 2c: Rule generation
    if (identical(state$step_stage, "rule")) {
      if (optimizer_budget_stopped(budget)) {
        break
      }
      rule_unit_id <- paste0("simba:step:", step, ":rule")
      rule_built <- simba_build_rule_prompt(
        hard_examples,
        input_names = input_names,
        output_col = output_col
      )
      rule_prompt <- rule_built$prompt
      fallback_rule <- paste("SIMBA rule:", rule_built$example_lines[1L])
      rule_chat <- NULL
      if (!is.null(teleprompter@prompt_model)) {
        rule_chat <- clone_ellmer_chat(
          teleprompter@prompt_model,
          arg = "prompt_model",
          reset_turns = FALSE
        )
        if (
          length(state$rule_history) > 0L && is.function(rule_chat$set_turns)
        ) {
          base_turns <- if (is.function(rule_chat$get_turns)) {
            tryCatch(rule_chat$get_turns(), error = function(e) list())
          } else {
            list()
          }
          replayed <- unlist(
            lapply(state$rule_history, function(entry) {
              list(
                ellmer::UserTurn(entry$prompt),
                ellmer::AssistantTurn(entry$response)
              )
            }),
            recursive = FALSE
          )
          rule_chat$set_turns(c(base_turns, replayed))
        }
      }
      rule_text <- generate_simba_rule(
        rule_chat,
        hard_examples,
        input_names = input_names,
        output_col = output_col,
        budget = budget,
        unit_id = rule_unit_id
      )
      if (
        !is.null(teleprompter@prompt_model) &&
          !optimizer_budget_unit_completed(budget, rule_unit_id) &&
          optimizer_budget_stopped(budget)
      ) {
        save_checkpoint()
        break
      }
      if (
        !is.null(teleprompter@prompt_model) &&
          !is.null(rule_text) &&
          nzchar(rule_text) &&
          !identical(rule_text, fallback_rule)
      ) {
        state$rule_history <- append(
          state$rule_history,
          list(list(prompt = rule_prompt, response = as.character(rule_text)))
        )
      }
      state["rule_text"] <- list(rule_text)
      state$rule_generated <- TRUE
      state$step_stage <- "evaluate"
      state$path_index <- 1L
      state$active_eval_rows <- list()
      state$step_best_score <- if (isTRUE(state$best_complete)) {
        state$best_score
      } else {
        NA_real_
      }
      state$step_best_complete <- FALSE
      state$step_any_change <- FALSE
      save_checkpoint()
    }

    # 2d: Candidate evaluation across target paths
    if (identical(state$step_stage, "evaluate")) {
      step_stopped_incomplete <- FALSE
      while (
        state$path_index <= length(target_paths) &&
          !optimizer_budget_stopped(budget)
      ) {
        path <- target_paths[[state$path_index]]
        candidate <- current_best_program()
        target_mod <- graph_target_module(candidate, path)
        path_rule_applied <- FALSE
        updated_instr <- NULL

        if (
          path %in%
            instruction_paths &&
            !is.null(state$rule_text) &&
            nzchar(state$rule_text)
        ) {
          existing_instr <- target_mod$signature@instructions
          updated_instr <- if (nzchar(existing_instr)) {
            paste(existing_instr, state$rule_text, sep = "\n\n")
          } else {
            state$rule_text
          }
          graph_set_module_instructions(target_mod, updated_instr)
          path_rule_applied <- TRUE
        }

        new_demos <- list()
        updated_demos_full <- NULL
        if (
          path %in%
            demo_paths &&
            !is.null(output_col) &&
            teleprompter@max_demos > 0L
        ) {
          demo_match <- if (is_single_root) {
            list(matched = TRUE, output_col = output_col)
          } else {
            graph_signature_matches_trainset(
              target_mod$signature,
              hard_examples,
              root_signature = program$signature,
              output_col = output_col
            )
          }
          if (isTRUE(demo_match$matched)) {
            new_demos <- format_trainset_as_demos(
              hard_examples,
              target_mod$signature,
              output_col = demo_match$output_col
            )
            for (d_idx in seq_along(new_demos)) {
              new_demos[[d_idx]]$source <- "simba"
              new_demos[[d_idx]]$step <- step
            }
            updated_demos_full <- apply_simba_demos(
              target_mod$demos,
              new_demos,
              teleprompter@max_demos
            )
            target_mod$demos <- updated_demos_full
          }
        }

        if (!path_rule_applied && length(new_demos) == 0L) {
          state$path_index <- as.integer(state$path_index + 1L)
          state$active_eval_rows <- list()
          save_checkpoint()
          next
        }
        state$step_any_change <- TRUE
        if (!is_single_root) {
          module_graph_refresh_all(candidate)
        }

        candidate_unit_id <- if (is_single_root) {
          paste0("simba:step:", step, ":candidate")
        } else {
          paste0("simba:step:", step, ":path:", path, ":candidate")
        }
        eval_result <- optimizer_eval_program(
          candidate,
          eval_dataset,
          metric = teleprompter@metric,
          .llm = .llm,
          control = control,
          budget = budget,
          stage = "simba_candidate",
          unit_id = candidate_unit_id,
          partial_records = state$active_eval_rows,
          on_progress = function(rows, row_index, current_budget) {
            state$active_eval_rows <<- rows
            save_checkpoint()
          },
          checkpoint_projection = simba_checkpoint_project_rows,
          ...
        )
        candidate_complete <- optimizer_budget_unit_completed(
          budget,
          candidate_unit_id
        )
        score <- eval_result@mean_score
        if (length(state$active_eval_rows)) {
          # Only the current path can have an unfinished candidate. Keep
          # its ID when resuming, even across multiple budget increases.
          last <- length(state$trial_records)
          prior <- if (last > 0L) state$trial_records[[last]]
          continuing <- isFALSE(prior$complete) &&
            identical(prior$step, step) &&
            identical(prior$module_path, path)
          trial_id <- if (continuing) last else last + 1L
          state$trial_records[[trial_id]] <- list(
            trial_id = trial_id,
            step = step,
            module_path = path,
            score = score,
            complete = candidate_complete,
            rule = if (path_rule_applied) state$rule_text else NA_character_,
            demos_added = length(new_demos)
          )
        }
        if (!candidate_complete) {
          step_stopped_incomplete <- TRUE
          save_checkpoint()
          break
        }

        if (
          !is.na(score) &&
            (!isTRUE(state$step_best_complete) ||
              is.na(state$step_best_score) ||
              score > state$step_best_score)
        ) {
          state$step_best_path <- path
          state$step_best_score <- score
          state$step_best_complete <- TRUE
          state["step_best_instructions"] <- list(updated_instr)
          state["step_best_demos_full"] <- list(updated_demos_full)
          state$step_best_new_demos <- new_demos
          state["step_best_eval_summary"] <- list(
            simba_eval_summary_from_result(eval_result)
          )
        }

        state$active_eval_rows <- list()
        state$path_index <- as.integer(state$path_index + 1L)
        save_checkpoint()
      }

      if (
        isTRUE(step_stopped_incomplete) ||
          state$path_index <= length(target_paths)
      ) {
        break
      }

      if (!isTRUE(state$step_any_change)) {
        cli::cli_warn("No rule or demos generated; stopping early")
        state$phase <- "complete"
        state$termination <- "no_change"
        save_checkpoint()
        break
      }

      improved <- isTRUE(state$step_best_complete) &&
        !is.na(state$step_best_score) &&
        (!isTRUE(state$best_complete) ||
          is.na(state$best_score) ||
          state$step_best_score > state$best_score)
      state$steps_completed <- step

      if (!improved) {
        state$no_improvement <- as.integer(state$no_improvement + 1L)
        if (state$no_improvement >= teleprompter@patience) {
          cli::cli_alert_info(
            "No improvement for {state$no_improvement} step{?s}. Stopping early."
          )
          state$phase <- "complete"
          state$termination <- "patience"
          save_checkpoint()
          break
        }
        reset_step_state(step + 1L)
        save_checkpoint()
        next
      }

      state$no_improvement <- 0L
      win_path <- state$step_best_path
      if (!is.null(state$step_best_instructions)) {
        state$best_instructions_by_path[[
          win_path
        ]] <- state$step_best_instructions
      }
      if (!is.null(state$step_best_demos_full)) {
        state$best_demos_by_path[[win_path]] <- state$step_best_demos_full
      }
      state$best_score <- state$step_best_score
      state$best_complete <- TRUE
      if (!is.null(state$rule_text) && nzchar(state$rule_text)) {
        state$rules <- c(state$rules, state$rule_text)
      }
      if (length(state$step_best_new_demos) > 0L) {
        state$added_demos <- c(state$added_demos, state$step_best_new_demos)
      }
      if (!is.null(trial_log)) {
        trial <- create_trial(
          optimizer_name = "SIMBA",
          params = list(
            step = step,
            bsize = teleprompter@bsize,
            num_candidates = teleprompter@num_candidates,
            hard_examples = nrow(hard_examples),
            rule = state$rule_text,
            demos_added = length(state$step_best_new_demos)
          )
        )
        trial <- complete_trial(
          trial,
          simba_eval_result_from_summary(
            state$step_best_eval_summary,
            fallback_score = state$best_score
          ),
          compiled_artifact_ref = NULL
        )
        trial_log$add_trial(trial)
      }
      reset_step_state(step + 1L)
      save_checkpoint()
    }
  }

  completed_search <- identical(state$phase, "complete") ||
    (identical(state$phase, "search") &&
      state$step > teleprompter@max_steps &&
      !optimizer_budget_stopped(budget))
  if (completed_search) {
    state$phase <- "complete"
  }

  eff_best <- effective_best()
  best_program <- simba_build_checkpoint_result_program(
    program = program,
    teleprompter = teleprompter,
    state = state,
    budget = budget,
    target_paths = target_paths,
    is_single_root = is_single_root,
    eff_best = eff_best
  )
  if (!is.null(trial_log)) {
    trial_log$save()
  }
  save_checkpoint(best_program)
  best_program
}

# Print a SIMBA object through its S7 method.
print_simba <- function(x, ...) {
  cli::cli_h3("SIMBA Teleprompter")

  cli::cli_text("{.field bsize}: {x@bsize}")
  cli::cli_text("{.field num_candidates}: {x@num_candidates}")
  cli::cli_text("{.field max_steps}: {x@max_steps}")
  cli::cli_text("{.field max_demos}: {x@max_demos}")
  cli::cli_text("{.field patience}: {x@patience}")

  if (!is.null(x@metric_threshold)) {
    cli::cli_text("{.field metric_threshold}: {x@metric_threshold}")
  }

  if (!is.null(x@seed)) {
    cli::cli_text("{.field seed}: {x@seed}")
  }

  invisible(x)
}
