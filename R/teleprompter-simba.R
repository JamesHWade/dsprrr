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
  optimizer_require_ledger_only_checkpoint(control, "SIMBA")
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

  budget_summary <- optimizer_budget_summary(budget)
  trials <- purrr::list_rbind(trial_records)
  best_trial <- if (nrow(trials) > 0L) {
    which.max(replace(trials$score, is.na(trials$score), -Inf))
  } else {
    NULL
  }
  record_optimization_result(
    best_program,
    optimizer = "SIMBA",
    status = if (optimizer_budget_stopped(budget)) "partial" else "completed",
    baseline_score = best_eval@mean_score,
    best_score = best_score,
    best_trial = best_trial,
    best_params = list(
      rules_added = length(rules),
      demos_added = length(added_demos)
    ),
    trials = trials,
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = list(
      steps = teleprompter@max_steps,
      patience = teleprompter@patience,
      target_paths = target_paths,
      best_complete = best_complete,
      rules = rules,
      demos = added_demos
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

  variability <- vector("list", nrow(minibatch))
  for (i in seq_len(nrow(minibatch))) {
    predictions <- lapply(valid_outputs, function(x) x[[i]])
    normalized <- vapply(predictions, normalize_simba_output, character(1))
    variation <- if (successful_runs > 1) {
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
      row_id = i,
      variability = variation,
      mean_score = mean_score,
      difficulty = difficulty
    )
  }

  purrr::list_rbind(variability)
}

select_simba_hard_examples <- function(minibatch, variability, max_examples) {
  if (nrow(variability) == 0) {
    return(minibatch[0, , drop = FALSE])
  }

  ordered <- order(variability$difficulty, decreasing = TRUE)
  ordered <- ordered[seq_len(min(max_examples, length(ordered)))]
  minibatch[variability$row_id[ordered], , drop = FALSE]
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
