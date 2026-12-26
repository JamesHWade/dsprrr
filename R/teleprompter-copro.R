# COPRO Teleprompter
#
# Coordinate Prompt Optimization - iteratively generates and refines
# instructions using coordinate ascent.

#' COPRO: refine instructions by coordinate ascent
#'
#' @include teleprompter.R optimizer-core.R optimizer-logging.R
#'
#' @description
#' `COPRO()` (coordinate prompt optimization) asks a model to rewrite the
#' program's instructions, scores each rewrite, and continues from the best
#' one. It changes instructions only, never demonstrations.
#'
#' @details
#' Works on single modules as well as composite programs (pipelines, parallel
#' modules, wrappers, ensembles, and custom [module_graph()] composites),
#' optimizing each unfrozen instruction-bearing module by coordinate ascent
#' while respecting [freeze_modules()].
#'
#' Before the search, COPRO scores up to 20 random training rows and keeps the
#' rows scoring below 0.5 as failures; up to three of them are shown in every
#' rewrite request. Then, for each of `depth` rounds:
#'
#' 1. `breadth` rewrites of the current best instructions are requested from
#'    `prompt_model` (or from `.llm` when `prompt_model` is `NULL`), and
#'    duplicates are dropped.
#' 2. Each rewrite is scored on `valset` (or `trainset`).
#' 3. The best rewrite becomes the new starting point if it beats the current
#'    score.
#'
#' With `track_stats = TRUE` (the default), every scored instruction is listed
#' in `optimization_result(compiled)$trials` and in
#' `optimization_result(compiled)$extensions$copro$history`.
#'
#' Fine-grained deterministic checkpoint resume is supported via
#' `optimizer_control(checkpoint_path = ..., resume = TRUE)`. Checkpoints
#' persist failure-scan rows, baseline progress, per-depth/per-breadth
#' generation cursors, candidate evaluation rows, instruction history, best
#' program, lineage, and RNG state.
#'
#' @param metric A metric function (required), such as
#'   `metric_exact_match(field = "answer")`.
#' @param metric_threshold Accepted for consistency with the other optimizers
#'   (see [Teleprompter()]). COPRO prints it but does not use it: its failure
#'   cutoff is fixed at 0.5.
#' @param max_errors Integer; stop after this many consecutive failed
#'   evaluations when [compile()] gets no `control` (default `5L`).
#' @param prompt_model Optional ellmer Chat that writes the rewrites. `NULL`
#'   (the default) uses the `.llm` passed to [compile()]. Each rewrite request
#'   uses a fresh, turn-cleared clone, so COPRO does not change the supplied
#'   Chat's conversation history.
#' @param breadth Integer number of rewrites requested per round (default
#'   `10L`).
#' @param depth Integer number of rounds (default `3L`).
#' @param init_temperature Sampling temperature for each rewrite request
#'   (default `1.4`). Set it to `NULL` to leave the prompt Chat's configured
#'   temperature unchanged, which is useful for reasoning models or providers
#'   that reject `temperature`.
#' @param track_stats Whether to record every scored instruction in the
#'   optimization result (default `TRUE`).
#' @param seed Seed for the failure scan's row sample (default `0L`), or
#'   `NULL`.
#' @param log_dir Directory for a [TrialLog] with one trial per scored
#'   rewrite, or `NULL` (the default).
#'
#' @return A `COPRO` object to pass to [compile()].
#' @family teleprompters
#' @export
#'
#' @examples
#' tp <- COPRO(
#'   metric = metric_exact_match(field = "answer"),
#'   breadth = 4L,
#'   depth = 2L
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
#'   tp <- COPRO(
#'     metric = metric_exact_match(field = "answer"),
#'     prompt_model = ellmer::chat_openai(model = "gpt-6-luna"),
#'     init_temperature = NULL,
#'     breadth = 4L,
#'     depth = 2L
#'   )
#'   compiled <- compile(
#'     qa,
#'     tp,
#'     trainset,
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   optimization_result(compiled)$trials
#' }
#' }
COPRO <- S7::new_class(
  "COPRO",
  parent = Teleprompter,
  properties = list(
    prompt_model = prop_optional_chat("prompt_model"),
    breadth = prop_scalar_int("breadth", default = 10L, min = 1L),
    depth = prop_scalar_int("depth", default = 3L, min = 1L),
    init_temperature = prop_optional_temperature(
      "init_temperature",
      default = 1.4
    ),
    track_stats = prop_scalar_bool(
      "track_stats",
      default = TRUE,
      message = "track_stats must be a single logical value"
    ),
    seed = prop_optional_seed(default = 0L),
    log_dir = prop_optional_log_dir()
  )
)

#' Compile method for COPRO
#' @noRd
compile_copro <- function(
  teleprompter,
  program,
  trainset,
  valset = NULL,
  .llm = NULL,
  control = NULL,
  ...
) {
  if (!inherits(program, "Module")) {
    cli::cli_abort("COPRO currently only supports Module objects")
  }

  if (!is.data.frame(trainset)) {
    cli::cli_abort("{.arg trainset} must be a data frame")
  }

  if (nrow(trainset) == 0) {
    cli::cli_warn("Empty trainset provided, returning unmodified program")
    return(program)
  }

  if (is.null(teleprompter@metric)) {
    cli::cli_abort("COPRO requires a metric function")
  }

  targets <- graph_instruction_targets(program, boundaries = "respect")
  if (length(targets) == 0L) {
    all_targets <- graph_instruction_targets(program, boundaries = "cross")
    if (length(all_targets) > 0L) {
      cli::cli_warn(
        "All instruction-bearing modules in the program graph are frozen or protected; returning unmodified copy"
      )
      unchanged <- copy_module(program)
      record_optimization_result(
        unchanged,
        optimizer = "COPRO",
        status = "completed",
        baseline_score = NA_real_,
        best_score = NA_real_,
        best_trial = NULL,
        best_params = list(),
        trials = tibble::tibble(),
        lineage = list(iterations_completed = 0L),
        stop_reason = "no_mutable_parameters",
        extensions = list(
          breadth = teleprompter@breadth,
          depth = teleprompter@depth,
          init_temperature = teleprompter@init_temperature,
          target_paths = character()
        )
      )
      return(unchanged)
    }
    cli::cli_abort(
      "COPRO requires at least one mutable instruction-bearing module in the program graph",
      class = "dsprrr_optimizer_ineligible_error"
    )
  }

  target_paths <- names(targets)
  is_single_root <- length(target_paths) == 1L && identical(target_paths, "$")

  evalset <- valset %||% trainset

  control <- optimizer_control_for_teleprompter(
    teleprompter,
    control = control
  )
  if (optimizer_checkpoint_enabled(control)) {
    return(compile_copro_checkpointed(
      teleprompter = teleprompter,
      program = program,
      trainset = trainset,
      valset = valset,
      evalset = evalset,
      targets = targets,
      target_paths = target_paths,
      is_single_root = is_single_root,
      .llm = .llm,
      control = control,
      ...
    ))
  }
  budget <- new_optimizer_budget(control)

  trial_log <- teleprompter_init_trial_log(control, "COPRO")

  # Save and restore RNG state
  if (!is.null(teleprompter@seed) && !is.na(teleprompter@seed)) {
    withr::local_seed(as.integer(teleprompter@seed))
  }

  input_names <- get_input_names(program$signature)
  output_col <- find_output_column(trainset, input_names)

  # Get failed examples for targeted improvement
  failed_examples <- identify_failed_examples(
    program = program,
    dataset = trainset,
    metric = teleprompter@metric,
    output_col = output_col,
    input_names = input_names,
    .llm = .llm,
    control = control,
    budget = budget,
    stage = "copro_failure_scan",
    unit_id = "copro:failure_scan:initial"
  )

  # Initialize per-target instructions
  best_instructions_by_path <- stats::setNames(
    vapply(
      target_paths,
      function(path) {
        instr <- targets[[path]]$signature@instructions
        if (!nzchar(instr)) {
          "Complete the task based on the given inputs."
        } else {
          instr
        }
      },
      character(1)
    ),
    target_paths
  )

  # Evaluate baseline
  best_program <- copy_module(program)
  best_eval <- optimizer_eval_candidate(
    best_program,
    evalset,
    metric = teleprompter@metric,
    .llm = .llm,
    control = control,
    budget = budget,
    stage = "copro_baseline",
    unit_id = "copro:baseline",
    ...
  )
  best_score <- best_eval@mean_score
  best_complete <- optimizer_budget_unit_completed(budget, "copro:baseline")

  # Track history
  instruction_history <- list(
    list(
      iteration = 0L,
      module_path = if (is_single_root) "$" else NA_character_,
      instructions = best_instructions_by_path[[1L]],
      score = best_score,
      complete = best_complete,
      is_best = best_complete
    )
  )

  iterations_completed <- 0L

  for (iteration in seq_len(teleprompter@depth)) {
    if (optimizer_budget_stopped(budget)) {
      break
    }
    iterations_completed <- iteration
    iteration_improved <- FALSE

    cli::cli_alert_info(
      "COPRO iteration {iteration}/{teleprompter@depth}: generating {teleprompter@breadth} candidates"
    )

    for (path in target_paths) {
      if (optimizer_budget_stopped(budget)) {
        break
      }

      current_path_instructions <- best_instructions_by_path[[path]]
      target_mod <- graph_target_module(best_program, path)

      # Generate candidate instructions for this graph target
      candidates <- generate_copro_candidates(
        current_instructions = current_path_instructions,
        failed_examples = failed_examples,
        input_names = input_names,
        output_col = output_col,
        breadth = teleprompter@breadth,
        prompt_model = teleprompter@prompt_model,
        .llm = .llm,
        temperature = teleprompter@init_temperature,
        budget = budget,
        stage = "copro_generation",
        unit_prefix = if (is_single_root) {
          "copro_generation"
        } else {
          paste0("copro_generation:", iteration, ":", path)
        },
        module_path = if (is_single_root) NULL else path,
        module_signature = if (is_single_root) NULL else target_mod$signature
      )

      if (optimizer_budget_stopped(budget)) {
        break
      }

      if (length(candidates) == 0) {
        cli::cli_warn(
          "No instruction candidates generated at iteration {iteration}"
        )
        next
      }

      # Evaluate each candidate for this path
      path_best_score <- if (best_complete) best_score else NA_real_
      path_best_instructions <- current_path_instructions
      path_best_program <- NULL
      path_best_complete <- best_complete

      for (i in seq_along(candidates)) {
        candidate_instructions <- candidates[[i]]

        # Skip if same as current best for this path
        if (identical(candidate_instructions, current_path_instructions)) {
          next
        }

        # Create candidate program with new instructions on this graph target
        candidate_program <- copy_module(best_program)
        candidate_target <- graph_target_module(candidate_program, path)
        graph_set_module_instructions(candidate_target, candidate_instructions)
        if (!is_single_root) {
          module_graph_refresh_all(candidate_program)
        }

        # Evaluate candidate
        eval_condition <- NULL
        candidate_unit_id <- if (is_single_root) {
          paste0("copro:iteration:", iteration, ":candidate:", i)
        } else {
          paste0(
            "copro:iteration:",
            iteration,
            ":path:",
            path,
            ":candidate:",
            i
          )
        }
        eval_result <- tryCatch(
          {
            optimizer_eval_candidate(
              candidate_program,
              evalset,
              metric = teleprompter@metric,
              .llm = .llm,
              control = control,
              budget = budget,
              stage = "copro_evaluation",
              unit_id = candidate_unit_id,
              ...
            )
          },
          error = function(e) {
            eval_condition <<- e
            cli::cli_warn(
              c(
                "COPRO candidate {i}/{length(candidates)} evaluation failed",
                "x" = conditionMessage(e)
              ),
              class = "dsprrr_copro_eval_warning"
            )
            NULL
          }
        )

        if (is.null(eval_result)) {
          record_optimizer_outcome(
            budget,
            success = FALSE,
            stage = "copro_evaluation",
            condition = eval_condition
          )
          if (optimizer_budget_stopped(budget)) {
            break
          }
          next
        }

        score <- eval_result@mean_score
        candidate_complete <- optimizer_budget_unit_completed(
          budget,
          candidate_unit_id
        )

        # Track in history
        if (teleprompter@track_stats) {
          instruction_history[[length(instruction_history) + 1L]] <- list(
            iteration = iteration,
            candidate = i,
            module_path = path,
            instructions = candidate_instructions,
            score = score,
            complete = candidate_complete,
            is_best = FALSE
          )
        }

        # Log trial if logging enabled
        if (!is.null(trial_log) && candidate_complete) {
          trial <- create_trial(
            optimizer_name = "COPRO",
            params = list(
              iteration = iteration,
              candidate = i,
              module_path = path,
              instructions = substr(candidate_instructions, 1, 200)
            )
          )
          trial <- complete_trial(trial, eval_result)
          trial_log$add_trial(trial)
        }

        # Check if this is the best for this coordinate step
        if (
          candidate_complete &&
            !is.na(score) &&
            (!path_best_complete ||
              is.na(path_best_score) ||
              score > path_best_score)
        ) {
          path_best_score <- score
          path_best_instructions <- candidate_instructions
          path_best_program <- candidate_program
          path_best_complete <- TRUE
        }

        if (optimizer_budget_stopped(budget)) {
          break
        }
      }

      # Update best if this path improved the program
      if (
        path_best_complete &&
          !is.na(path_best_score) &&
          (!best_complete ||
            is.na(best_score) ||
            path_best_score > best_score)
      ) {
        prev_best_score <- best_score
        best_score <- path_best_score
        best_complete <- TRUE
        best_instructions_by_path[[path]] <- path_best_instructions
        best_program <- path_best_program %||% best_program
        iteration_improved <- TRUE

        # Mark as best in history
        if (teleprompter@track_stats) {
          for (j in seq_along(instruction_history)) {
            if (
              identical(
                instruction_history[[j]]$instructions,
                path_best_instructions
              ) &&
                identical(instruction_history[[j]]$module_path, path) &&
                instruction_history[[j]]$iteration == iteration
            ) {
              instruction_history[[j]]$is_best <- TRUE
              break
            }
          }
        }

        from_score <- if (is.na(prev_best_score)) {
          best_eval@mean_score
        } else {
          prev_best_score
        }
        cli::cli_alert_success(
          "COPRO iteration {iteration}: improved score from {round(from_score, 4)} to {round(best_score, 4)}"
        )
      }
    }

    if (iteration_improved && !optimizer_budget_stopped(budget)) {
      # Re-identify failed examples for next iteration
      failed_examples <- identify_failed_examples(
        program = best_program,
        dataset = trainset,
        metric = teleprompter@metric,
        output_col = output_col,
        input_names = input_names,
        .llm = .llm,
        control = control,
        budget = budget,
        stage = "copro_failure_scan",
        unit_id = paste0("copro:failure_scan:iteration:", iteration)
      )
    } else if (!iteration_improved) {
      cli::cli_alert_info(
        "COPRO iteration {iteration}: no improvement (best: {round(best_score, 4)})"
      )
    }

    if (optimizer_budget_stopped(budget)) {
      break
    }
  }

  # Finalize the best program
  if (is.null(best_program)) {
    best_program <- copy_module(program)
  }

  # Ensure single-root default fallback instructions are applied when initial
  # instructions were empty, preserving existing single-module COPRO behavior
  if (is_single_root) {
    root_target <- graph_target_module(best_program, "$")
    graph_set_module_instructions(root_target, best_instructions_by_path[["$"]])
  } else {
    module_graph_refresh_all(best_program)
  }

  budget_summary <- optimizer_budget_summary(budget)
  history <- instruction_history
  history_trials <- tibble::tibble(
    trial_id = seq_along(history),
    iteration = vapply(history, `[[`, integer(1), "iteration"),
    candidate = vapply(
      history,
      function(x) x$candidate %||% NA_integer_,
      integer(1)
    ),
    module_path = vapply(
      history,
      function(x) x$module_path %||% NA_character_,
      character(1)
    ),
    instructions = vapply(history, `[[`, character(1), "instructions"),
    score = vapply(history, `[[`, numeric(1), "score"),
    complete = vapply(history, `[[`, logical(1), "complete"),
    is_best = vapply(history, `[[`, logical(1), "is_best")
  )
  best_trial <- if (nrow(history_trials) > 0L) {
    which.max(replace(history_trials$score, is.na(history_trials$score), -Inf))
  } else {
    NULL
  }
  best_params <- if (is.null(best_trial)) {
    list()
  } else {
    list(
      iteration = history_trials$iteration[[best_trial]],
      candidate = history_trials$candidate[[best_trial]]
    )
  }
  record_optimization_result(
    best_program,
    optimizer = "COPRO",
    status = if (optimizer_budget_stopped(budget)) "partial" else "completed",
    baseline_score = best_eval@mean_score,
    best_score = best_score,
    best_trial = best_trial,
    best_params = best_params,
    trials = history_trials,
    lineage = list(iterations_completed = iterations_completed),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = list(
      breadth = teleprompter@breadth,
      depth = teleprompter@depth,
      init_temperature = teleprompter@init_temperature,
      target_paths = target_paths,
      best_complete = best_complete,
      baseline_complete = optimizer_budget_unit_completed(
        budget,
        "copro:baseline"
      ),
      history = if (teleprompter@track_stats) instruction_history else NULL
    )
  )

  best_program
}

#' Generate COPRO instruction candidates
#' @noRd
generate_copro_candidates <- function(
  current_instructions,
  failed_examples,
  input_names,
  output_col,
  breadth,
  prompt_model,
  .llm = NULL,
  temperature = 1.4,
  budget = NULL,
  stage = "copro_generation",
  unit_prefix = stage,
  module_path = NULL,
  module_signature = NULL
) {
  candidates <- list()

  # Build context about the task from failed examples
  failed_context <- format_copro_failed_examples(
    failed_examples,
    input_names,
    output_col,
    max_examples = 3L
  )

  component_context <- if (!is.null(module_path)) {
    sig_info <- if (S7::S7_inherits(module_signature, Signature)) {
      paste0(
        "Inputs: ",
        paste(get_input_names(module_signature), collapse = ", "),
        " -> Outputs: ",
        paste(output_field_names(module_signature@output_type), collapse = ", ")
      )
    } else {
      ""
    }
    paste(
      paste0("Target component path: ", module_path),
      if (nzchar(sig_info)) paste0("Component signature: ", sig_info) else NULL,
      "",
      sep = "\n"
    )
  } else {
    ""
  }

  # Build the instruction generation prompt
  generation_prompt <- paste(
    "You are optimizing instructions for an LLM program.",
    "",
    component_context,
    "Current instructions:",
    "---",
    current_instructions,
    "---",
    "",
    if (nzchar(failed_context)) {
      paste(
        "The program failed on these examples:",
        failed_context,
        "",
        sep = "\n"
      )
    } else {
      ""
    },
    "Generate a NEW, IMPROVED version of the instructions.",
    "The new instructions should:",
    "- Address any failures shown above",
    "- Be clear and specific",
    "- Guide the model to produce correct outputs",
    "",
    "Return ONLY the new instruction text, nothing else.",
    sep = "\n"
  )

  # Generate candidates
  for (i in seq_len(breadth)) {
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      break
    }

    model <- copro_generation_chat(
      prompt_model %||% .llm,
      temperature = temperature,
      arg = if (!is.null(prompt_model)) "prompt_model" else ".llm"
    )
    generate <- \() generate_single_copro_candidate(generation_prompt, model)
    if (!is.null(budget) && !is.null(model)) {
      # The budget reads usage from the same chat that received the request.
      request <- optimizer_budgeted_provider_call(
        budget = budget,
        model = model,
        stage = stage,
        unit_id = paste0(unit_prefix, ":", i),
        call = generate,
        success = function(value, condition) {
          is.null(condition) && !is.null(value) && nzchar(value)
        }
      )
      candidate <- request$value
    } else {
      candidate <- generate()
    }

    usable <- !is.null(candidate) && nzchar(candidate)
    if (!is.null(budget) && is.null(model)) {
      record_optimizer_outcome(
        budget,
        success = usable,
        stage = stage
      )
    }

    if (usable) {
      candidates[[length(candidates) + 1L]] <- candidate
    }
  }

  # Deduplicate candidates
  unique_candidates <- unique(candidates)

  unique_candidates
}

#' Generate a single instruction candidate
#' @noRd
generate_single_copro_candidate <- function(prompt, prompt_model, .llm = NULL) {
  model_to_use <- prompt_model %||% .llm
  if (is.null(model_to_use)) {
    cli::cli_warn(
      c(
        "No prompt_model or .llm provided for instruction generation",
        "i" = "Returning NULL candidate"
      ),
      class = "dsprrr_copro_no_model_warning"
    )
    return(NULL)
  }

  result <- tryCatch(
    model_to_use$chat(prompt),
    error = function(e) {
      cli::cli_warn(
        c(
          "COPRO instruction generation failed",
          "x" = conditionMessage(e)
        ),
        class = "dsprrr_copro_generation_warning"
      )
      NULL
    }
  )

  # Clean up result
  if (!is.null(result)) {
    if (is.list(result) && length(result) > 0) {
      result <- result[[1]]
    }
    result <- trimws(as.character(result))
  }

  result
}

#' Prepare one isolated Chat for COPRO instruction generation
#' @noRd
copro_generation_chat <- function(model, temperature, arg) {
  if (is.null(model)) {
    return(NULL)
  }

  generation_chat <- clone_ellmer_chat(
    model,
    arg = arg,
    reset_turns = TRUE
  )

  if (is.null(temperature)) {
    return(generation_chat)
  }

  ellmer_chat_set_runtime_params(
    generation_chat,
    list(temperature = temperature)
  )
  generation_chat
}

#' Identify failed examples for targeted improvement
#' @noRd
identify_failed_examples <- function(
  program,
  dataset,
  metric,
  output_col,
  input_names,
  .llm = NULL,
  max_examples = 5L,
  control = NULL,
  budget = NULL,
  stage = "copro_failure_scan",
  unit_id = "copro:failure_scan"
) {
  if (nrow(dataset) == 0) {
    return(data.frame())
  }

  # Run predictions on a sample of the dataset
  sample_size <- min(20L, nrow(dataset))
  sample_indices <- sample(nrow(dataset), sample_size)
  sample_data <- dataset[sample_indices, , drop = FALSE]

  # Get predictions and metric scores through the shared bounded evaluator.
  evaluation <- tryCatch(
    {
      optimizer_eval_candidate(
        program,
        sample_data,
        metric = metric,
        .llm = .llm,
        control = control,
        budget = budget,
        stage = stage,
        unit_id = unit_id
      )
    },
    error = function(e) {
      cli::cli_warn(
        c(
          "Failed to run predictions for identifying failed examples",
          "x" = conditionMessage(e)
        ),
        class = "dsprrr_copro_prediction_warning"
      )
      NULL
    }
  )
  predictions <- if (is.null(evaluation)) {
    rep(NA_character_, sample_size)
  } else {
    values <- rep(list(NA), sample_size)
    values[evaluation@examples$row_id] <- evaluation@examples$predicted
    values
  }
  scores <- if (is.null(evaluation)) {
    rep(NA_real_, sample_size)
  } else {
    values <- rep(NA_real_, sample_size)
    values[evaluation@examples$row_id] <- evaluation@examples$score
    values
  }

  # Score each prediction
  failed_rows <- list()

  for (i in seq_len(sample_size)) {
    row <- sample_data[i, , drop = FALSE]
    pred <- predictions[[i]]

    score <- scores[[i]] %||% NA_real_

    # Consider failed if score is low or NA
    is_failed <- is.na(score) || score < 0.5

    if (is_failed) {
      failed_entry <- list(
        inputs = list(),
        expected = if (!is.null(output_col) && output_col %in% names(row)) {
          row[[output_col]]
        } else {
          NA_character_
        },
        predicted = pred,
        score = score
      )

      for (name in input_names) {
        if (name %in% names(row)) {
          failed_entry$inputs[[name]] <- row[[name]]
        }
      }

      failed_rows[[length(failed_rows) + 1L]] <- failed_entry
    }
  }

  # Limit to max_examples
  if (length(failed_rows) > max_examples) {
    failed_rows <- failed_rows[seq_len(max_examples)]
  }

  failed_rows
}

#' Format failed examples for the instruction generation prompt
#' @noRd
format_copro_failed_examples <- function(
  failed_examples,
  input_names,
  output_col,
  max_examples = 3L
) {
  if (length(failed_examples) == 0) {
    return("")
  }

  n_examples <- min(length(failed_examples), max_examples)
  lines <- character(n_examples)

  for (i in seq_len(n_examples)) {
    example <- failed_examples[[i]]

    input_parts <- vapply(
      names(example$inputs),
      function(name) {
        paste0(name, ": ", example$inputs[[name]])
      },
      character(1)
    )

    lines[i] <- paste(
      paste("Example", i),
      paste("  Inputs:", paste(input_parts, collapse = ", ")),
      paste("  Expected:", example$expected),
      paste("  Got:", example$predicted),
      sep = "\n"
    )
  }

  paste(lines, collapse = "\n\n")
}

copro_checkpoint_project_rows <- function(records) {
  lapply(seq_along(records), function(index) {
    record <- records[[index]]
    if (!is.list(record) || is.null(record$row_index)) {
      cli::cli_abort(
        "COPRO evaluation returned a malformed checkpoint row",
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

copro_apply_instructions <- function(
  program,
  instructions_by_path,
  is_single_root
) {
  out <- copy_module(program)
  changed <- FALSE
  for (path in names(instructions_by_path)) {
    target <- graph_target_module(out, path)
    if (
      !identical(target$signature@instructions, instructions_by_path[[path]])
    ) {
      graph_set_module_instructions(target, instructions_by_path[[path]])
      changed <- TRUE
    }
  }
  if (!is_single_root && changed) {
    module_graph_refresh_all(out)
  }
  out
}

copro_extract_failed_examples_from_rows <- function(
  rows,
  sample_data,
  output_col,
  input_names,
  max_examples = 5L
) {
  sample_size <- nrow(sample_data)
  if (sample_size == 0L || length(rows) == 0L) {
    return(list())
  }
  predictions <- rep(list(NA), sample_size)
  scores <- rep(NA_real_, sample_size)
  for (row in rows) {
    idx <- as.integer(row$row_index)
    if (!is.na(idx) && idx >= 1L && idx <= sample_size) {
      predictions[[idx]] <- row$predicted
      scores[[idx]] <- as.numeric(row$score)
    }
  }
  failed_rows <- list()
  for (i in seq_len(sample_size)) {
    row <- sample_data[i, , drop = FALSE]
    score <- scores[[i]] %||% NA_real_
    if (is.na(score) || score < 0.5) {
      failed_entry <- list(
        inputs = list(),
        expected = if (!is.null(output_col) && output_col %in% names(row)) {
          row[[output_col]]
        } else {
          NA_character_
        },
        predicted = predictions[[i]],
        score = score
      )
      for (name in input_names) {
        if (name %in% names(row)) {
          failed_entry$inputs[[name]] <- row[[name]]
        }
      }
      failed_rows[[length(failed_rows) + 1L]] <- failed_entry
    }
  }
  if (length(failed_rows) > max_examples) {
    failed_rows <- failed_rows[seq_len(max_examples)]
  }
  failed_rows
}

copro_build_generation_prompt <- function(
  current_instructions,
  failed_examples,
  input_names,
  output_col,
  module_path = NULL,
  module_signature = NULL
) {
  failed_context <- format_copro_failed_examples(
    failed_examples,
    input_names,
    output_col,
    max_examples = 3L
  )
  component_context <- if (!is.null(module_path)) {
    sig_info <- if (S7::S7_inherits(module_signature, Signature)) {
      paste0(
        "Inputs: ",
        paste(get_input_names(module_signature), collapse = ", "),
        " -> Outputs: ",
        paste(output_field_names(module_signature@output_type), collapse = ", ")
      )
    } else {
      ""
    }
    paste(
      paste0("Target component path: ", module_path),
      if (nzchar(sig_info)) paste0("Component signature: ", sig_info) else NULL,
      "",
      sep = "\n"
    )
  } else {
    ""
  }
  paste(
    "You are optimizing instructions for an LLM program.",
    "",
    component_context,
    "Current instructions:",
    "---",
    current_instructions,
    "---",
    "",
    if (nzchar(failed_context)) {
      paste(
        "The program failed on these examples:",
        failed_context,
        "",
        sep = "\n"
      )
    } else {
      ""
    },
    "Generate a NEW, IMPROVED version of the instructions.",
    "The new instructions should:",
    "- Address any failures shown above",
    "- Be clear and specific",
    "- Guide the model to produce correct outputs",
    "",
    "Return ONLY the new instruction text, nothing else.",
    sep = "\n"
  )
}

copro_checkpoint_initial_state <- function(best_instructions_by_path) {
  list(
    kind = "copro_v1",
    phase = "failure_scan",
    failure_scan = list(
      active_unit_id = "copro:failure_scan:initial",
      sample_indices = NULL,
      partial_rows = list(),
      completed = FALSE
    ),
    failed_examples = list(),
    baseline = list(
      partial_rows = list(),
      score = NA_real_,
      complete = FALSE
    ),
    best_instructions_by_path = best_instructions_by_path,
    best_score = NA_real_,
    best_complete = FALSE,
    iteration = 1L,
    iterations_completed = 0L,
    iteration_improved = FALSE,
    path_index = 1L,
    gen_cursor = list(
      next_index = 1L,
      raw_candidates = character(),
      complete = FALSE
    ),
    candidates = character(),
    candidate_index = 1L,
    active_eval_rows = list(),
    path_best_score = NA_real_,
    path_best_instructions = NULL,
    path_best_complete = FALSE,
    pending_rescan = FALSE,
    instruction_history = list()
  )
}

copro_validate_checkpoint_state <- function(state, target_paths) {
  expected_fields <- c(
    "kind",
    "phase",
    "failure_scan",
    "failed_examples",
    "baseline",
    "best_instructions_by_path",
    "best_score",
    "best_complete",
    "iteration",
    "iterations_completed",
    "iteration_improved",
    "path_index",
    "gen_cursor",
    "candidates",
    "candidate_index",
    "active_eval_rows",
    "path_best_score",
    "path_best_instructions",
    "path_best_complete",
    "pending_rescan",
    "instruction_history"
  )
  if (
    !is.list(state) ||
      !identical(names(state), expected_fields) ||
      !identical(state$kind, "copro_v1") ||
      !state$phase %in% c("failure_scan", "baseline", "search", "complete") ||
      !is.character(state$best_instructions_by_path) ||
      !identical(names(state$best_instructions_by_path), target_paths)
  ) {
    cli::cli_abort(
      "COPRO checkpoint search state is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  invisible(state)
}

copro_finalize_result <- function(
  best_program,
  teleprompter,
  target_paths,
  baseline_score,
  best_score,
  best_complete,
  iterations_completed,
  instruction_history,
  budget,
  trial_log = NULL,
  is_complete = !optimizer_budget_stopped(budget)
) {
  budget_summary <- optimizer_budget_summary(budget)
  history <- instruction_history
  history_trials <- if (length(history) == 0L) {
    tibble::tibble(
      trial_id = integer(),
      iteration = integer(),
      candidate = integer(),
      module_path = character(),
      instructions = character(),
      score = numeric(),
      complete = logical(),
      is_best = logical()
    )
  } else {
    tibble::tibble(
      trial_id = seq_along(history),
      iteration = vapply(
        history,
        function(x) as.integer(x$iteration),
        integer(1)
      ),
      candidate = vapply(
        history,
        function(x) as.integer(x$candidate %||% NA_integer_),
        integer(1)
      ),
      module_path = vapply(
        history,
        function(x) as.character(x$module_path %||% NA_character_),
        character(1)
      ),
      instructions = vapply(
        history,
        function(x) as.character(x$instructions),
        character(1)
      ),
      score = vapply(history, function(x) as.numeric(x$score), numeric(1)),
      complete = vapply(history, function(x) isTRUE(x$complete), logical(1)),
      is_best = vapply(history, function(x) isTRUE(x$is_best), logical(1))
    )
  }
  best_trial <- if (nrow(history_trials) > 0L) {
    which.max(replace(history_trials$score, is.na(history_trials$score), -Inf))
  } else {
    NULL
  }
  best_params <- if (is.null(best_trial)) {
    list()
  } else {
    list(
      iteration = history_trials$iteration[[best_trial]],
      candidate = history_trials$candidate[[best_trial]]
    )
  }
  record_optimization_result(
    best_program,
    optimizer = "COPRO",
    status = if (isTRUE(is_complete)) "completed" else "partial",
    baseline_score = baseline_score,
    best_score = best_score,
    best_trial = best_trial,
    best_params = best_params,
    trials = history_trials,
    lineage = list(iterations_completed = as.integer(iterations_completed)),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = list(
      breadth = teleprompter@breadth,
      depth = teleprompter@depth,
      init_temperature = teleprompter@init_temperature,
      target_paths = target_paths,
      best_complete = best_complete,
      baseline_complete = optimizer_budget_unit_completed(
        budget,
        "copro:baseline"
      ),
      resume_supported = TRUE,
      history = if (teleprompter@track_stats) instruction_history else NULL
    )
  )
  if (!is.null(trial_log)) {
    trial_log$save()
  }
  best_program
}

compile_copro_checkpointed <- function(
  teleprompter,
  program,
  trainset,
  valset,
  evalset,
  targets,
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
    path = "task_runtime"
  )
  prompt_runtime <- if (!is.null(teleprompter@prompt_model)) {
    optimizer_checkpoint_runtime_identity(
      teleprompter@prompt_model,
      registry = runtime_registry,
      path = "prompt_model"
    )
  } else {
    NULL
  }

  best_instructions_init <- stats::setNames(
    vapply(
      target_paths,
      function(path) {
        instr <- targets[[path]]$signature@instructions
        if (isTRUE(is_single_root) && !nzchar(instr)) {
          "Complete the task based on the given inputs."
        } else {
          instr
        }
      },
      character(1)
    ),
    target_paths
  )

  eval_options <- list(...)
  if (length(eval_options) > 0L) {
    opt_names <- names(eval_options)
    if (is.null(opt_names) || !all(nzchar(opt_names))) {
      cli::cli_abort(
        "All extra evaluation options passed through {.arg ...} to checkpointed COPRO must be named",
        class = "dsprrr_optimizer_checkpoint_unsupported"
      )
    }
    eval_options <- eval_options[order(opt_names)]
  }

  config <- list(
    schema_version = 1L,
    breadth = as.integer(teleprompter@breadth),
    depth = as.integer(teleprompter@depth),
    init_temperature = teleprompter@init_temperature,
    track_stats = isTRUE(teleprompter@track_stats),
    seed = teleprompter@seed,
    target_paths = target_paths,
    task_runtime = task_runtime,
    prompt_runtime = prompt_runtime,
    eval_options = eval_options
  )

  initial_state <- copro_checkpoint_initial_state(best_instructions_init)
  checkpoint_context <- optimizer_checkpoint_begin(
    optimizer_name = "COPRO",
    optimizer_version = 1L,
    program = program,
    data = list(trainset = trainset, valset = valset),
    metric = teleprompter@metric,
    config = config,
    control = control,
    initial_state = initial_state,
    initial_phase = "failure_scan"
  )
  if (identical(checkpoint_context$phase, "complete")) {
    return(checkpoint_context$best_program)
  }

  state <- checkpoint_context$search_state
  copro_validate_checkpoint_state(state, target_paths)
  budget <- checkpoint_context$budget
  trial_log <- teleprompter_init_trial_log(control, "COPRO")

  if (isTRUE(checkpoint_context$resumed)) {
    optimizer_checkpoint_restore_rng(checkpoint_context$rng)
  } else if (!is.null(teleprompter@seed) && !is.na(teleprompter@seed)) {
    set.seed(as.integer(teleprompter@seed))
  }

  input_names <- get_input_names(program$signature)
  output_col <- find_output_column(trainset, input_names)

  effective_best <- function() {
    best_map <- state$best_instructions_by_path
    best_score <- state$best_score
    best_complete <- isTRUE(state$best_complete)
    if (
      identical(state$phase, "search") &&
        isTRUE(state$gen_cursor$complete) &&
        state$path_index <= length(target_paths) &&
        isTRUE(state$path_best_complete) &&
        !is.na(state$path_best_score) &&
        (!best_complete ||
          is.na(best_score) ||
          state$path_best_score > best_score)
    ) {
      active_path <- target_paths[[state$path_index]]
      best_map[[active_path]] <- state$path_best_instructions
      best_score <- state$path_best_score
      best_complete <- TRUE
    }
    list(
      instructions_by_path = best_map,
      score = best_score,
      complete = best_complete
    )
  }

  current_best_program <- function(include_active_path = FALSE) {
    best_map <- if (isTRUE(include_active_path)) {
      effective_best()$instructions_by_path
    } else {
      state$best_instructions_by_path
    }
    copro_apply_instructions(
      program,
      best_map,
      is_single_root
    )
  }

  save_checkpoint <- function(
    best_prog = current_best_program(include_active_path = TRUE)
  ) {
    optimizer_checkpoint_write(
      checkpoint_context,
      phase = state$phase,
      search_state = state,
      lineage = list(
        iterations_completed = as.integer(state$iterations_completed),
        target_paths = target_paths,
        best_instructions_by_path = state$best_instructions_by_path
      ),
      best_program = best_prog
    )
    invisible(NULL)
  }

  run_failure_scan <- function(scan_program) {
    if (nrow(trainset) == 0L) {
      state$failed_examples <<- list()
      state$failure_scan$completed <<- TRUE
      return(TRUE)
    }
    if (is.null(state$failure_scan$sample_indices)) {
      sample_size <- min(20L, nrow(trainset))
      state$failure_scan$sample_indices <<- as.integer(sample(
        nrow(trainset),
        sample_size
      ))
      save_checkpoint()
    }
    sample_data <- trainset[state$failure_scan$sample_indices, , drop = FALSE]
    unit_id <- state$failure_scan$active_unit_id
    eval_res <- tryCatch(
      optimizer_eval_program(
        scan_program,
        sample_data,
        metric = teleprompter@metric,
        .llm = .llm,
        control = control,
        budget = budget,
        stage = "copro_failure_scan",
        unit_id = unit_id,
        partial_records = state$failure_scan$partial_rows,
        on_progress = function(rows, row_index, current_budget) {
          state$failure_scan$partial_rows <<- rows
          save_checkpoint()
        },
        checkpoint_projection = copro_checkpoint_project_rows
      ),
      error = function(e) {
        cli::cli_warn(
          c(
            "Failed to run predictions for identifying failed examples",
            "x" = conditionMessage(e)
          ),
          class = "dsprrr_copro_prediction_warning"
        )
        NULL
      }
    )
    if (
      !is.null(eval_res) &&
        !optimizer_budget_unit_completed(budget, unit_id) &&
        optimizer_budget_stopped(budget)
    ) {
      save_checkpoint()
      return(FALSE)
    }
    state$failed_examples <<- copro_extract_failed_examples_from_rows(
      state$failure_scan$partial_rows,
      sample_data,
      output_col = output_col,
      input_names = input_names
    )
    state$failure_scan$completed <<- TRUE
    TRUE
  }

  if (!isTRUE(checkpoint_context$resumed)) {
    save_checkpoint()
  }

  # Phase 1: Initial failure scan
  if (
    identical(state$phase, "failure_scan") && !optimizer_budget_stopped(budget)
  ) {
    if (run_failure_scan(copy_module(program))) {
      state$phase <- "baseline"
      save_checkpoint()
    }
  }

  # Phase 2: Baseline evaluation
  if (identical(state$phase, "baseline") && !optimizer_budget_stopped(budget)) {
    baseline_prog <- copy_module(program)
    baseline_eval <- optimizer_eval_program(
      baseline_prog,
      evalset,
      metric = teleprompter@metric,
      .llm = .llm,
      control = control,
      budget = budget,
      stage = "copro_baseline",
      unit_id = "copro:baseline",
      partial_records = state$baseline$partial_rows,
      on_progress = function(rows, row_index, current_budget) {
        state$baseline$partial_rows <<- rows
        save_checkpoint()
      },
      checkpoint_projection = copro_checkpoint_project_rows,
      ...
    )
    baseline_complete <- optimizer_budget_unit_completed(
      budget,
      "copro:baseline"
    )
    state$baseline$score <- baseline_eval@mean_score
    state$baseline$complete <- baseline_complete
    if (baseline_complete || !optimizer_budget_stopped(budget)) {
      state$best_score <- baseline_eval@mean_score
      state$best_complete <- baseline_complete
      state$instruction_history <- list(list(
        iteration = 0L,
        module_path = if (is_single_root) "$" else NA_character_,
        instructions = state$best_instructions_by_path[[1L]],
        score = state$best_score,
        complete = state$best_complete,
        is_best = state$best_complete
      ))
      state$phase <- "search"
      save_checkpoint()
    } else {
      save_checkpoint()
    }
  }

  # Phase 3: Coordinate ascent search
  while (
    identical(state$phase, "search") &&
      !optimizer_budget_stopped(budget) &&
      (state$iteration <= teleprompter@depth || isTRUE(state$pending_rescan))
  ) {
    if (isTRUE(state$pending_rescan)) {
      if (run_failure_scan(current_best_program())) {
        state$pending_rescan <- FALSE
        state$iteration <- as.integer(state$iteration + 1L)
        state$path_index <- 1L
        state$iteration_improved <- FALSE
        state$gen_cursor <- list(
          next_index = 1L,
          raw_candidates = character(),
          complete = FALSE
        )
        state$candidates <- character()
        state$candidate_index <- 1L
        state$active_eval_rows <- list()
        save_checkpoint()
      } else {
        break
      }
      next
    }

    iteration <- as.integer(state$iteration)
    if (
      state$path_index == 1L &&
        state$gen_cursor$next_index == 1L &&
        !isTRUE(state$gen_cursor$complete)
    ) {
      cli::cli_alert_info(
        "COPRO iteration {iteration}/{teleprompter@depth}: generating {teleprompter@breadth} candidates"
      )
    }

    while (
      state$path_index <= length(target_paths) &&
        !optimizer_budget_stopped(budget)
    ) {
      path <- target_paths[[state$path_index]]
      current_path_instructions <- state$best_instructions_by_path[[path]]
      best_prog <- current_best_program()
      target_mod <- graph_target_module(best_prog, path)

      # 3a: Generate candidates up to breadth
      if (!isTRUE(state$gen_cursor$complete)) {
        unit_prefix <- if (is_single_root) {
          paste0("copro_generation:", iteration)
        } else {
          paste0("copro_generation:", iteration, ":", path)
        }
        prompt_current_instructions <- if (nzchar(current_path_instructions)) {
          current_path_instructions
        } else {
          "Complete the task based on the given inputs."
        }
        gen_prompt <- copro_build_generation_prompt(
          current_instructions = prompt_current_instructions,
          failed_examples = state$failed_examples,
          input_names = input_names,
          output_col = output_col,
          module_path = if (is_single_root) NULL else path,
          module_signature = if (is_single_root) NULL else target_mod$signature
        )

        while (
          state$gen_cursor$next_index <= teleprompter@breadth &&
            !optimizer_budget_stopped(budget)
        ) {
          g <- as.integer(state$gen_cursor$next_index)
          gen_unit_id <- paste0(unit_prefix, ":", g)
          model <- copro_generation_chat(
            teleprompter@prompt_model %||% .llm,
            temperature = teleprompter@init_temperature,
            arg = if (!is.null(teleprompter@prompt_model)) {
              "prompt_model"
            } else {
              ".llm"
            }
          )
          generate <- \() generate_single_copro_candidate(gen_prompt, model)
          if (!is.null(model)) {
            request <- optimizer_budgeted_provider_call(
              budget = budget,
              model = model,
              stage = "copro_generation",
              unit_id = gen_unit_id,
              call = generate,
              success = function(value, condition) {
                is.null(condition) && !is.null(value) && nzchar(value)
              }
            )
            if (!isTRUE(request$started)) {
              save_checkpoint()
              break
            }
            cand_text <- request$value
          } else {
            cand_text <- generate()
            record_optimizer_outcome(
              budget,
              success = !is.null(cand_text) && nzchar(cand_text),
              stage = "copro_generation"
            )
          }

          if (!is.null(cand_text) && nzchar(cand_text)) {
            state$gen_cursor$raw_candidates <- c(
              state$gen_cursor$raw_candidates,
              cand_text
            )
          }
          state$gen_cursor$next_index <- as.integer(g + 1L)
          save_checkpoint()
        }

        if (
          state$gen_cursor$next_index <= teleprompter@breadth ||
            optimizer_budget_stopped(budget)
        ) {
          break
        }
        state$candidates <- unique(state$gen_cursor$raw_candidates)
        state$gen_cursor$complete <- TRUE
        state$candidate_index <- 1L
        state$active_eval_rows <- list()
        state$path_best_score <- if (isTRUE(state$best_complete)) {
          state$best_score
        } else {
          NA_real_
        }
        state$path_best_instructions <- current_path_instructions
        state$path_best_complete <- isTRUE(state$best_complete)
        save_checkpoint()
      }

      if (length(state$candidates) == 0L) {
        cli::cli_warn(
          "No instruction candidates generated at iteration {iteration}"
        )
        state$path_index <- as.integer(state$path_index + 1L)
        state$gen_cursor <- list(
          next_index = 1L,
          raw_candidates = character(),
          complete = FALSE
        )
        state$candidates <- character()
        state$candidate_index <- 1L
        state$active_eval_rows <- list()
        save_checkpoint()
        next
      }

      # 3b: Evaluate each deduplicated candidate for this path
      while (
        state$candidate_index <= length(state$candidates) &&
          !optimizer_budget_stopped(budget)
      ) {
        i <- as.integer(state$candidate_index)
        candidate_instructions <- state$candidates[[i]]
        if (identical(candidate_instructions, current_path_instructions)) {
          state$candidate_index <- as.integer(i + 1L)
          state$active_eval_rows <- list()
          save_checkpoint()
          next
        }

        cand_instructions_map <- state$best_instructions_by_path
        cand_instructions_map[[path]] <- candidate_instructions
        candidate_program <- copro_apply_instructions(
          program,
          cand_instructions_map,
          is_single_root
        )
        candidate_unit_id <- if (is_single_root) {
          paste0("copro:iteration:", iteration, ":candidate:", i)
        } else {
          paste0(
            "copro:iteration:",
            iteration,
            ":path:",
            path,
            ":candidate:",
            i
          )
        }

        eval_condition <- NULL
        eval_result <- tryCatch(
          optimizer_eval_program(
            candidate_program,
            evalset,
            metric = teleprompter@metric,
            .llm = .llm,
            control = control,
            budget = budget,
            stage = "copro_evaluation",
            unit_id = candidate_unit_id,
            partial_records = state$active_eval_rows,
            on_progress = function(rows, row_index, current_budget) {
              state$active_eval_rows <<- rows
              save_checkpoint()
            },
            checkpoint_projection = copro_checkpoint_project_rows,
            ...
          ),
          error = function(e) {
            eval_condition <<- e
            cli::cli_warn(
              c(
                "COPRO candidate {i}/{length(state$candidates)} evaluation failed",
                "x" = conditionMessage(e)
              ),
              class = "dsprrr_copro_eval_warning"
            )
            NULL
          }
        )

        if (is.null(eval_result)) {
          record_optimizer_outcome(
            budget,
            success = FALSE,
            stage = "copro_evaluation",
            condition = eval_condition
          )
          state$active_eval_rows <- list()
          state$candidate_index <- as.integer(i + 1L)
          save_checkpoint()
          if (optimizer_budget_stopped(budget)) {
            break
          }
          next
        }

        candidate_complete <- optimizer_budget_unit_completed(
          budget,
          candidate_unit_id
        )
        if (!candidate_complete && optimizer_budget_stopped(budget)) {
          save_checkpoint()
          break
        }

        score <- eval_result@mean_score
        if (isTRUE(teleprompter@track_stats)) {
          state$instruction_history[[
            length(state$instruction_history) + 1L
          ]] <- list(
            iteration = iteration,
            candidate = i,
            module_path = path,
            instructions = candidate_instructions,
            score = score,
            complete = candidate_complete,
            is_best = FALSE
          )
        }
        if (!is.null(trial_log) && candidate_complete) {
          trial <- create_trial(
            optimizer_name = "COPRO",
            params = list(
              iteration = iteration,
              candidate = i,
              module_path = path,
              instructions = substr(candidate_instructions, 1, 200)
            )
          )
          trial <- complete_trial(trial, eval_result)
          trial_log$add_trial(trial)
        }
        if (
          candidate_complete &&
            !is.na(score) &&
            (!isTRUE(state$path_best_complete) ||
              is.na(state$path_best_score) ||
              score > state$path_best_score)
        ) {
          state$path_best_score <- score
          state$path_best_instructions <- candidate_instructions
          state$path_best_complete <- TRUE
        }

        state$active_eval_rows <- list()
        state$candidate_index <- as.integer(i + 1L)
        save_checkpoint()
      }

      if (state$candidate_index <= length(state$candidates)) {
        break
      }

      # 3c: Commit coordinate step improvement if path beat global best
      if (
        isTRUE(state$path_best_complete) &&
          !is.na(state$path_best_score) &&
          (!isTRUE(state$best_complete) ||
            is.na(state$best_score) ||
            state$path_best_score > state$best_score)
      ) {
        prev_best_score <- state$best_score
        state$best_score <- state$path_best_score
        state$best_complete <- TRUE
        state$best_instructions_by_path[[path]] <- state$path_best_instructions
        state$iteration_improved <- TRUE
        if (isTRUE(teleprompter@track_stats)) {
          for (j in seq_along(state$instruction_history)) {
            if (
              identical(
                state$instruction_history[[j]]$instructions,
                state$path_best_instructions
              ) &&
                identical(state$instruction_history[[j]]$module_path, path) &&
                identical(state$instruction_history[[j]]$iteration, iteration)
            ) {
              state$instruction_history[[j]]$is_best <- TRUE
              break
            }
          }
        }
        from_score <- if (is.na(prev_best_score)) {
          state$baseline$score
        } else {
          prev_best_score
        }
        cli::cli_alert_success(
          "COPRO iteration {iteration}: improved score from {round(from_score, 4)} to {round(state$best_score, 4)}"
        )
      }

      state$path_index <- as.integer(state$path_index + 1L)
      state$gen_cursor <- list(
        next_index = 1L,
        raw_candidates = character(),
        complete = FALSE
      )
      state$candidates <- character()
      state$candidate_index <- 1L
      state$active_eval_rows <- list()
      save_checkpoint()
    }

    if (
      state$path_index <= length(target_paths) ||
        optimizer_budget_stopped(budget)
    ) {
      break
    }

    state$iterations_completed <- iteration
    if (isTRUE(state$iteration_improved)) {
      state$pending_rescan <- TRUE
      state$failure_scan <- list(
        active_unit_id = paste0("copro:failure_scan:iteration:", iteration),
        sample_indices = NULL,
        partial_rows = list(),
        completed = FALSE
      )
      save_checkpoint()
    } else {
      cli::cli_alert_info(
        "COPRO iteration {iteration}: no improvement (best: {round(state$best_score, 4)})"
      )
      state$iteration <- as.integer(iteration + 1L)
      state$path_index <- 1L
      state$iteration_improved <- FALSE
      save_checkpoint()
    }
  }

  completed_search <- identical(state$phase, "search") &&
    state$iteration > teleprompter@depth &&
    !isTRUE(state$pending_rescan) &&
    !optimizer_budget_stopped(budget)
  if (completed_search) {
    state$phase <- "complete"
  }

  best_summary <- effective_best()
  final_program <- copro_finalize_result(
    best_program = copro_apply_instructions(
      program,
      best_summary$instructions_by_path,
      is_single_root
    ),
    teleprompter = teleprompter,
    target_paths = target_paths,
    baseline_score = state$baseline$score,
    best_score = best_summary$score,
    best_complete = best_summary$complete,
    iterations_completed = state$iterations_completed,
    instruction_history = state$instruction_history,
    budget = budget,
    trial_log = trial_log,
    is_complete = identical(state$phase, "complete")
  )
  save_checkpoint(final_program)
  final_program
}

# Print a COPRO object through its S7 method.
print_copro <- function(x, ...) {
  cli::cli_h3("COPRO Teleprompter")

  cli::cli_text("{.field breadth}: {x@breadth}")
  cli::cli_text("{.field depth}: {x@depth}")
  cli::cli_text(
    "{.field init_temperature}: {x@init_temperature %||% 'model default'}"
  )
  cli::cli_text("{.field track_stats}: {x@track_stats}")

  if (!is.null(x@metric_threshold)) {
    cli::cli_text("{.field metric_threshold}: {x@metric_threshold}")
  }

  if (!is.null(x@seed)) {
    cli::cli_text("{.field seed}: {x@seed}")
  }

  if (!is.null(x@prompt_model)) {
    cli::cli_text("{.field prompt_model}: <provided>")
  }

  invisible(x)
}
