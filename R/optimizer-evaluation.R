# Dataset evaluation and its accounting, including resumable row execution.

optimizer_evaluate_dataset <- function(
  program,
  dataset,
  metric,
  .llm,
  control,
  epochs,
  ...
) {
  # OptimizerControl@max_errors is enforced by the optimizer outcome ledger.
  # Batch max_errors has different row-cancellation semantics and must not
  # truncate an optimizer evaluation before that ledger observes the result.
  concurrency <- concurrency_control(
    max_active = control@num_threads,
    max_errors = Inf
  )
  tryCatch(
    {
      evaluate(
        program,
        data = dataset,
        metric = metric,
        .llm = .llm,
        .concurrency = concurrency,
        .progress = control@progress,
        .return_format = "structured",
        epochs = epochs,
        ...
      )
    },
    error = function(e) {
      provider_condition <- run_provider_error_condition(e)
      if (!is.null(provider_condition)) {
        stop(provider_condition)
      }
      cli::cli_warn(
        "Evaluation failed: {conditionMessage(e)}",
        class = "dsprrr_eval_error"
      )
      # Return a result structure indicating total failure
      list(
        scores = rep(NA_real_, nrow(dataset)),
        predictions = rep(NA_character_, nrow(dataset)),
        errors = rep(conditionMessage(e), nrow(dataset)),
        mean_score = NA_real_,
        n_evaluated = 0L,
        n_errors = nrow(dataset),
        epoch_scores = NULL,
        score_std = NA_real_,
        ci_95 = c(NA_real_, NA_real_)
      )
    }
  )
}

optimizer_eval_result <- function(
  program,
  dataset,
  eval_result,
  epochs,
  start_time,
  end_time,
  input_signature
) {
  total_latency_ms <- as.numeric(difftime(
    end_time,
    start_time,
    units = "secs"
  )) *
    1000

  # Prefer the canonical per-row execution metadata returned by evaluate().
  # Traces are only a fallback: one program trace is not necessarily one
  # provider call for composite or iterative modules.
  cost_info <- extract_optimizer_usage(
    program,
    eval_result$metadata %||% NULL,
    epochs = epochs
  )

  # Build per-example tibble
  n <- nrow(dataset)
  ordered_errors <- rep(NA_character_, n)
  compact_errors <- eval_result$errors %||% character(0)
  if (length(compact_errors) == n) {
    ordered_errors <- compact_errors
  } else if (length(compact_errors) > 0L) {
    failed_rows <- which(is.na(eval_result$scores))
    assign_count <- min(length(compact_errors), length(failed_rows))
    if (assign_count > 0L) {
      ordered_errors[failed_rows[seq_len(assign_count)]] <-
        compact_errors[seq_len(assign_count)]
    }
  }

  examples <- tibble::tibble(
    row_id = seq_len(n),
    score = eval_result$scores,
    error = ordered_errors,
    predicted = eval_result$predictions,
    feedback = if (length(eval_result$feedbacks %||% character(0)) == n) {
      eval_result$feedbacks
    } else {
      rep(NA_character_, n)
    },
    program_trace = if (length(eval_result$traces %||% list()) == n) {
      eval_result$traces
    } else {
      rep(list(NULL), n)
    }
  )

  # Add input columns from dataset
  input_names <- get_input_names(input_signature)
  for (name in input_names) {
    if (name %in% names(dataset)) {
      examples[[paste0("input_", name)]] <- dataset[[name]]
    }
  }

  # Compute standard error
  valid_scores <- eval_result$scores[!is.na(eval_result$scores)]
  std_error <- if (length(valid_scores) > 1) {
    stats::sd(valid_scores) / sqrt(length(valid_scores))
  } else {
    NA_real_
  }

  # Extract epoch-specific fields if present
  epoch_count <- as.integer(epochs)
  epoch_scores_list <- if (!is.null(eval_result$epoch_scores)) {
    eval_result$epoch_scores
  } else {
    list()
  }
  score_std <- if (!is.null(eval_result$score_std)) {
    eval_result$score_std
  } else {
    NA_real_
  }
  ci_values <- if (!is.null(eval_result$ci_95)) {
    eval_result$ci_95
  } else {
    c(NA_real_, NA_real_)
  }

  EvalResult(
    examples = examples,
    mean_score = eval_result$mean_score,
    std_error = std_error,
    n_evaluated = as.integer(eval_result$n_evaluated),
    n_errors = as.integer(eval_result$n_errors),
    input_tokens = as.integer(cost_info$tokens_in),
    output_tokens = as.integer(cost_info$tokens_out),
    total_tokens = as.integer(cost_info$total_tokens),
    total_cost = cost_info$total_cost,
    provider_calls = as.integer(cost_info$provider_calls),
    metric_calls = as.integer(cost_info$metric_calls),
    provider_usage_unknown = cost_info$provider_usage_unknown,
    token_usage_unknown = cost_info$token_usage_unknown,
    total_latency_ms = total_latency_ms,
    start_time = start_time,
    end_time = end_time,
    epochs = epoch_count,
    epoch_scores = epoch_scores_list,
    score_std = score_std,
    ci_lower = ci_values[1],
    ci_upper = ci_values[2],
    trace_context = eval_result$trace_context %||% current_trace_context()
  )
}

optimizer_usage_scalar <- function(value, integer = FALSE) {
  if (
    is.null(value) ||
      length(value) != 1L ||
      !is.numeric(value) ||
      is.na(value) ||
      !is.finite(value) ||
      value < 0
  ) {
    return(if (integer) NA_integer_ else NA_real_)
  }
  if (integer) as.integer(value) else as.numeric(value)
}

optimizer_usage_sum <- function(values, integer = FALSE) {
  values <- unlist(values, use.names = FALSE)
  if (length(values) == 0L) {
    return(if (integer) 0L else 0)
  }
  if (anyNA(values)) {
    return(if (integer) NA_integer_ else NA_real_)
  }
  total <- sum(values)
  if (integer) as.integer(total) else total
}

optimizer_metadata_provider_calls <- function(program, metadata) {
  if ("provider_calls" %in% names(metadata)) {
    return(optimizer_usage_scalar(
      metadata$provider_calls,
      integer = TRUE
    ))
  }

  if (inherits(program, "FlexModule")) {
    predictor_calls <- optimizer_usage_scalar(
      metadata$predictor_calls,
      integer = TRUE
    )
    step_metadata <- metadata$steps %||% list()
    if (
      is.na(predictor_calls) ||
        length(step_metadata) != predictor_calls
    ) {
      return(predictor_calls)
    }
    calls <- vapply(
      step_metadata,
      function(step) {
        item <- step$metadata %||% list()
        if ("provider_calls" %in% names(item)) {
          return(optimizer_usage_scalar(
            item$provider_calls,
            integer = TRUE
          ))
        }
        if (identical(item$cache %||% "unknown", "hit")) 0L else 1L
      },
      integer(1)
    )
    return(optimizer_usage_sum(calls, integer = TRUE))
  }

  if (identical(class(program)[1L], "PredictModule")) {
    cache_status <- metadata$cache %||% "unknown"
    if (identical(cache_status, "hit")) {
      return(0L)
    }
    # The base Predict batch/scalar path invokes exactly one structured Chat
    # request. Specialized subclasses are handled below as unknown unless they
    # report an explicit count.
    return(1L)
  }

  if (inherits(program, "PipelineModule")) {
    step_metadata <- metadata$step_metadata %||%
      metadata$aggregated$step_metadata %||%
      list()
    if (length(step_metadata) != length(program$steps)) {
      return(NA_integer_)
    }
    calls <- vapply(
      seq_along(program$steps),
      function(i) {
        optimizer_metadata_provider_calls(
          program$steps[[i]]@module,
          step_metadata[[i]]
        )
      },
      integer(1)
    )
    return(optimizer_usage_sum(calls, integer = TRUE))
  }

  if (inherits(program, "FnModule") && is.null(metadata$model)) {
    return(0L)
  }

  NA_integer_
}

optimizer_metadata_usage <- function(program, metadata) {
  if (!is.list(metadata)) {
    return(list(
      tokens_in = NA_integer_,
      tokens_out = NA_integer_,
      total_tokens = NA_integer_,
      total_cost = NA_real_,
      provider_calls = NA_integer_
    ))
  }

  provider_calls <- optimizer_metadata_provider_calls(program, metadata)
  if (identical(metadata$cache %||% NULL, "hit")) {
    return(list(
      tokens_in = 0L,
      tokens_out = 0L,
      total_tokens = 0L,
      total_cost = 0,
      provider_calls = provider_calls
    ))
  }

  tokens_in <- optimizer_usage_scalar(metadata$input_tokens, integer = TRUE)
  tokens_out <- optimizer_usage_scalar(metadata$output_tokens, integer = TRUE)
  total_tokens <- optimizer_usage_scalar(metadata$total_tokens, integer = TRUE)
  total_cost <- optimizer_usage_scalar(metadata$cost, integer = FALSE)

  if (inherits(program, "PipelineModule")) {
    step_metadata <- metadata$step_metadata %||%
      metadata$aggregated$step_metadata %||%
      list()
    if (length(step_metadata) == length(program$steps)) {
      step_rows <- lapply(
        seq_along(program$steps),
        function(i) {
          optimizer_metadata_usage(
            program$steps[[i]]@module,
            step_metadata[[i]]
          )
        }
      )
      if (is.na(tokens_in)) {
        tokens_in <- optimizer_usage_sum(
          lapply(step_rows, `[[`, "tokens_in"),
          integer = TRUE
        )
      }
      if (is.na(tokens_out)) {
        tokens_out <- optimizer_usage_sum(
          lapply(step_rows, `[[`, "tokens_out"),
          integer = TRUE
        )
      }
      if (is.na(total_tokens)) {
        total_tokens <- optimizer_usage_sum(
          lapply(step_rows, `[[`, "total_tokens"),
          integer = TRUE
        )
      }
      if (is.na(total_cost)) {
        total_cost <- optimizer_usage_sum(lapply(step_rows, `[[`, "total_cost"))
      }
    }
  }

  if (is.na(total_tokens) && !anyNA(c(tokens_in, tokens_out))) {
    total_tokens <- tokens_in + tokens_out
  }

  list(
    tokens_in = tokens_in,
    tokens_out = tokens_out,
    total_tokens = total_tokens,
    total_cost = total_cost,
    provider_calls = provider_calls
  )
}

# Extract only usage that can be proved from canonical current-call metadata.
# Ambiguous provider or token usage is represented explicitly rather than as 0.
extract_optimizer_usage <- function(program, metadata, epochs = 1L) {
  if (is.list(metadata) && length(metadata) > 0L && epochs == 1L) {
    rows <- lapply(metadata, function(item) {
      optimizer_metadata_usage(program, item)
    })
    tokens_in <- optimizer_usage_sum(
      lapply(rows, `[[`, "tokens_in"),
      integer = TRUE
    )
    tokens_out <- optimizer_usage_sum(
      lapply(rows, `[[`, "tokens_out"),
      integer = TRUE
    )
    total_tokens <- optimizer_usage_sum(
      lapply(rows, `[[`, "total_tokens"),
      integer = TRUE
    )
    total_cost <- optimizer_usage_sum(lapply(rows, `[[`, "total_cost"))
    provider_calls <- optimizer_usage_sum(
      lapply(rows, `[[`, "provider_calls"),
      integer = TRUE
    )
    metric_calls <- sum(vapply(
      metadata,
      function(item) {
        !optimizer_error_present(item$error %||% NULL)
      },
      logical(1)
    ))

    return(list(
      tokens_in = tokens_in,
      tokens_out = tokens_out,
      total_tokens = total_tokens,
      total_cost = total_cost,
      provider_calls = provider_calls,
      metric_calls = as.integer(metric_calls),
      provider_usage_unknown = is.na(provider_calls),
      token_usage_unknown = anyNA(c(tokens_in, tokens_out, total_tokens))
    ))
  }

  fallback <- extract_cost_from_module(program)
  list(
    tokens_in = fallback$tokens_in,
    tokens_out = fallback$tokens_out,
    total_tokens = fallback$total_tokens,
    total_cost = fallback$total_cost,
    provider_calls = NA_integer_,
    metric_calls = NA_integer_,
    provider_usage_unknown = TRUE,
    token_usage_unknown = anyNA(c(
      fallback$tokens_in,
      fallback$tokens_out,
      fallback$total_tokens
    ))
  )
}

optimizer_min_provider_calls <- function(program) {
  # System One sends all questions in a single request for each row.
  if (inherits(program, "SystemOneModule")) {
    return(1L)
  }
  if (inherits(program, "FnModule")) {
    return(0L)
  }
  if (inherits(program, "FlexModule")) {
    return(flex_predictor_call_count(program))
  }
  if (inherits(program, "PipelineModule")) {
    calls <- vapply(
      program$steps,
      function(step) {
        optimizer_min_provider_calls(step@module)
      },
      integer(1)
    )
    return(sum(calls))
  }
  if (inherits(program, "MultiChainComparisonModule")) {
    return(as.integer(program$M + 1L))
  }
  if (inherits(program, "ReActModule")) {
    return(2L)
  }
  # All other current optimizer-supported Module implementations perform at
  # least one provider operation. Exact postflight counts still come only from
  # canonical metadata; this is a conservative preflight lower bound.
  1L
}

optimizer_eval_usage <- function(eval_result) {
  list(
    metric_calls = if (is.na(eval_result@metric_calls)) {
      NA_integer_
    } else {
      eval_result@metric_calls
    },
    provider_calls = if (isTRUE(eval_result@provider_usage_unknown)) {
      NA_integer_
    } else {
      eval_result@provider_calls
    },
    input_tokens = if (isTRUE(eval_result@token_usage_unknown)) {
      NA_integer_
    } else {
      eval_result@input_tokens
    },
    output_tokens = if (isTRUE(eval_result@token_usage_unknown)) {
      NA_integer_
    } else {
      eval_result@output_tokens
    },
    total_tokens = if (isTRUE(eval_result@token_usage_unknown)) {
      NA_integer_
    } else {
      eval_result@total_tokens
    },
    known_cost = eval_result@total_cost
  )
}

optimizer_forward_output <- function(result) {
  if (
    is.data.frame(result) &&
      "output" %in% names(result) &&
      nrow(result) > 0L
  ) {
    return(result$output[[1L]])
  }
  result
}

optimizer_forward_usage <- function(program, result) {
  metadata <- if (
    is.data.frame(result) &&
      "metadata" %in% names(result) &&
      nrow(result) > 0L
  ) {
    result$metadata[[1L]]
  } else {
    NULL
  }
  usage <- optimizer_metadata_usage(program, metadata)
  list(
    provider_calls = usage$provider_calls,
    input_tokens = usage$tokens_in,
    output_tokens = usage$tokens_out,
    total_tokens = usage$total_tokens,
    known_cost = usage$total_cost
  )
}

optimizer_unknown_provider_usage <- function() {
  list(
    provider_calls = NA_integer_,
    input_tokens = NA_integer_,
    output_tokens = NA_integer_,
    total_tokens = NA_integer_,
    known_cost = NA_real_
  )
}

# Run one direct optimizer-side Chat request as a bounded work unit. A direct
# request is one known provider call, but token/cost usage is only known when a
# verified Chat turn delta exposes it.
optimizer_budgeted_provider_call <- function(
  budget,
  model,
  stage,
  unit_id,
  call,
  success = function(value, condition) is.null(condition),
  work_unit = "optimizer_provider_call"
) {
  optimizer_budget_validate_stage(stage)
  if (!is.function(call) || !is.function(success)) {
    cli::cli_abort(
      "{.arg call} and {.arg success} must be functions",
      class = "dsprrr_optimizer_invariant_error"
    )
  }
  if (is.null(model)) {
    return(list(started = FALSE, value = NULL, condition = NULL))
  }
  model <- assert_ellmer_chat(model, arg = "model")
  if (
    !optimizer_budget_preflight(
      budget,
      stage = stage,
      planned = list(
        provider_calls = 1L,
        input_tokens = 1L,
        output_tokens = 1L,
        total_tokens = 1L
      ),
      unit_id = unit_id,
      work_unit = work_unit,
      max_started = 0L
    )
  ) {
    return(list(started = FALSE, value = NULL, condition = NULL))
  }

  turns_before <- batch_chat_turns(model)
  condition <- NULL
  value <- tryCatch(
    call(),
    error = function(e) {
      condition <<- e
      NULL
    }
  )
  metadata <- chat_usage_metadata(model, turns_before = turns_before)
  record_optimizer_usage(
    budget,
    list(
      provider_calls = 1L,
      input_tokens = metadata$input_tokens,
      output_tokens = metadata$output_tokens,
      total_tokens = metadata$total_tokens,
      known_cost = metadata$cost
    ),
    stage = stage,
    unit_id = unit_id,
    work_unit = work_unit,
    max_started = 1L
  )
  record_optimizer_outcome(
    budget,
    success = isTRUE(success(value, condition)),
    stage = stage,
    condition = condition
  )
  optimizer_budget_complete_unit(budget, unit_id)
  list(started = TRUE, value = value, condition = condition)
}

optimizer_eval_row_record <- function(eval_result, row_index) {
  example <- eval_result@examples[1L, , drop = FALSE]
  raw_score <- as.numeric(example$score[[1L]] %||% NA_real_)
  row_mean <- as.numeric(eval_result@mean_score %||% NA_real_)
  record <- list(
    row_index = as.integer(row_index),
    score = raw_score,
    error = as.character(example$error[[1L]] %||% NA_character_),
    predicted = if ("predicted" %in% names(example)) {
      example$predicted[[1L]]
    } else {
      NA
    },
    feedback = as.character(example$feedback[[1L]] %||% NA_character_),
    program_trace = if ("program_trace" %in% names(example)) {
      example$program_trace[[1L]]
    } else {
      NULL
    },
    input_tokens = eval_result@input_tokens,
    output_tokens = eval_result@output_tokens,
    total_tokens = eval_result@total_tokens,
    total_cost = eval_result@total_cost,
    provider_calls = eval_result@provider_calls,
    metric_calls = eval_result@metric_calls,
    provider_usage_unknown = eval_result@provider_usage_unknown,
    tokens_unknown = eval_result@token_usage_unknown,
    latency_ms = eval_result@total_latency_ms
  )
  if ("error_class" %in% names(example)) {
    record$error_class <- as.character(
      example$error_class[[1L]] %||% NA_character_
    )
  }
  if (is.na(raw_score) && !is.na(row_mean) && row_mean != 0) {
    record$mean_score <- row_mean
  }
  record
}

optimizer_eval_checkpoint_records <- function(records, project = NULL) {
  if (length(records) > 1L) {
    row_idx <- vapply(
      records,
      function(record) {
        if (is.list(record) && !is.null(record$row_index)) {
          as.integer(record$row_index)
        } else {
          NA_integer_
        }
      },
      integer(1)
    )
    if (!anyNA(row_idx)) {
      records <- records[order(row_idx)]
    }
  }
  if (is.function(project)) {
    projected <- project(records)
    if (!is.list(projected) || length(projected) != length(records)) {
      cli::cli_abort(
        "Optimizer row projection must return one record per evaluation row",
        class = "dsprrr_optimizer_checkpoint_unsafe_value"
      )
    }
    return(optimizer_checkpoint_sanitize(
      projected,
      "progress.evaluation_rows"
    ))
  }

  lapply(records, function(record) {
    record$predicted <- NULL
    # Raw trace events can contain prompts and model responses. They are useful
    # during live optimization, but never belong in resumable checkpoints.
    record$program_trace <- NULL
    record
  })
}

optimizer_eval_restore_records <- function(records) {
  if (is.null(records)) {
    return(list())
  }
  if (!is.list(records)) {
    cli::cli_abort(
      "Partial optimizer evaluation state must be a list",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  lapply(records, function(record) {
    if (!is.list(record) || is.null(record$row_index)) {
      cli::cli_abort(
        "Partial optimizer row state is malformed",
        class = "dsprrr_optimizer_checkpoint_malformed"
      )
    }
    if (!"predicted" %in% names(record)) {
      record["predicted"] <- list(NA)
    }
    record$program_trace <- record$program_trace %||% NULL
    record
  })
}

optimizer_eval_known_sum <- function(records, field, integer = FALSE) {
  values <- vapply(
    records,
    function(record) {
      value <- record[[field]]
      if (is.null(value) || length(value) != 1L) NA_real_ else as.numeric(value)
    },
    numeric(1)
  )
  if (length(values) == 0L || anyNA(values)) {
    return(if (integer) NA_integer_ else NA_real_)
  }
  if (integer) as.integer(sum(values)) else sum(values)
}

optimizer_combine_eval_records <- function(
  records,
  dataset,
  input_signature = NULL
) {
  if (length(records) == 0L) {
    return(EvalResult(
      examples = tibble::tibble(),
      mean_score = NA_real_,
      n_evaluated = 0L,
      n_errors = 0L,
      trace_context = current_trace_context()
    ))
  }
  order_index <- order(vapply(records, `[[`, integer(1), "row_index"))
  records <- records[order_index]
  row_indices <- vapply(records, `[[`, integer(1), "row_index")
  scores <- vapply(records, function(record) record$score, numeric(1))
  errors <- vapply(
    records,
    function(record) {
      record$error %||% NA_character_
    },
    character(1)
  )
  feedback <- vapply(
    records,
    function(record) {
      record$feedback %||% NA_character_
    },
    character(1)
  )
  predictions <- lapply(records, `[[`, "predicted")
  traces <- lapply(records, `[[`, "program_trace")
  examples <- tibble::tibble(
    row_id = row_indices,
    score = scores,
    error = errors,
    predicted = predictions,
    feedback = feedback,
    program_trace = traces
  )
  if (
    any(vapply(
      records,
      function(record) !is.null(record$error_class),
      logical(1)
    ))
  ) {
    examples$error_class <- vapply(
      records,
      function(record) record$error_class %||% NA_character_,
      character(1)
    )
  }
  input_names <- if (!is.null(input_signature)) {
    intersect(get_input_names(input_signature), names(dataset))
  } else {
    names(dataset)
  }
  for (name in input_names) {
    examples[[paste0("input_", name)]] <- dataset[[name]][row_indices]
  }
  valid_scores <- scores[!is.na(scores)]
  std_error <- if (length(valid_scores) > 1L) {
    stats::sd(valid_scores) / sqrt(length(valid_scores))
  } else {
    NA_real_
  }
  provider_unknown <- any(vapply(
    records,
    function(record) {
      isTRUE(record$provider_usage_unknown)
    },
    logical(1)
  ))
  token_unknown <- any(vapply(
    records,
    function(record) {
      isTRUE(record$tokens_unknown)
    },
    logical(1)
  ))
  total_cost <- optimizer_eval_known_sum(records, "total_cost")
  provider_calls <- optimizer_eval_known_sum(
    records,
    "provider_calls",
    integer = TRUE
  )
  metric_calls <- optimizer_eval_known_sum(
    records,
    "metric_calls",
    integer = TRUE
  )

  effective_scores <- vapply(
    records,
    function(record) {
      if (!is.null(record$mean_score) && !is.na(record$mean_score)) {
        as.numeric(record$mean_score)
      } else {
        as.numeric(record$score)
      }
    },
    numeric(1)
  )

  EvalResult(
    examples = examples,
    mean_score = failure_adjusted_mean(effective_scores),
    std_error = std_error,
    n_evaluated = as.integer(sum(!is.na(scores))),
    n_errors = as.integer(sum(is.na(scores))),
    input_tokens = optimizer_eval_known_sum(
      records,
      "input_tokens",
      integer = TRUE
    ),
    output_tokens = optimizer_eval_known_sum(
      records,
      "output_tokens",
      integer = TRUE
    ),
    total_tokens = optimizer_eval_known_sum(
      records,
      "total_tokens",
      integer = TRUE
    ),
    total_cost = total_cost,
    provider_calls = provider_calls,
    metric_calls = metric_calls,
    provider_usage_unknown = provider_unknown || is.na(provider_calls),
    token_usage_unknown = token_unknown,
    total_latency_ms = optimizer_eval_known_sum(records, "latency_ms"),
    trace_context = current_trace_context()
  )
}

optimizer_budget_requires_row_units <- function(budget) {
  limits <- budget$limits[c(
    "max_metric_calls",
    "max_provider_calls",
    "max_input_tokens",
    "max_output_tokens",
    "max_total_tokens",
    "max_cost",
    "max_elapsed_seconds"
  )]
  !all(vapply(limits, is.null, logical(1)))
}

# Evaluate one candidate with the whole-evaluation path when
# no fine-grained resource cap is active. Any metric/provider/token/cost/time cap
# switches to row units so its only postflight overshoot is one started row.
optimizer_eval_candidate <- function(
  program,
  dataset,
  metric,
  .llm = NULL,
  control = NULL,
  budget = NULL,
  stage,
  unit_id,
  ...
) {
  control <- control %||% optimizer_control()
  budget <- budget %||% new_optimizer_budget(control)
  if (optimizer_budget_requires_row_units(budget)) {
    return(optimizer_eval_program(
      program,
      dataset,
      metric,
      .llm = .llm,
      control = control,
      budget = budget,
      stage = stage,
      unit_id = unit_id,
      ...
    ))
  }
  if (
    !optimizer_budget_preflight(
      budget,
      stage = stage,
      planned = list(trials = 1L),
      unit_id = unit_id,
      work_unit = "optimizer_trial",
      max_started = 0L,
      planned_outcomes = max(1L, nrow(dataset))
    )
  ) {
    return(EvalResult(trace_context = current_trace_context()))
  }
  result <- eval_program(
    program,
    dataset,
    metric,
    .llm = .llm,
    control = control,
    ...
  )
  record_optimizer_usage(
    budget,
    optimizer_eval_usage(result),
    stage = stage,
    unit_id = unit_id,
    work_unit = "evaluation_dataset",
    max_started = 1L
  )
  record_eval_result_outcomes(budget, result, stage)
  optimizer_budget_count_trial(budget, stage, unit_id)
  optimizer_budget_complete_unit(budget, unit_id)
  result
}

optimizer_clone_program_leaf_chats <- function(program) {
  graph <- module_leaf_nodes(program, cycles = "error")
  for (module in graph$module) {
    chat <- tryCatch(module$chat, error = function(error) NULL)
    if (!is.null(chat)) {
      module$chat <- clone_ellmer_chat(
        chat,
        arg = "module$chat",
        reset_turns = TRUE
      )
    }
  }
  program
}

# Evaluate one optimizer candidate in row-sized work units. The maximum
# postflight overshoot is therefore the usage of one already-started evaluation
# row in the current sequential implementation. When the shared concurrency
# contract supplies `effective_workers`, callers may raise `max_started` to that
# exact value without changing ledger semantics.
optimizer_eval_program <- function(
  program,
  dataset,
  metric,
  .llm = NULL,
  control = NULL,
  budget,
  stage,
  unit_id,
  partial_records = list(),
  on_progress = NULL,
  checkpoint_projection = NULL,
  clone_program_per_row = FALSE,
  row_indices = NULL,
  complete_unit = TRUE,
  ...
) {
  if (is.null(control)) {
    control <- optimizer_control()
  }
  if (!is.data.frame(dataset)) {
    cli::cli_abort("{.arg dataset} must be a data frame")
  }
  if (
    !is.logical(clone_program_per_row) ||
      length(clone_program_per_row) != 1L ||
      is.na(clone_program_per_row)
  ) {
    cli::cli_abort(
      "{.arg clone_program_per_row} must be TRUE or FALSE",
      class = "dsprrr_optimizer_checkpoint_config_error"
    )
  }
  if (!is.null(checkpoint_projection) && !is.function(checkpoint_projection)) {
    cli::cli_abort(
      "{.arg checkpoint_projection} must be a function or NULL",
      class = "dsprrr_optimizer_checkpoint_config_error"
    )
  }
  optimizer_budget_validate_stage(stage)
  records <- optimizer_eval_restore_records(partial_records)
  if (length(records) == 0L) {
    can_start <- optimizer_budget_preflight(
      budget,
      stage,
      planned = list(trials = 1L),
      unit_id = unit_id,
      work_unit = "optimizer_trial",
      max_started = 0L
    )
    if (!can_start) {
      return(optimizer_combine_eval_records(records, dataset))
    }
  }

  dots <- list(...)
  epochs <- if (
    is.numeric(dots$epochs) &&
      length(dots$epochs) == 1L &&
      !is.na(dots$epochs) &&
      dots$epochs > 1
  ) {
    as.integer(dots$epochs)
  } else {
    1L
  }
  multi_epoch <- epochs > 1L
  single_epoch_dots <- dots
  single_epoch_dots$epochs <- NULL

  evaluate_row <- function(program, row, llm, control, index) {
    if (!multi_epoch) {
      return(eval_program(
        program,
        row,
        metric,
        .llm = llm,
        control = control,
        .trace_row_ids = index,
        ...
      ))
    }

    epoch_evals <- vector("list", epochs)
    epoch_scores <- rep(NA_real_, epochs)
    epoch_errors <- rep(NA_character_, epochs)
    for (ep in seq_len(epochs)) {
      epoch_scope <- if (ep > 1L) paste0("epoch-", ep) else NULL
      # Start each epoch with the caller's history. copy_module() already
      # clones attached Chats, so resetting the leaves would erase it.
      ep_llm <- if (!is.null(llm)) batch_chat_copy(llm, "evaluation epoch")
      ep_prog <- if (is.null(llm)) copy_module(program) else program
      ep_res <- with_rollout_scope(
        epoch_scope,
        do.call(
          eval_program,
          c(
            list(
              program = ep_prog,
              dataset = row,
              metric = metric,
              .llm = ep_llm,
              control = control,
              .trace_row_ids = index,
              .trace_epoch = list(index = ep, total = epochs),
              epochs = 1L
            ),
            single_epoch_dots
          )
        )
      )
      epoch_evals[[ep]] <- ep_res
      if (nrow(ep_res@examples) >= 1L) {
        epoch_scores[[ep]] <- as.numeric(
          ep_res@examples$score[[1L]] %||% NA_real_
        )
        epoch_errors[[ep]] <- as.character(
          ep_res@examples$error[[1L]] %||% NA_character_
        )
      }
    }

    last_res <- epoch_evals[[epochs]]
    diag_score <- if (anyNA(epoch_scores)) NA_real_ else mean(epoch_scores)
    non_na_errors <- epoch_errors[!is.na(epoch_errors) & nzchar(epoch_errors)]
    combined_error <- if (length(non_na_errors) > 0L) {
      paste(unique(non_na_errors), collapse = "; ")
    } else {
      NA_character_
    }
    ex <- if (nrow(last_res@examples) >= 1L) {
      last_res@examples[1L, , drop = FALSE]
    } else {
      tibble::tibble(
        row_id = as.integer(index),
        score = diag_score,
        error = combined_error,
        predicted = list(NA),
        feedback = NA_character_,
        program_trace = list(NULL)
      )
    }
    ex$score <- diag_score
    ex$error <- combined_error

    sum_known <- function(vals, integer = FALSE) {
      if (length(vals) == 0L || anyNA(vals)) {
        return(if (integer) NA_integer_ else NA_real_)
      }
      if (integer) as.integer(sum(vals)) else sum(vals)
    }
    in_tok <- sum_known(
      vapply(epoch_evals, function(r) r@input_tokens, integer(1)),
      integer = TRUE
    )
    out_tok <- sum_known(
      vapply(epoch_evals, function(r) r@output_tokens, integer(1)),
      integer = TRUE
    )
    tot_tok <- sum_known(
      vapply(epoch_evals, function(r) r@total_tokens, integer(1)),
      integer = TRUE
    )
    tot_cost <- sum_known(
      vapply(epoch_evals, function(r) r@total_cost, numeric(1))
    )
    prov_calls <- sum_known(
      vapply(epoch_evals, function(r) r@provider_calls, integer(1)),
      integer = TRUE
    )
    met_calls <- sum_known(
      vapply(epoch_evals, function(r) r@metric_calls, integer(1)),
      integer = TRUE
    )
    lat_ms <- sum_known(
      vapply(epoch_evals, function(r) r@total_latency_ms, numeric(1))
    )
    prov_unknown <- any(vapply(
      epoch_evals,
      function(r) isTRUE(r@provider_usage_unknown),
      logical(1)
    ))
    tok_unknown <- any(vapply(
      epoch_evals,
      function(r) isTRUE(r@token_usage_unknown),
      logical(1)
    ))

    EvalResult(
      examples = ex,
      mean_score = failure_adjusted_mean(epoch_scores),
      n_evaluated = as.integer(!is.na(diag_score)),
      n_errors = as.integer(is.na(diag_score)),
      input_tokens = in_tok,
      output_tokens = out_tok,
      total_tokens = tot_tok,
      total_cost = tot_cost,
      provider_calls = prov_calls,
      metric_calls = met_calls,
      provider_usage_unknown = prov_unknown || is.na(prov_calls),
      token_usage_unknown = tok_unknown,
      total_latency_ms = lat_ms,
      trace_context = current_trace_context()
    )
  }
  records <- optimizer_eval_rows(
    program,
    dataset,
    .llm,
    control,
    budget,
    stage,
    unit_id,
    records,
    on_progress,
    checkpoint_projection,
    clone_program_per_row,
    evaluate_row,
    row_indices = row_indices,
    allow_chunking = !isTRUE(multi_epoch)
  )
  optimizer_eval_finish(
    records,
    dataset,
    budget,
    stage,
    unit_id,
    on_progress,
    checkpoint_projection,
    row_indices = row_indices,
    complete_unit = complete_unit
  )
}

optimizer_eval_split_integer <- function(total, n) {
  if (is.na(total) || n <= 0L) {
    return(rep(NA_integer_, n))
  }
  total <- as.integer(total)
  base <- total %/% n
  rem <- total %% n
  out <- rep(as.integer(base), n)
  if (rem > 0L) {
    out[seq_len(rem)] <- out[seq_len(rem)] + 1L
  }
  out
}

optimizer_eval_split_double <- function(total, n) {
  if (is.na(total) || n <= 0L) {
    return(rep(NA_real_, n))
  }
  rep(as.numeric(total) / n, n)
}

optimizer_eval_chunk_records <- function(eval_result, row_indices) {
  n <- length(row_indices)
  examples <- eval_result@examples
  in_tok <- optimizer_eval_split_integer(eval_result@input_tokens, n)
  out_tok <- optimizer_eval_split_integer(eval_result@output_tokens, n)
  tot_tok <- optimizer_eval_split_integer(eval_result@total_tokens, n)
  tot_cost <- optimizer_eval_split_double(eval_result@total_cost, n)
  prov_calls <- optimizer_eval_split_integer(eval_result@provider_calls, n)
  met_calls <- optimizer_eval_split_integer(eval_result@metric_calls, n)
  lat_ms <- optimizer_eval_split_double(eval_result@total_latency_ms, n)
  has_pred <- "predicted" %in% names(examples)
  has_trace <- "program_trace" %in% names(examples)
  has_err_class <- "error_class" %in% names(examples)

  lapply(seq_len(n), function(pos) {
    record <- list(
      row_index = as.integer(row_indices[[pos]]),
      score = as.numeric(examples$score[[pos]] %||% NA_real_),
      error = as.character(examples$error[[pos]] %||% NA_character_),
      predicted = if (has_pred) examples$predicted[[pos]] else NA,
      feedback = as.character(examples$feedback[[pos]] %||% NA_character_),
      program_trace = if (has_trace) examples$program_trace[[pos]] else NULL,
      input_tokens = in_tok[[pos]],
      output_tokens = out_tok[[pos]],
      total_tokens = tot_tok[[pos]],
      total_cost = tot_cost[[pos]],
      provider_calls = prov_calls[[pos]],
      metric_calls = met_calls[[pos]],
      provider_usage_unknown = eval_result@provider_usage_unknown,
      tokens_unknown = eval_result@token_usage_unknown,
      latency_ms = lat_ms[[pos]]
    )
    if (has_err_class) {
      record$error_class <- as.character(
        examples$error_class[[pos]] %||% NA_character_
      )
    }
    record
  })
}

optimizer_eval_effective_threads <- function(program, dataset, .llm, control) {
  requested <- as.integer(control@num_threads %||% 1L)
  if (is.na(requested) || requested <= 1L) {
    return(1L)
  }

  # Only plain PredictModule, FlexModule, and factory-interpreter RLMModule
  # support concurrent multi-row batch execution in run_dataset() / run().
  is_plain_predict <- identical(class(program)[1L], "PredictModule")
  is_flex <- inherits(program, "FlexModule")
  is_factory_rlm <- inherits(program, "RLMModule") &&
    isTRUE(tryCatch(factory_interpreter_module(program), error = function(e) {
      FALSE
    }))
  if (!is_plain_predict && !is_flex && !is_factory_rlm) {
    return(1L)
  }

  flex_step_predictor <- NULL
  if (is_flex) {
    if (identical(program$source_format, "r")) {
      return(1L)
    }
    plan <- tryCatch(flex_execution_plan(program), error = function(e) NULL)
    if (is.null(plan) || length(plan$steps) > 1L) {
      return(1L)
    }
    if (length(plan$steps) == 1L) {
      step <- plan$steps[[1L]]
      flex_step_predictor <- tryCatch(
        construct_module_kind(
          kind = step$primitive,
          signature = step$signature,
          config = flex_predictor_config(program$config)
        ),
        error = function(e) NULL
      )
      if (is.null(flex_step_predictor)) {
        return(1L)
      }
      step_inputs <- get_input_names(flex_step_predictor$signature)
      step_provided <- intersect(step_inputs, names(step$bindings %||% list()))
      if (
        !identical(class(flex_step_predictor)[1L], "PredictModule") ||
          length(module_decisions(flex_step_predictor)) > 0L ||
          length(module_expected_fields(flex_step_predictor)) > 0L ||
          length(step_provided) == 0L ||
          any(
            step_provided %in% module_collection_fields(flex_step_predictor)
          ) ||
          !tryCatch(
            {
              assert_native_reasoning_batch_supported(flex_step_predictor)
              TRUE
            },
            error = function(e) FALSE
          )
      ) {
        return(1L)
      }
    }
  }

  if (is_plain_predict) {
    if (length(module_decisions(program)) > 0L) {
      return(1L)
    }
    if (
      !tryCatch(
        {
          assert_native_reasoning_batch_supported(program)
          TRUE
        },
        error = function(e) FALSE
      )
    ) {
      return(1L)
    }
    if (length(module_expected_fields(program)) > 0L) {
      return(1L)
    }
    declared_names <- get_input_names(program$signature)
    provided_names <- intersect(declared_names, names(dataset))
    if (
      length(provided_names) == 0L ||
        any(provided_names %in% module_collection_fields(program))
    ) {
      return(1L)
    }
  }

  runtime_chat <- tryCatch(
    resolve_dataset_row_chat(program, .llm),
    error = function(e) .llm
  )
  runtime <- tryCatch(
    normalize_concurrency_runtime(
      concurrency_control(max_active = requested, max_errors = Inf),
      .llm = .llm,
      .chat = runtime_chat
    ),
    error = function(e) NULL
  )
  if (is.null(runtime)) {
    return(1L)
  }
  if (is_factory_rlm) {
    runtime <- tryCatch(
      normalize_factory_interpreter_batch_runtime(
        runtime,
        explicit_llm = !is.null(.llm)
      ),
      error = function(e) NULL
    )
    if (is.null(runtime)) {
      return(1L)
    }
  }
  batch_predict_module <- if (is_plain_predict) {
    program
  } else {
    flex_step_predictor
  }
  if (!is.null(batch_predict_module)) {
    runtime <- tryCatch(
      {
        runtime <- ellmer_parallel_schema_runtime(
          batch_predict_module,
          runtime
        )
        adapter_batch_runtime(batch_predict_module, runtime)
      },
      error = function(e) NULL
    )
    if (is.null(runtime)) {
      return(1L)
    }
  }
  as.integer(runtime$effective_workers %||% 1L)
}

optimizer_eval_rows <- function(
  program,
  dataset,
  .llm,
  control,
  budget,
  stage,
  unit_id,
  records,
  on_progress,
  checkpoint_projection,
  clone_program_per_row,
  evaluate_row,
  row_indices = NULL,
  allow_chunking = TRUE
) {
  completed_rows <- if (length(records) == 0L) {
    integer()
  } else {
    vapply(records, `[[`, integer(1), "row_index")
  }
  target_rows <- if (is.null(row_indices)) {
    seq_len(nrow(dataset))
  } else {
    as.integer(row_indices)
  }

  min_provider_calls <- optimizer_min_provider_calls(program)
  planned <- list(metric_calls = 1L)
  if (min_provider_calls > 0L) {
    planned$provider_calls <- min_provider_calls
    planned$input_tokens <- 1L
    planned$output_tokens <- 1L
    planned$total_tokens <- 1L
  }

  pending_rows <- setdiff(target_rows, completed_rows)
  threads <- if (isTRUE(allow_chunking)) {
    optimizer_eval_effective_threads(program, dataset, .llm, control)
  } else {
    1L
  }
  pos <- 1L

  while (pos <= length(pending_rows)) {
    remaining <- pending_rows[pos:length(pending_rows)]
    chunk_size <- if (threads > 1L && length(remaining) > 1L) {
      sz <- min(threads, length(remaining))
      if (!is.null(budget$limits$max_metric_calls)) {
        room <- as.integer(budget$limits$max_metric_calls - budget$metric_calls)
        sz <- min(sz, max(1L, room))
      }
      if (
        min_provider_calls > 0L && !is.null(budget$limits$max_provider_calls)
      ) {
        room <- as.integer(
          (budget$limits$max_provider_calls - budget$provider_calls) %/%
            min_provider_calls
        )
        sz <- min(sz, max(1L, room))
      }
      sz
    } else {
      1L
    }

    if (chunk_size > 1L) {
      chunk_indices <- remaining[seq_len(chunk_size)]
      first_unit_id <- paste0(unit_id, ":row:", chunk_indices[[1L]])
      if (
        !optimizer_budget_preflight(
          budget,
          stage,
          planned = planned,
          unit_id = first_unit_id,
          work_unit = "evaluation_row",
          max_started = 0L
        )
      ) {
        break
      }
      chunk_program <- if (isTRUE(clone_program_per_row)) {
        copy_module(program)
      } else {
        program
      }
      if (isTRUE(clone_program_per_row) && is.null(.llm)) {
        chunk_program <- optimizer_clone_program_leaf_chats(chunk_program)
      }
      chunk_llm <- if (isTRUE(clone_program_per_row) && !is.null(.llm)) {
        clone_ellmer_chat(.llm, arg = ".llm", reset_turns = TRUE)
      } else {
        .llm
      }
      chunk_control <- optimizer_control(
        seed = control@seed,
        max_errors = control@max_errors,
        num_threads = chunk_size,
        progress = FALSE,
        log_dir = control@log_dir
      )
      chunk_result <- evaluate_row(
        chunk_program,
        dataset[chunk_indices, , drop = FALSE],
        chunk_llm,
        chunk_control,
        chunk_indices
      )
      if (nrow(chunk_result@examples) == length(chunk_indices)) {
        chunk_records <- optimizer_eval_chunk_records(
          chunk_result,
          chunk_indices
        )
        record_optimizer_usage(
          budget,
          optimizer_eval_usage(chunk_result),
          stage,
          unit_id = paste0(
            unit_id,
            ":chunk:",
            paste(chunk_indices, collapse = ",")
          ),
          work_unit = "evaluation_row",
          max_started = length(chunk_indices)
        )
        record_eval_result_outcomes(budget, chunk_result, stage)
        for (idx_pos in seq_along(chunk_indices)) {
          records[[length(records) + 1L]] <- chunk_records[[idx_pos]]
          optimizer_budget_complete_unit(
            budget,
            paste0(unit_id, ":row:", chunk_indices[[idx_pos]])
          )
        }
        optimizer_eval_publish_progress(
          on_progress,
          records,
          chunk_indices[[length(chunk_indices)]],
          budget,
          checkpoint_projection
        )
        pos <- pos + chunk_size
        if (optimizer_budget_stopped(budget)) {
          break
        }
        next
      }
      # Mocked eval_program returned single-row result: fall through to 1-by-1
    }

    row_index <- remaining[[1L]]
    row_unit_id <- paste0(unit_id, ":row:", row_index)
    if (
      !optimizer_budget_preflight(
        budget,
        stage,
        planned = planned,
        unit_id = row_unit_id,
        work_unit = "evaluation_row",
        max_started = 0L
      )
    ) {
      break
    }
    row_result <- optimizer_eval_row(
      program,
      dataset,
      .llm,
      control,
      row_index,
      clone_program_per_row,
      evaluate_row
    )
    record_optimizer_usage(
      budget,
      optimizer_eval_usage(row_result),
      stage,
      unit_id = row_unit_id,
      work_unit = "evaluation_row",
      max_started = 1L
    )
    record_eval_result_outcomes(budget, row_result, stage)
    records[[length(records) + 1L]] <- optimizer_eval_row_record(
      row_result,
      row_index
    )
    optimizer_budget_complete_unit(budget, row_unit_id)
    optimizer_eval_publish_progress(
      on_progress,
      records,
      row_index,
      budget,
      checkpoint_projection
    )
    pos <- pos + 1L
    if (optimizer_budget_stopped(budget)) {
      break
    }
  }
  records
}

optimizer_eval_row <- function(
  program,
  dataset,
  .llm,
  control,
  row_index,
  clone_program_per_row,
  evaluate_row
) {
  row_program <- if (isTRUE(clone_program_per_row)) {
    copy_module(program)
  } else {
    program
  }
  if (isTRUE(clone_program_per_row) && is.null(.llm)) {
    row_program <- optimizer_clone_program_leaf_chats(row_program)
  }
  row_llm <- if (isTRUE(clone_program_per_row) && !is.null(.llm)) {
    clone_ellmer_chat(.llm, arg = ".llm", reset_turns = TRUE)
  } else {
    .llm
  }
  evaluate_row(
    row_program,
    dataset[row_index, , drop = FALSE],
    row_llm,
    optimizer_control(
      seed = control@seed,
      max_errors = control@max_errors,
      num_threads = 1L,
      progress = FALSE,
      log_dir = control@log_dir
    ),
    row_index
  )
}

optimizer_eval_finish <- function(
  records,
  dataset,
  budget,
  stage,
  unit_id,
  on_progress,
  checkpoint_projection,
  row_indices = NULL,
  complete_unit = TRUE
) {
  result <- optimizer_combine_eval_records(records, dataset)
  if (isTRUE(complete_unit) && length(records) > 0L) {
    optimizer_budget_count_trial(budget, stage, unit_id)
  }
  target_rows <- if (is.null(row_indices)) {
    seq_len(nrow(dataset))
  } else {
    as.integer(row_indices)
  }
  record_rows <- if (length(records) == 0L) {
    integer()
  } else {
    vapply(records, `[[`, integer(1), "row_index")
  }
  if (
    isTRUE(complete_unit) &&
      length(target_rows) > 0L &&
      all(target_rows %in% record_rows)
  ) {
    optimizer_budget_complete_unit(budget, unit_id)
  }
  optimizer_eval_publish_progress(
    on_progress,
    records,
    if (length(records) == 0L) {
      0L
    } else {
      max(vapply(records, `[[`, integer(1), "row_index"))
    },
    budget,
    checkpoint_projection
  )
  result
}

optimizer_eval_publish_progress <- function(
  on_progress,
  records,
  row_index,
  budget,
  checkpoint_projection
) {
  if (is.function(on_progress)) {
    on_progress(
      optimizer_eval_checkpoint_records(
        records,
        project = checkpoint_projection
      ),
      row_index,
      budget
    )
  }
}
