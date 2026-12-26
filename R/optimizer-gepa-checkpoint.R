gepa_checkpoint_record_key <- function(generation, index) {
  paste0("generation:", generation, ":candidate:", index)
}

gepa_checkpoint_new_active_candidate <- function(
  candidate,
  generation,
  index,
  metric_names
) {
  list(
    candidate = gepa_checkpoint_encode_candidate(candidate),
    generation = as.integer(generation),
    index = as.integer(index),
    scores = stats::setNames(rep(NA_real_, length(metric_names)), metric_names),
    metric_rows = rep(list(list()), length(metric_names)),
    discovery_rows = list(),
    discovery_complete = FALSE,
    discovery_metric_calls = 0L,
    completed_metrics = 0L,
    candidate_valid = isTRUE(candidate$valid),
    minibatch_screen_complete = FALSE
  )
}

gepa_checkpoint_parent_minibatch_score <- function(
  candidate,
  all_records,
  row_indices
) {
  parent_ids <- gepa_component_candidate_lineage(candidate)$parents
  if (length(parent_ids) == 0L || length(all_records) == 0L) {
    return(NULL)
  }
  candidate_id <- gepa_component_candidate_id(candidate)
  if (candidate_id %in% parent_ids) {
    return(NULL)
  }
  parent_scores <- numeric()
  for (record in all_records) {
    if (!isTRUE(record$complete) || !isTRUE(record$candidate_valid)) {
      next
    }
    if (!record$candidate_id %in% parent_ids) {
      next
    }
    rows <- record$metric_rows[[1L]]
    if (length(rows) == 0L) {
      next
    }
    row_ids <- vapply(rows, function(row) as.integer(row$row_index), integer(1))
    matched <- match(as.integer(row_indices), row_ids)
    if (anyNA(matched)) {
      next
    }
    scores <- vapply(
      rows[matched],
      function(row) as.numeric(row$score),
      numeric(1)
    )
    parent_scores <- c(parent_scores, failure_adjusted_mean(scores))
  }
  if (length(parent_scores) == 0L) {
    return(NULL)
  }
  if (all(is.na(parent_scores))) {
    return(NA_real_)
  }
  max(parent_scores, na.rm = TRUE)
}

gepa_checkpoint_eval_from_rows <- function(rows, dataset) {
  optimizer_combine_eval_records(rows, dataset)
}

gepa_checkpoint_eval_rows_from_invalid <- function(eval_result) {
  examples <- eval_result@examples
  lapply(seq_len(nrow(examples)), function(index) {
    row <- list(
      row_index = as.integer(index),
      score = as.numeric(examples$score[[index]]),
      error = as.character(examples$error[[index]] %||% NA_character_),
      predicted = if ("predicted" %in% names(examples)) {
        examples$predicted[[index]]
      } else {
        NA
      },
      feedback = as.character(examples$feedback[[index]] %||% NA_character_),
      input_tokens = 0L,
      output_tokens = 0L,
      total_tokens = 0L,
      total_cost = 0,
      provider_calls = 0L,
      metric_calls = 0L,
      provider_usage_unknown = FALSE,
      tokens_unknown = FALSE,
      latency_ms = 0
    )
    if ("error_class" %in% names(examples)) {
      row$error_class <- as.character(
        examples$error_class[[index]] %||% NA_character_
      )
    }
    row
  })
}

gepa_checkpoint_hydrate_record <- function(
  record,
  program,
  validation_dataset,
  discovery_dataset,
  metrics,
  component_specs,
  metric_threshold = 1
) {
  candidate <- gepa_checkpoint_decode_candidate(
    record$candidate,
    program,
    component_specs
  )
  metric_results <- lapply(record$metric_rows, function(rows) {
    gepa_checkpoint_eval_from_rows(rows, validation_dataset)
  })
  primary_eval <- if (length(metric_results) > 0L) {
    metric_results[[1L]]
  } else {
    NULL
  }
  discovery_eval <- if (isTRUE(record$discovery_complete)) {
    if (identical(validation_dataset, discovery_dataset)) {
      primary_eval
    } else {
      gepa_checkpoint_eval_from_rows(record$discovery_rows, discovery_dataset)
    }
  } else {
    NULL
  }
  failed_examples <- if (
    isTRUE(record$candidate_valid) &&
      S7::S7_inherits(discovery_eval, EvalResult)
  ) {
    gepa_failed_examples(
      discovery_eval,
      discovery_dataset,
      program$signature,
      threshold = metric_threshold,
      output_col = get_metric_field(metrics[[1L]])
    )
  } else {
    list()
  }
  hydrated <- list(
    candidate_id = record$candidate_id,
    candidate = candidate,
    parents = record$parents,
    lineage = record$lineage,
    candidate_valid = record$candidate_valid,
    scores = stats::setNames(as.numeric(record$scores), names(record$scores)),
    primary_eval = primary_eval,
    discovery_eval = discovery_eval,
    failed_examples = failed_examples,
    generation = record$generation,
    index = record$index,
    discovery_metric_calls = record$discovery_metric_calls,
    completed_metrics = record$completed_metrics,
    complete = record$complete
  )
  hydrated$selectable <- gepa_component_record_selectable(hydrated)
  hydrated
}

gepa_checkpoint_record_from_active <- function(
  active,
  program,
  metric_names,
  budget,
  discovery_dataset,
  validation_dataset
) {
  candidate <- gepa_checkpoint_decode_candidate(
    active$candidate,
    program,
    gepa_program_component_specs(program)
  )
  metric_unit_ids <- paste0(
    "gepa:generation:",
    active$generation,
    ":candidate:",
    active$index,
    ":metric:",
    seq_along(metric_names)
  )
  complete <- all(vapply(
    metric_unit_ids,
    function(unit_id) optimizer_budget_unit_completed(budget, unit_id),
    logical(1)
  )) &&
    !anyNA(active$scores)
  candidate_id <- gepa_component_candidate_id(candidate)
  lineage <- gepa_component_candidate_lineage(candidate)
  list(
    record_key = gepa_checkpoint_record_key(active$generation, active$index),
    candidate = gepa_checkpoint_encode_candidate(candidate),
    candidate_id = candidate_id,
    parents = lineage$parents,
    lineage = lineage,
    candidate_valid = isTRUE(active$candidate_valid),
    scores = stats::setNames(as.numeric(active$scores), metric_names),
    metric_rows = active$metric_rows,
    discovery_rows = active$discovery_rows,
    discovery_complete = isTRUE(active$discovery_complete),
    discovery_metric_calls = as.numeric(active$discovery_metric_calls),
    completed_metrics = as.integer(active$completed_metrics),
    complete = isTRUE(complete),
    generation = as.integer(active$generation),
    index = as.integer(active$index)
  )
}

gepa_checkpoint_best_record_key <- function(records, selection, metric_names) {
  keys <- names(records)
  if (is.null(keys)) {
    keys <- character()
  }
  selectable <- vapply(
    records,
    function(record) {
      isTRUE(record$complete) && isTRUE(record$candidate_valid)
    },
    logical(1)
  )
  keys <- keys[selectable]
  if (length(keys) == 0L) {
    return(NULL)
  }
  scores <- do.call(rbind, lapply(records[keys], `[[`, "scores"))
  if (selection == "pareto" && length(metric_names) > 1L) {
    ranks <- pareto_ranks(scores)
    crowding <- pareto_crowding_distance(scores, ranks)
    best <- select_pareto_best(scores, ranks, crowding)
  } else if (!all(is.na(scores[, 1L]))) {
    best <- which.max(scores[, 1L])
  } else {
    return(NULL)
  }
  keys[[best]]
}

gepa_checkpoint_refresh_generation_summary <- function(state, teleprompter) {
  if (!isTRUE(gepa_teleprompter_property(teleprompter, "track_stats", TRUE))) {
    return(state)
  }
  generation_records <- state$all_records[state$generation_record_keys]
  complete_keys <- names(generation_records)[vapply(
    generation_records,
    function(record) isTRUE(record$complete),
    logical(1)
  )]
  complete_keys <- complete_keys %||% character()
  complete_records <- generation_records[complete_keys]
  candidate_valid <- vapply(
    complete_records,
    function(record) isTRUE(record$candidate_valid),
    logical(1)
  )
  state$all_generations[[as.character(state$generation)]] <- list(
    generation = as.integer(state$generation),
    record_keys = complete_keys,
    n_selectable = as.integer(sum(candidate_valid)),
    n_invalid = as.integer(sum(!candidate_valid))
  )
  state
}

gepa_checkpoint_update_selection <- function(
  state,
  teleprompter,
  program,
  validation_dataset,
  discovery_dataset,
  metrics,
  component_specs,
  metric_names
) {
  state["best_record_key"] <- list(gepa_checkpoint_best_record_key(
    state$all_records,
    teleprompter@selection,
    metric_names
  ))
  if (
    state$candidate_index > length(state$population) &&
      is.null(state$active_candidate)
  ) {
    state$generations_completed <- max(
      state$generations_completed,
      as.integer(state$generation)
    )
  }
  gepa_checkpoint_refresh_generation_summary(state, teleprompter)
}

gepa_checkpoint_write <- function(
  context,
  state,
  best_program = context$best_program
) {
  if (is.null(context)) {
    return(invisible(NULL))
  }
  if (
    !is.list(state) || !identical(names(state), gepa_checkpoint_state_fields())
  ) {
    cli::cli_abort(
      "GEPA checkpoint transition removed or reordered a required state field",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  optimizer_checkpoint_write(
    context,
    phase = state$phase,
    search_state = state,
    lineage = list(
      best_record_key = state$best_record_key,
      generation_record_keys = state$generation_record_keys
    ),
    best_program = best_program
  )
  invisible(NULL)
}

gepa_checkpoint_proposal_plan <- function(
  candidate,
  kind,
  parent1_record_key = NULL,
  parent1_id,
  parent2_id = "",
  component_id = NULL,
  unit_id = "",
  selector_context = list(),
  mutation = !is.null(component_id),
  merge_invocation_delta = 0L,
  lineage_merge_delta = 0L,
  staged_candidate = NULL,
  next_component_index = 1L
) {
  list(
    kind = kind,
    candidate = gepa_checkpoint_encode_candidate(candidate),
    parent1_record_key = parent1_record_key,
    parent1_id = parent1_id,
    parent2_id = parent2_id,
    component_id = component_id,
    unit_id = unit_id,
    selector_context = selector_context,
    mutation = isTRUE(mutation),
    merge_invocation_delta = as.integer(merge_invocation_delta),
    lineage_merge_delta = as.integer(lineage_merge_delta),
    staged_candidate = staged_candidate,
    next_component_index = as.integer(next_component_index)
  )
}

gepa_checkpoint_plan_generation_child <- function(
  state,
  program,
  teleprompter,
  validation_dataset,
  discovery_dataset,
  metrics,
  component_specs,
  metric_names,
  index,
  component_selector,
  use_merge,
  max_merges_remaining
) {
  all_records <- lapply(state$all_records, function(record) {
    gepa_checkpoint_hydrate_record(
      record,
      program,
      validation_dataset,
      discovery_dataset,
      metrics,
      component_specs,
      metric_threshold = teleprompter@metric_threshold
    )
  })
  parent_keys <- names(state$all_records)[vapply(
    state$all_records,
    function(record) isTRUE(record$complete) && isTRUE(record$candidate_valid),
    logical(1)
  )]
  parent_records <- lapply(parent_keys, function(key) {
    gepa_checkpoint_hydrate_record(
      state$all_records[[key]],
      program,
      validation_dataset,
      discovery_dataset,
      metrics,
      component_specs,
      metric_threshold = teleprompter@metric_threshold
    )
  })
  if (length(parent_records) == 0L) {
    return(NULL)
  }
  keys <- parent_keys
  names(parent_records) <- keys
  parent_records <- lapply(seq_along(parent_records), function(position) {
    record <- parent_records[[position]]
    record$checkpoint_record_key <- keys[[position]]
    record
  })
  parent_records <- gepa_component_parent_records(
    parent_records,
    teleprompter@selection
  )
  if (length(parent_records) == 0L) {
    return(NULL)
  }
  scores <- do.call(rbind, lapply(parent_records, `[[`, "scores"))
  if (teleprompter@selection == "pareto" && ncol(scores) > 1L) {
    ranks <- pareto_ranks(scores)
    crowding <- pareto_crowding_distance(scores, ranks)
  } else {
    primary <- scores[, 1L]
    primary[is.na(primary)] <- -Inf
    ranks <- rank(-primary, ties.method = "min")
    crowding <- primary
    crowding[is.infinite(crowding)] <- 0
  }

  parent1 <- gepa_component_select_parent(parent_records, ranks, crowding)
  parent2 <- gepa_component_select_parent(parent_records, ranks, crowding)
  child <- parent1$candidate
  merge_invocations <- 0L
  lineage_merges <- 0L
  if (stats::runif(1L) < teleprompter@crossover_rate) {
    merged <- NULL
    if (isTRUE(use_merge) && merge_invocations < max_merges_remaining) {
      merge_invocations <- merge_invocations + 1L
      merged <- gepa_merge_component_candidates(
        parent1$candidate,
        parent2$candidate,
        registry = gepa_component_candidate_registry(Filter(
          gepa_component_record_selectable,
          all_records
        )),
        parent1_score = parent1$scores[[1L]],
        parent2_score = parent2$scores[[1L]]
      )
    }
    if (is.null(merged)) {
      child <- gepa_crossover_component_candidates(
        parent1$candidate,
        parent2$candidate
      )
    } else {
      child <- merged
      lineage_merges <- lineage_merges + 1L
    }
  }
  mutate <- stats::runif(1L) < teleprompter@mutation_rate
  component_id <- NULL
  unit_id <- ""
  selector_context <- list(
    phase = "search",
    generation = as.integer(state$generation),
    index = as.integer(index),
    parent_ids = c(
      gepa_component_candidate_id(parent1$candidate),
      gepa_component_candidate_id(parent2$candidate)
    )
  )
  if (mutate) {
    selected <- gepa_component_selector_ids(
      component_selector,
      child,
      failed_examples = parent1$failed_examples,
      context = selector_context
    )
    component_id <- selected
    unit_id <- paste0(
      "gepa:generation:",
      state$generation,
      ":component_mutation:",
      index
    )
  }
  gepa_checkpoint_proposal_plan(
    child,
    kind = "generation",
    parent1_record_key = parent1$checkpoint_record_key,
    parent1_id = gepa_component_candidate_id(parent1$candidate),
    parent2_id = gepa_component_candidate_id(parent2$candidate),
    component_id = component_id,
    unit_id = unit_id,
    selector_context = selector_context,
    mutation = mutate,
    merge_invocation_delta = merge_invocations,
    lineage_merge_delta = lineage_merges
  )
}

gepa_checkpoint_eval_one <- function(
  program,
  candidate,
  dataset,
  metric,
  .llm,
  control,
  budget,
  stage,
  unit_id,
  active_evaluation,
  on_progress,
  failure_score = 0,
  row_indices = NULL,
  complete_unit = TRUE
) {
  materialization <- gepa_materialize_component_candidate(
    program,
    candidate,
    failure_score = failure_score
  )
  if (!materialization$ok) {
    if (optimizer_budget_unit_completed(budget, unit_id)) {
      eval_result <- optimizer_combine_eval_records(
        active_evaluation$rows,
        dataset
      )
      return(list(
        eval_result = eval_result,
        materialization = materialization,
        completed = TRUE,
        rows = active_evaluation$rows,
        failure_kind = "candidate"
      ))
    }
    eval_result <- gepa_invalid_candidate_eval(
      program,
      dataset,
      materialization
    )
    completed <- gepa_record_invalid_candidate(
      eval_result,
      budget,
      stage,
      unit_id,
      condition = materialization$condition
    )
    rows <- if (completed) {
      gepa_checkpoint_project_rows(
        gepa_checkpoint_eval_rows_from_invalid(eval_result)
      )
    } else {
      active_evaluation$rows
    }
    if (completed) {
      on_progress(rows)
    }
    return(list(
      eval_result = eval_result,
      materialization = materialization,
      completed = completed,
      rows = rows,
      failure_kind = "candidate"
    ))
  }

  if (nrow(dataset) == 0L) {
    if (optimizer_budget_unit_completed(budget, unit_id)) {
      return(list(
        eval_result = optimizer_combine_eval_records(list(), dataset),
        materialization = materialization,
        completed = TRUE,
        rows = list(),
        failure_kind = NULL
      ))
    }
    can_start <- optimizer_budget_preflight(
      budget,
      stage,
      planned = list(trials = 1L),
      unit_id = unit_id,
      work_unit = "optimizer_trial",
      max_started = 0L
    )
    if (!can_start) {
      return(list(
        eval_result = optimizer_combine_eval_records(list(), dataset),
        materialization = materialization,
        completed = FALSE,
        rows = list(),
        failure_kind = NULL
      ))
    }
    eval_result <- eval_program(
      materialization$program,
      dataset,
      metric,
      .llm = .llm,
      control = control
    )
    record_optimizer_usage(
      budget,
      optimizer_eval_usage(eval_result),
      stage = stage,
      unit_id = unit_id,
      work_unit = "evaluation_dataset",
      max_started = 1L
    )
    record_eval_result_outcomes(budget, eval_result, stage)
    optimizer_budget_count_trial(budget, stage, unit_id)
    optimizer_budget_complete_unit(budget, unit_id)
    on_progress(list())
    return(list(
      eval_result = eval_result,
      materialization = materialization,
      completed = TRUE,
      rows = list(),
      failure_kind = NULL
    ))
  }

  evaluation_program <- materialization$program
  if (is.null(.llm)) {
    evaluation_program <- gepa_checkpoint_attach_default_chats(
      evaluation_program
    )
  }
  latest_rows <- active_evaluation$rows
  eval_result <- optimizer_eval_program(
    evaluation_program,
    dataset,
    metric,
    .llm = .llm,
    control = control,
    budget = budget,
    stage = stage,
    unit_id = unit_id,
    partial_records = active_evaluation$rows,
    on_progress = function(rows, row_index, current_budget) {
      latest_rows <<- rows
      on_progress(rows)
    },
    checkpoint_projection = gepa_checkpoint_project_rows,
    clone_program_per_row = TRUE,
    row_indices = row_indices,
    complete_unit = complete_unit,
    .propagate_provider_errors = TRUE
  )
  list(
    eval_result = eval_result,
    materialization = materialization,
    completed = optimizer_budget_unit_completed(budget, unit_id),
    rows = latest_rows,
    failure_kind = NULL
  )
}

gepa_effective_task_models <- function(program, .llm) {
  if (!is.null(.llm)) {
    return(gepa_chat_model_name(.llm))
  }
  graph <- module_leaf_nodes(program, cycles = "error")
  default_chat <- get_default_chat(create = FALSE)
  models <- lapply(seq_len(nrow(graph)), function(index) {
    module <- graph$module[[index]]
    chat <- tryCatch(module$chat, error = function(e) NULL) %||% default_chat
    gepa_chat_model_name(chat)
  })
  names(models) <- graph$path
  if (all(vapply(models, is.null, logical(1)))) {
    return(NULL)
  }
  if (length(models) == 1L) {
    models[[1L]]
  } else {
    vapply(models, function(model) model %||% NA_character_, character(1))
  }
}

gepa_checkpoint_best_program <- function(
  state,
  program,
  component_specs
) {
  key <- state$best_record_key
  if (is.null(key) || is.null(state$all_records[[key]])) {
    return(gepa_clone_component_program(program))
  }
  candidate <- gepa_checkpoint_decode_candidate(
    state$all_records[[key]]$candidate,
    program,
    component_specs
  )
  materialized <- gepa_materialize_component_candidate(
    program,
    candidate,
    failure_score = 0
  )
  if (!materialized$ok || !materialized$selectable) {
    return(gepa_clone_component_program(program))
  }
  materialized$program
}

gepa_checkpoint_no_mutable_result <- function(
  teleprompter,
  program,
  budget,
  control,
  trial_log,
  task_chat_source,
  reflection_chat_source,
  .llm,
  .reflection_llm,
  metric_names
) {
  optimized <- gepa_clone_component_program(program)
  budget_summary <- optimizer_budget_summary(budget)
  track_best_outputs <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "track_best_outputs",
    TRUE
  ))
  details <- gepa_build_details(
    teleprompter = teleprompter,
    program = program,
    component_selector = gepa_teleprompter_property(
      teleprompter,
      "component_selector",
      "round_robin"
    ),
    use_merge = isTRUE(gepa_teleprompter_property(
      teleprompter,
      "use_merge",
      TRUE
    )),
    max_merge_invocations = gepa_teleprompter_property(
      teleprompter,
      "max_merge_invocations",
      5L
    ),
    merge_invocations = 0L,
    successful_merge_count = 0L,
    track_best_outputs = track_best_outputs,
    task_model = gepa_effective_task_models(program, .llm),
    task_chat_source = task_chat_source,
    reflection_model = gepa_chat_model_name(.reflection_llm),
    reflection_chat_source = reflection_chat_source,
    mutable_flex_paths = gepa_flex_paths(program),
    component_ids = character(),
    component_semantics = utils::modifyList(
      gepa_component_semantics(track_best_outputs, fine_grained_resume = TRUE),
      list(
        note = "No mutable components required provider work; the GEPA checkpoint is terminal."
      )
    ),
    best_candidate = NULL,
    best_candidate_id = NULL,
    best_scores = stats::setNames(
      rep(NA_real_, length(metric_names)),
      metric_names
    ),
    resume_supported = TRUE,
    search_state = list(
      schema_version = 1L,
      phase = "complete",
      generations_run = 0L,
      candidate_ids = character(),
      next_generation = 1L
    ),
    minibatch_size = gepa_teleprompter_property(
      teleprompter,
      "minibatch_size",
      NULL
    ),
    optimization_skipped = TRUE,
    skip_reason = "no_mutable_components"
  )
  record_optimization_result(
    optimized,
    optimizer = "GEPA",
    status = "completed",
    best_params = list(),
    trials = tibble::tibble(),
    budget = budget_summary,
    stop_reason = "no_mutable_components",
    extensions = details
  )
  if (!is.null(trial_log)) {
    trial_log$save()
  }
  optimized
}

gepa_checkpoint_finalize <- function(
  teleprompter,
  program,
  state,
  budget,
  metrics,
  metric_names,
  component_specs,
  validation_dataset,
  discovery_dataset,
  task_chat_source,
  reflection_chat_source,
  .llm,
  .reflection_llm,
  trial_log
) {
  if (isTRUE(state$no_mutable_components)) {
    return(gepa_checkpoint_no_mutable_result(
      teleprompter,
      program,
      budget,
      NULL,
      trial_log,
      task_chat_source,
      reflection_chat_source,
      .llm,
      .reflection_llm,
      metric_names
    ))
  }

  all_records <- lapply(state$all_records, function(record) {
    gepa_checkpoint_hydrate_record(
      record,
      program,
      validation_dataset,
      discovery_dataset,
      metrics,
      component_specs,
      metric_threshold = teleprompter@metric_threshold
    )
  })
  selectable_records <- Filter(gepa_component_record_selectable, all_records)
  best_record <- if (
    is.null(state$best_record_key) ||
      is.null(state$all_records[[state$best_record_key]])
  ) {
    NULL
  } else {
    gepa_checkpoint_hydrate_record(
      state$all_records[[state$best_record_key]],
      program,
      validation_dataset,
      discovery_dataset,
      metrics,
      component_specs,
      metric_threshold = teleprompter@metric_threshold
    )
  }
  optimized <- if (is.null(best_record)) {
    gepa_clone_component_program(program)
  } else {
    materialized <- gepa_materialize_component_candidate(
      program,
      best_record$candidate,
      failure_score = 0
    )
    if (!materialized$ok || !materialized$selectable) {
      cli::cli_abort(
        "GEPA selected a component candidate that cannot be materialized",
        class = "dsprrr_optimizer_invariant_error",
        parent = materialized$condition
      )
    }
    materialized$program
  }
  if (is.null(best_record) && !optimizer_budget_stopped(budget)) {
    cli::cli_warn(c(
      "GEPA optimization failed to produce any valid component candidates",
      "!" = "Returning unmodified program"
    ))
  }
  final_scores <- if (is.null(best_record)) {
    stats::setNames(rep(NA_real_, length(metrics)), metric_names)
  } else {
    best_record$scores
  }
  objective_frontier <- list()
  if (length(selectable_records) > 0L) {
    objective_records <- gepa_unique_component_records(selectable_records)
    scores_matrix <- do.call(
      rbind,
      lapply(objective_records, function(record) record$scores)
    )
    frontier_index <- pareto_frontier(scores_matrix)
    objective_frontier <- lapply(
      objective_records[frontier_index],
      function(record) {
        list(
          candidate_id = record$candidate_id,
          candidate = gepa_component_candidate_params(record$candidate),
          scores = record$scores
        )
      }
    )
  }
  track_best_outputs <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "track_best_outputs",
    TRUE
  ))
  validation_result <- gepa_component_validation_result(
    selectable_records,
    track_best_outputs = track_best_outputs
  )
  semantics <- gepa_component_semantics(
    track_best_outputs,
    fine_grained_resume = TRUE
  )
  semantics$note <- paste(
    "Checkpoint resume is active for GEPA component searches with plain data",
    "predictions (supporting Predict, Pipeline, Flex, and composite modules,",
    "round_robin/all/custom selectors, and num_threads >= 1)."
  )
  all_generations <- if (
    isTRUE(gepa_teleprompter_property(
      teleprompter,
      "track_stats",
      TRUE
    ))
  ) {
    lapply(state$all_generations, function(summary) {
      list(
        generation = summary$generation,
        population = lapply(summary$record_keys, function(key) {
          all_records[[key]]
        }),
        n_selectable = summary$n_selectable,
        n_invalid = summary$n_invalid
      )
    })
  } else {
    list()
  }
  budget_summary <- optimizer_budget_summary(budget)
  generations_run <- if (length(state$all_generations) > 0L) {
    max(vapply(state$all_generations, `[[`, integer(1), "generation"))
  } else if (length(state$all_records) > 0L) {
    max(vapply(state$all_records, `[[`, integer(1), "generation"))
  } else {
    as.integer(state$generation)
  }
  next_generation <- if (identical(state$phase, "complete")) {
    min(teleprompter@generations + 1L, generations_run + 1L)
  } else {
    as.integer(state$generation)
  }
  details <- gepa_build_details(
    teleprompter = teleprompter,
    program = program,
    component_selector = gepa_teleprompter_property(
      teleprompter,
      "component_selector",
      "round_robin"
    ),
    use_merge = isTRUE(gepa_teleprompter_property(
      teleprompter,
      "use_merge",
      TRUE
    )),
    max_merge_invocations = gepa_teleprompter_property(
      teleprompter,
      "max_merge_invocations",
      5L
    ),
    merge_invocations = state$merge_invocations,
    successful_merge_count = state$lineage_merges,
    track_best_outputs = track_best_outputs,
    task_model = gepa_effective_task_models(program, .llm),
    task_chat_source = task_chat_source,
    reflection_model = gepa_chat_model_name(.reflection_llm),
    reflection_chat_source = reflection_chat_source,
    mutable_flex_paths = gepa_flex_paths(program),
    component_ids = names(component_specs),
    component_semantics = semantics,
    best_candidate = if (is.null(best_record)) {
      NULL
    } else {
      gepa_component_candidate_params(best_record$candidate)
    },
    best_candidate_id = best_record$candidate_id %||% NULL,
    best_scores = final_scores,
    validation_result = validation_result,
    objective_pareto_front = objective_frontier,
    resume_supported = TRUE,
    search_state = list(
      schema_version = 1L,
      phase = state$phase,
      generations_run = generations_run,
      candidate_ids = names(validation_result$candidates),
      next_generation = next_generation,
      candidate_index = state$candidate_index,
      next_proposal_index = state$next_proposal_index
    ),
    all_generations = all_generations,
    invalid_candidate_count = sum(
      !vapply(
        state$all_records,
        function(record) isTRUE(record$candidate_valid),
        logical(1)
      )
    ),
    minibatch_size = gepa_teleprompter_property(
      teleprompter,
      "minibatch_size",
      NULL
    ),
    minibatch_rejections = state$minibatch_rejections %||% 0L
  )
  aggregate_scores <- validation_result$val_aggregate_scores
  candidate_ids <- names(aggregate_scores)
  if (is.null(candidate_ids)) {
    candidate_ids <- names(validation_result$candidates)
  }
  if (
    is.null(candidate_ids) || length(candidate_ids) != length(aggregate_scores)
  ) {
    candidate_ids <- as.character(seq_along(aggregate_scores))
  }
  trials <- tibble::tibble(
    trial_id = seq_along(aggregate_scores),
    candidate_id = candidate_ids,
    score = as.numeric(aggregate_scores)
  )
  best_candidate_id <- best_record$candidate_id %||% NULL
  best_trial <- match(best_candidate_id, trials$candidate_id)
  best_score <- if (length(final_scores) == 0L || all(is.na(final_scores))) {
    NULL
  } else {
    mean(final_scores, na.rm = TRUE)
  }
  result <- record_optimization_result(
    optimized,
    optimizer = "GEPA",
    status = if (identical(state$phase, "complete")) "completed" else "partial",
    best_score = best_score,
    best_trial = if (length(best_trial) == 0L || is.na(best_trial)) {
      NULL
    } else {
      best_trial
    },
    best_params = details$best_candidate %||% list(),
    trials = trials,
    lineage = list(
      best_candidate_id = best_candidate_id,
      parents = validation_result$parents
    ),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = details
  )

  if (!is.null(trial_log)) {
    for (key in names(state$all_records)) {
      record <- state$all_records[[key]]
      if (!isTRUE(record$complete)) {
        next
      }
      trial_id <- paste0(
        "gepa-",
        substr(digest::digest(key, algo = "sha256", serialize = FALSE), 1L, 24L)
      )
      existing <- vapply(
        trial_log$trials,
        function(trial) trial@trial_id,
        character(1)
      )
      if (trial_id %in% existing) {
        next
      }
      hydrated <- all_records[[key]]
      params <- c(
        list(
          generation = hydrated$generation,
          index = hydrated$index,
          optimization_mode = "component_candidates"
        ),
        gepa_component_candidate_params(hydrated$candidate)
      )
      trial <- create_trial(
        optimizer_name = "GEPA",
        trial_id = trial_id,
        params = params
      )
      trial <- start_trial(trial)
      trial <- complete_trial(trial, hydrated$primary_eval)
      trial_log$add_trial(trial)
    }
    trial_log$save()
  }
  result
}

compile_gepa_checkpointed <- function(
  teleprompter,
  program,
  discovery_dataset,
  validation_dataset,
  metrics,
  metric_names,
  .llm,
  .reflection_llm,
  task_chat_source,
  reflection_chat_source,
  control,
  trial_log = NULL
) {
  outer_rng <- optimizer_checkpoint_capture_rng()
  on.exit(optimizer_checkpoint_restore_rng(outer_rng), add = TRUE)
  component_selector <- gepa_teleprompter_property(
    teleprompter,
    "component_selector",
    "round_robin"
  )
  component_specs <- gepa_checkpoint_supported_program(program)
  if (!is.data.frame(discovery_dataset) || !is.data.frame(validation_dataset)) {
    cli::cli_abort(
      "GEPA checkpoint datasets must be data frames",
      class = "dsprrr_gepa_config_error"
    )
  }
  if (length(component_specs) > 0L && nrow(validation_dataset) == 0L) {
    cli::cli_abort(
      "Checkpointed GEPA requires at least one validation row",
      class = "dsprrr_gepa_config_error"
    )
  }

  runtime_registry <- artifact_validate_registry(control@checkpoint_registry)
  if (length(component_specs) == 0L) {
    task_runtime <- list(kind = "unused_no_mutable_components")
    reflection_runtime <- list(kind = "unused_no_mutable_components")
  } else {
    task_runtime <- gepa_checkpoint_task_runtime_identity(
      program,
      .llm,
      registry = runtime_registry
    )
    reflection_runtime <- gepa_checkpoint_chat_identity(
      .reflection_llm,
      "reflection_runtime",
      registry = runtime_registry
    )
  }
  component_selector_config <- if (is.function(component_selector)) {
    list(
      kind = "custom",
      fingerprint = optimizer_checkpoint_metric_fingerprint(
        component_selector,
        runtime_registry
      )
    )
  } else {
    as.character(component_selector)
  }
  metric_fingerprints <- vapply(
    metrics,
    function(metric) {
      optimizer_checkpoint_metric_fingerprint(metric, runtime_registry)
    },
    character(1)
  )
  names(metric_fingerprints) <- metric_names
  track_best_outputs <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "track_best_outputs",
    TRUE
  ))
  track_stats <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "track_stats",
    TRUE
  ))
  use_merge <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "use_merge",
    TRUE
  ))
  max_merge_setting <- gepa_teleprompter_property(
    teleprompter,
    "max_merge_invocations",
    5L
  )
  max_merge_invocations <- if (is.null(max_merge_setting)) {
    Inf
  } else {
    as.integer(max_merge_setting)
  }
  config <- list(
    schema_version = 1L,
    candidate_scope = if (length(gepa_flex_paths(program)) > 0L) {
      "program_components_with_flex"
    } else {
      "predictor_instruction_components"
    },
    component_selector = component_selector_config,
    population_size = as.integer(teleprompter@population_size),
    generations = as.integer(teleprompter@generations),
    auto = gepa_teleprompter_property(teleprompter, "auto", NULL),
    max_full_evals = gepa_teleprompter_property(
      teleprompter,
      "max_full_evals",
      NULL
    ),
    mutation_rate = as.numeric(teleprompter@mutation_rate),
    crossover_rate = as.numeric(teleprompter@crossover_rate),
    selection = as.character(teleprompter@selection),
    metric_threshold = as.numeric(teleprompter@metric_threshold %||% 1),
    metric_names = metric_names,
    metric_fingerprints = metric_fingerprints,
    seed = teleprompter@seed,
    track_stats = track_stats,
    track_best_outputs = track_best_outputs,
    use_merge = use_merge,
    max_merge_invocations = if (is.null(max_merge_setting)) {
      NULL
    } else {
      as.integer(max_merge_setting)
    },
    minibatch_size = gepa_teleprompter_property(
      teleprompter,
      "minibatch_size",
      NULL
    ),
    execution_policy = "sequential_rows_with_fresh_task_chat_v1",
    task_chat_source = task_chat_source,
    reflection_chat_source = reflection_chat_source,
    task_runtime = task_runtime,
    reflection_runtime = reflection_runtime
  )
  if (is.null(trial_log)) {
    trial_log <- teleprompter_init_trial_log(control, "GEPA")
  }
  initial_state <- gepa_checkpoint_initial_state(program, component_specs)
  if (length(component_specs) == 0L) {
    initial_state$phase <- "complete"
    initial_state$termination <- "no_mutable_components"
  }
  context <- optimizer_checkpoint_begin(
    optimizer_name = "GEPA",
    optimizer_version = 2L,
    program = program,
    data = list(
      trainset = discovery_dataset,
      valset = validation_dataset
    ),
    metric = metrics[[1L]],
    config = config,
    control = control,
    initial_state = initial_state,
    initial_phase = initial_state$phase
  )
  state <- context$search_state
  budget <- context$budget
  gepa_checkpoint_state_validate(
    state,
    program,
    component_specs,
    metric_names,
    validation_dataset,
    discovery_dataset,
    teleprompter,
    budget
  )
  if (!identical(context$phase, state$phase)) {
    cli::cli_abort(
      "GEPA checkpoint phase does not match its search state",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }

  if (isTRUE(context$resumed)) {
    if (!identical(state$phase, "complete")) {
      optimizer_checkpoint_restore_rng(context$rng)
    }
  } else if (!is.null(teleprompter@seed)) {
    set.seed(teleprompter@seed)
  }

  write_checkpoint <- function(best_program = context$best_program) {
    gepa_checkpoint_write(context, state, best_program = best_program)
  }
  save_checkpoint <- function() {
    write_checkpoint(gepa_checkpoint_best_program(
      state,
      program,
      component_specs
    ))
  }
  if (!isTRUE(context$resumed)) {
    write_checkpoint(gepa_clone_component_program(program))
  }

  if (!identical(state$phase, "complete")) {
    failure_score <- 0
    while (!identical(state$phase, "complete")) {
      if (optimizer_budget_stopped(budget)) {
        break
      }

      if (identical(state$phase, "initializing")) {
        if (state$next_proposal_index > teleprompter@population_size) {
          state$next_proposal_index <- 1L
          state$generation_screened_out <- 0L
          state$phase <- "evaluating"
          save_checkpoint()
          next
        }
        index <- state$next_proposal_index
        if (is.null(state$active_proposal)) {
          baseline <- gepa_checkpoint_decode_candidate(
            state$population[[1L]],
            program,
            component_specs
          )
          ids <- names(baseline$components)
          context_text <- list(
            phase = "initialization",
            generation = 0L,
            index = as.integer(index)
          )
          component_id <- if (identical(component_selector, "round_robin")) {
            ids[[((index - 2L) %% length(ids)) + 1L]]
          } else {
            gepa_component_selector_ids(
              component_selector,
              baseline,
              failed_examples = list(),
              context = context_text
            )
          }
          state$active_proposal <- gepa_checkpoint_proposal_plan(
            baseline,
            kind = "initial",
            parent1_id = gepa_component_candidate_id(baseline),
            component_id = component_id,
            unit_id = paste0("gepa:initial_component_mutation:", index),
            selector_context = context_text
          )
          save_checkpoint()
        }
        plan <- state$active_proposal
      } else if (identical(state$phase, "proposing")) {
        if (state$next_proposal_index > teleprompter@population_size) {
          state$population <- state$next_population
          state$next_population <- list()
          state$next_proposal_index <- 1L
          state$candidate_index <- 1L
          state$generation_record_keys <- character()
          state$generation_screened_out <- 0L
          state["active_candidate"] <- list(NULL)
          state["active_evaluation"] <- list(NULL)
          state$phase <- "evaluating"
          save_checkpoint()
          next
        }
        index <- state$next_proposal_index
        if (is.null(state$active_proposal)) {
          remaining_merges <- if (is.infinite(max_merge_invocations)) {
            Inf
          } else {
            max(0, max_merge_invocations - state$merge_invocations)
          }
          plan <- gepa_checkpoint_plan_generation_child(
            state,
            program,
            teleprompter,
            validation_dataset,
            discovery_dataset,
            metrics,
            component_specs,
            metric_names,
            index,
            component_selector,
            use_merge,
            remaining_merges
          )
          if (is.null(plan)) {
            state$phase <- "complete"
            state$termination <- "no_selectable_candidates"
            save_checkpoint()
            next
          }
          state$merge_invocations <- as.integer(
            state$merge_invocations + plan$merge_invocation_delta
          )
          state$lineage_merges <- as.integer(
            state$lineage_merges + plan$lineage_merge_delta
          )
          state$active_proposal <- plan
          save_checkpoint()
        }
        plan <- state$active_proposal
      } else if (identical(state$phase, "evaluating")) {
        if (state$candidate_index > length(state$population)) {
          state$phase <- "selecting"
          save_checkpoint()
          next
        }
        if (is.null(state$active_candidate)) {
          candidate <- gepa_checkpoint_decode_candidate(
            state$population[[state$candidate_index]],
            program,
            component_specs
          )
          state$active_candidate <- gepa_checkpoint_new_active_candidate(
            candidate,
            state$generation,
            state$candidate_index,
            metric_names
          )
          if (!isTRUE(candidate$valid)) {
            state$active_candidate$discovery_complete <- TRUE
          }
          save_checkpoint()
        }

        candidate_unit_id <- paste0(
          "gepa:generation:",
          state$generation,
          ":candidate:",
          state$candidate_index
        )

        # Minibatch screening: evaluate children on a validation minibatch
        # before committing to full validation; reuse rows on promotion.
        val_minibatch <- gepa_teleprompter_property(
          teleprompter,
          "minibatch_size",
          NULL
        )
        screened_out <- FALSE
        if (
          !isTRUE(state$active_candidate$minibatch_screen_complete) &&
            state$active_candidate$completed_metrics == 0L
        ) {
          candidate <- gepa_checkpoint_decode_candidate(
            state$active_candidate$candidate,
            program,
            component_specs
          )
          can_screen <- !is.null(val_minibatch) &&
            val_minibatch < nrow(validation_dataset) &&
            isTRUE(state$active_candidate$candidate_valid)
          if (!can_screen) {
            state$active_candidate$minibatch_screen_complete <- TRUE
            save_checkpoint()
          } else {
            mb_unit_id <- paste0(candidate_unit_id, ":metric:1")
            resuming_screen <- !is.null(state$active_evaluation) &&
              identical(state$active_evaluation$role, "minibatch_screen")
            if (!resuming_screen) {
              next_step <- as.integer(state$screening_step + 1L)
              mb_indices <- gepa_minibatch_indices(
                nrow(validation_dataset),
                val_minibatch,
                step = next_step
              )
              parent_threshold <- gepa_checkpoint_parent_minibatch_score(
                candidate,
                state$all_records,
                mb_indices
              )
              mb_mat <- if (!is.null(parent_threshold)) {
                gepa_materialize_component_candidate(
                  program,
                  candidate,
                  failure_score = failure_score
                )
              } else {
                NULL
              }
              if (is.null(parent_threshold) || !isTRUE(mb_mat$ok)) {
                state$active_candidate$minibatch_screen_complete <- TRUE
                save_checkpoint()
              } else {
                state$screening_step <- next_step
                state$active_evaluation <- list(
                  role = "minibatch_screen",
                  metric_index = 1L,
                  unit_id = mb_unit_id,
                  rows = list()
                )
                save_checkpoint()
              }
            }

            if (
              !isTRUE(state$active_candidate$minibatch_screen_complete) &&
                !is.null(state$active_evaluation) &&
                identical(state$active_evaluation$role, "minibatch_screen")
            ) {
              mb_indices <- gepa_minibatch_indices(
                nrow(validation_dataset),
                val_minibatch,
                step = state$screening_step
              )
              evaluated <- with_rollout_scope(
                candidate_unit_id,
                gepa_checkpoint_eval_one(
                  program,
                  candidate,
                  validation_dataset,
                  metric = metrics[[1L]],
                  .llm = .llm,
                  control = control,
                  budget = budget,
                  stage = "gepa_minibatch_screen",
                  unit_id = mb_unit_id,
                  active_evaluation = state$active_evaluation,
                  on_progress = function(rows) {
                    state$active_evaluation$rows <<- rows
                    save_checkpoint()
                  },
                  failure_score = failure_score,
                  row_indices = mb_indices,
                  complete_unit = FALSE
                )
              )
              completed_indices <- vapply(
                evaluated$rows,
                function(row) as.integer(row$row_index),
                integer(1)
              )
              if (!all(as.integer(mb_indices) %in% completed_indices)) {
                state$active_evaluation$rows <- evaluated$rows
                save_checkpoint()
                break
              }
              parent_threshold <- gepa_checkpoint_parent_minibatch_score(
                candidate,
                state$all_records,
                mb_indices
              )
              mb_score <- evaluated$eval_result@mean_score
              if (
                !is.null(parent_threshold) &&
                  !is.na(parent_threshold) &&
                  (is.na(mb_score) || mb_score < parent_threshold)
              ) {
                optimizer_budget_count_trial(
                  budget,
                  "gepa_minibatch_screen",
                  mb_unit_id
                )
                state$minibatch_rejections <- as.integer(
                  state$minibatch_rejections + 1L
                )
                state$generation_screened_out <- as.integer(
                  state$generation_screened_out + 1L
                )
                state["active_candidate"] <- list(NULL)
                state["active_evaluation"] <- list(NULL)
                state$candidate_index <- as.integer(state$candidate_index + 1L)
                save_checkpoint()
                screened_out <- TRUE
              } else {
                state$active_candidate$minibatch_screen_complete <- TRUE
                state$active_evaluation <- list(
                  role = "metric",
                  metric_index = 1L,
                  unit_id = mb_unit_id,
                  rows = evaluated$rows
                )
                save_checkpoint()
              }
            }
          }
        }
        if (isTRUE(screened_out)) {
          next
        }

        while (state$active_candidate$completed_metrics < length(metrics)) {
          if (optimizer_budget_stopped(budget)) {
            break
          }
          metric_index <- state$active_candidate$completed_metrics + 1L
          unit_id <- paste0(candidate_unit_id, ":metric:", metric_index)
          if (is.null(state$active_evaluation)) {
            state$active_evaluation <- list(
              role = "metric",
              metric_index = as.integer(metric_index),
              unit_id = unit_id,
              rows = list()
            )
            save_checkpoint()
          }
          candidate <- gepa_checkpoint_decode_candidate(
            state$active_candidate$candidate,
            program,
            component_specs
          )
          evaluated <- if (
            metric_index > 1L &&
              !is_trace_metric(metrics[[metric_index]]) &&
              isTRUE(state$active_candidate$candidate_valid) &&
              length(state$active_candidate$metric_rows) >= 1L &&
              length(state$active_candidate$metric_rows[[1L]]) > 0L
          ) {
            scored <- gepa_score_predictions_with_metric(
              dataset = validation_dataset,
              metric = metrics[[metric_index]],
              budget = budget,
              stage = paste0("gepa_metric_", metric_index),
              unit_id = unit_id,
              primary_rows = state$active_candidate$metric_rows[[1L]],
              partial_records = state$active_evaluation$rows,
              on_progress = function(rows) {
                state$active_evaluation$rows <<- rows
                save_checkpoint()
              },
              checkpoint_projection = gepa_checkpoint_project_rows
            )
            list(
              eval_result = scored$eval_result,
              completed = scored$completed,
              rows = scored$rows,
              failure_kind = NULL
            )
          } else {
            with_rollout_scope(
              candidate_unit_id,
              gepa_checkpoint_eval_one(
                program,
                candidate,
                validation_dataset,
                metric = metrics[[metric_index]],
                .llm = .llm,
                control = control,
                budget = budget,
                stage = paste0("gepa_metric_", metric_index),
                unit_id = unit_id,
                active_evaluation = state$active_evaluation,
                on_progress = function(rows) {
                  state$active_evaluation$rows <<- rows
                  save_checkpoint()
                },
                failure_score = failure_score
              )
            )
          }
          if (!isTRUE(evaluated$completed)) {
            state$active_evaluation$rows <- evaluated$rows
            save_checkpoint()
            break
          }
          state$active_candidate$metric_rows[[metric_index]] <- evaluated$rows
          state$active_candidate$scores[[
            metric_index
          ]] <- evaluated$eval_result@mean_score
          state$active_candidate$completed_metrics <- as.integer(metric_index)
          if (identical(evaluated$failure_kind, "candidate")) {
            state$active_candidate$candidate_valid <- FALSE
            candidate$valid <- FALSE
            candidate["failure"] <- list(list(
              error_class = evaluated$materialization$error_class,
              error_message = evaluated$materialization$error_message
            ))
            state$active_candidate$candidate <- gepa_checkpoint_encode_candidate(
              candidate
            )
          }
          if (
            metric_index == 1L &&
              identical(discovery_dataset, validation_dataset)
          ) {
            state$active_candidate$discovery_rows <- evaluated$rows
            state$active_candidate$discovery_complete <- TRUE
            state$active_candidate$discovery_metric_calls <- as.integer(
              evaluated$eval_result@metric_calls
            )
          }
          state["active_evaluation"] <- list(NULL)
          save_checkpoint()
        }

        if (state$active_candidate$completed_metrics < length(metrics)) {
          break
        }
        if (!isTRUE(state$active_candidate$candidate_valid)) {
          state$active_candidate$discovery_complete <- TRUE
        }
        if (
          isTRUE(state$active_candidate$candidate_valid) &&
            !isTRUE(state$active_candidate$discovery_complete)
        ) {
          if (optimizer_budget_stopped(budget)) {
            break
          }
          unit_id <- paste0(candidate_unit_id, ":discovery")
          if (is.null(state$active_evaluation)) {
            state$active_evaluation <- list(
              role = "discovery",
              metric_index = 1L,
              unit_id = unit_id,
              rows = list()
            )
            save_checkpoint()
          }
          candidate <- gepa_checkpoint_decode_candidate(
            state$active_candidate$candidate,
            program,
            component_specs
          )
          disc_minibatch <- gepa_teleprompter_property(
            teleprompter,
            "minibatch_size",
            NULL
          )
          disc_row_indices <- if (
            !is.null(disc_minibatch) &&
              disc_minibatch < nrow(discovery_dataset)
          ) {
            disc_step <- (state$generation - 1L) *
              length(state$population) +
              state$candidate_index
            gepa_minibatch_indices(
              nrow(discovery_dataset),
              disc_minibatch,
              step = disc_step
            )
          } else {
            NULL
          }
          evaluated <- with_rollout_scope(
            candidate_unit_id,
            gepa_checkpoint_eval_one(
              program,
              candidate,
              discovery_dataset,
              metric = metrics[[1L]],
              .llm = .llm,
              control = control,
              budget = budget,
              stage = "gepa_discovery_metric",
              unit_id = unit_id,
              active_evaluation = state$active_evaluation,
              on_progress = function(rows) {
                state$active_evaluation$rows <<- rows
                save_checkpoint()
              },
              failure_score = failure_score,
              row_indices = disc_row_indices
            )
          )
          if (!isTRUE(evaluated$completed)) {
            state$active_evaluation$rows <- evaluated$rows
            save_checkpoint()
            break
          }
          state$active_candidate$discovery_rows <- evaluated$rows
          state$active_candidate$discovery_complete <- TRUE
          state$active_candidate$discovery_metric_calls <- as.integer(
            evaluated$eval_result@metric_calls
          )
          state["active_evaluation"] <- list(NULL)
          save_checkpoint()
        }

        if (!isTRUE(state$active_candidate$discovery_complete)) {
          break
        }
        record <- gepa_checkpoint_record_from_active(
          state$active_candidate,
          program,
          metric_names,
          budget,
          discovery_dataset,
          validation_dataset
        )
        key <- record$record_key
        if (key %in% names(state$all_records)) {
          cli::cli_abort(
            "GEPA checkpoint candidate record would be committed twice",
            class = "dsprrr_optimizer_checkpoint_malformed"
          )
        }
        state$all_records[[key]] <- record
        state$generation_record_keys <- c(state$generation_record_keys, key)
        state["best_record_key"] <- list(gepa_checkpoint_best_record_key(
          state$all_records,
          teleprompter@selection,
          metric_names
        ))
        state["active_candidate"] <- list(NULL)
        state["active_evaluation"] <- list(NULL)
        state$candidate_index <- as.integer(state$candidate_index + 1L)
        state <- gepa_checkpoint_refresh_generation_summary(
          state,
          teleprompter
        )
        save_checkpoint()
      } else if (identical(state$phase, "selecting")) {
        state <- gepa_checkpoint_update_selection(
          state,
          teleprompter,
          program,
          validation_dataset,
          discovery_dataset,
          metrics,
          component_specs,
          metric_names
        )
        save_checkpoint()
        if (optimizer_budget_stopped(budget)) {
          break
        }
        n_selectable_total <- sum(vapply(
          state$all_records,
          function(record) {
            isTRUE(record$complete) && isTRUE(record$candidate_valid)
          },
          logical(1)
        ))
        if (state$generation >= teleprompter@generations) {
          state$phase <- "complete"
          state$termination <- "generation_limit"
          save_checkpoint()
          next
        }
        if (n_selectable_total == 0L) {
          state$phase <- "complete"
          state$termination <- "no_selectable_candidates"
          save_checkpoint()
          next
        }
        state$generation <- as.integer(state$generation + 1L)
        state$phase <- "proposing"
        state$next_population <- list()
        state$next_proposal_index <- 1L
        state$candidate_index <- 1L
        state$generation_record_keys <- character()
        state["active_candidate"] <- list(NULL)
        state["active_evaluation"] <- list(NULL)
        save_checkpoint()
        next
      }

      if (
        state$phase %in%
          c("initializing", "proposing") &&
          !is.null(state$active_proposal)
      ) {
        plan <- state$active_proposal
        candidate <- gepa_checkpoint_decode_candidate(
          plan$candidate,
          program,
          component_specs
        )
        if (isTRUE(plan$mutation)) {
          failed_examples <- if (is.null(plan$parent1_record_key)) {
            list()
          } else {
            parent <- gepa_checkpoint_hydrate_record(
              state$all_records[[plan$parent1_record_key]],
              program,
              validation_dataset,
              discovery_dataset,
              metrics,
              component_specs,
              metric_threshold = teleprompter@metric_threshold
            )
            parent$failed_examples
          }
          working <- if (!is.null(plan$staged_candidate)) {
            gepa_checkpoint_decode_candidate(
              plan$staged_candidate,
              program,
              component_specs
            )
          } else {
            candidate
          }
          parent_id <- gepa_component_candidate_id(candidate)
          parent_lineage <- gepa_component_candidate_lineage(candidate)
          comp_ids <- plan$component_id
          next_comp_idx <- as.integer(plan$next_component_index %||% 1L)
          mutation_stopped <- FALSE

          while (next_comp_idx <= length(comp_ids)) {
            comp_id <- comp_ids[[next_comp_idx]]
            comp_unit_id <- if (length(comp_ids) == 1L) {
              plan$unit_id
            } else {
              paste0(plan$unit_id, ":component:", next_comp_idx)
            }
            step_proposed <- gepa_mutate_component_candidate(
              working,
              program = program,
              failed_examples = failed_examples,
              .llm = .reflection_llm,
              verbose = teleprompter@verbose,
              budget = budget,
              unit_id = comp_unit_id,
              component_id = comp_id,
              component_selector = component_selector,
              selector_context = plan$selector_context,
              failure_score = failure_score
            )
            unit_done <- optimizer_budget_unit_completed(budget, comp_unit_id)
            if (!unit_done && optimizer_budget_stopped(budget)) {
              mutation_stopped <- TRUE
              break
            }
            if (!unit_done && isTRUE(step_proposed$valid)) {
              cli::cli_abort(
                "GEPA reflection proposal returned without a completed budget unit",
                class = "dsprrr_optimizer_invariant_error"
              )
            }
            if (!unit_done && !isTRUE(step_proposed$valid)) {
              cli::cli_abort(
                "GEPA reflection proposal returned invalid without recording any budget unit",
                class = "dsprrr_optimizer_invariant_error"
              )
            }
            if (!isTRUE(step_proposed$valid)) {
              working <- gepa_atomic_invalid_candidate(
                candidate,
                step_proposed,
                step_proposed$failure
              )
              break
            }
            working <- step_proposed
            if (!identical(gepa_component_candidate_id(working), parent_id)) {
              working <- gepa_set_component_candidate_lineage(
                working,
                parents = parent_id,
                ancestors = c(parent_lineage$parents, parent_lineage$ancestors),
                tag = "reflective_mutation"
              )
            }
            next_comp_idx <- as.integer(next_comp_idx + 1L)
            plan$staged_candidate <- gepa_checkpoint_encode_candidate(working)
            plan$next_component_index <- next_comp_idx
            state$active_proposal <- plan
            save_checkpoint()
            if (
              next_comp_idx <= length(comp_ids) &&
                optimizer_budget_stopped(budget)
            ) {
              mutation_stopped <- TRUE
              break
            }
          }
          if (isTRUE(mutation_stopped)) {
            save_checkpoint()
            break
          }
          proposed <- working
        } else {
          proposed <- candidate
        }
        if (identical(plan$kind, "initial")) {
          state$population[[state$next_proposal_index]] <-
            gepa_checkpoint_encode_candidate(proposed)
          state$next_proposal_index <- as.integer(
            state$next_proposal_index + 1L
          )
          state["active_proposal"] <- list(NULL)
          if (state$next_proposal_index > teleprompter@population_size) {
            state$next_proposal_index <- 1L
            state$generation_screened_out <- 0L
            state$phase <- "evaluating"
          }
        } else {
          state$next_population[[state$next_proposal_index]] <-
            gepa_checkpoint_encode_candidate(proposed)
          state$next_proposal_index <- as.integer(
            state$next_proposal_index + 1L
          )
          state["active_proposal"] <- list(NULL)
          if (state$next_proposal_index > teleprompter@population_size) {
            state$population <- state$next_population
            state$next_population <- list()
            state$next_proposal_index <- 1L
            state$candidate_index <- 1L
            state$generation_record_keys <- character()
            state$generation_screened_out <- 0L
            state["active_candidate"] <- list(NULL)
            state["active_evaluation"] <- list(NULL)
            state$phase <- "evaluating"
          }
        }
        save_checkpoint()
        next
      }

      if (optimizer_budget_stopped(budget)) {
        break
      }
    }
  }

  if (!identical(state$phase, "complete")) {
    state <- gepa_checkpoint_update_selection(
      state,
      teleprompter,
      program,
      validation_dataset,
      discovery_dataset,
      metrics,
      component_specs,
      metric_names
    )
  }
  result <- gepa_checkpoint_finalize(
    teleprompter,
    program,
    state,
    budget,
    metrics,
    metric_names,
    component_specs,
    validation_dataset,
    discovery_dataset,
    task_chat_source,
    reflection_chat_source,
    .llm,
    .reflection_llm,
    trial_log
  )
  if (
    !isTRUE(context$resumed) ||
      !identical(state$phase, context$phase) ||
      !identical(state$phase, "complete")
  ) {
    save_checkpoint()
  }
  result
}
