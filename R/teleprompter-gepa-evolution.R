gepa_component_history_entry <- function(component, status, proposal = NULL) {
  list(
    component_id = component$id,
    kind = component$kind,
    path = component$path,
    status = status,
    error_class = proposal$error_class %||% NA_character_,
    error_message = proposal$error_message %||% NA_character_,
    unit_id = proposal$unit_id %||% NULL
  )
}

gepa_atomic_invalid_candidate <- function(original, staged, failure) {
  original$valid <- FALSE
  original$failure <- failure
  original$history <- staged$history
  original
}

gepa_propose_component_instructions <- function(
  instruction,
  failed_examples,
  .llm = NULL,
  verbose = FALSE,
  budget = NULL,
  unit_id = "gepa:component_reflection"
) {
  if (is.null(.llm)) {
    cli::cli_abort(
      c(
        "GEPA cannot reflect without a reflection Chat",
        "i" = "Supply {.arg .reflection_llm} to {.fn compile}.",
        "i" = paste(
          "An explicitly supplied {.arg .llm} remains a compatibility",
          "fallback."
        )
      ),
      class = "dsprrr_gepa_reflection_error"
    )
  }
  assert_ellmer_chat(.llm, arg = ".llm")
  .llm <- gepa_clone_reflection_chat(.llm)

  prompt <- gepa_reflection_prompt(instruction, failed_examples)
  type <- ellmer::type_object(instructions = ellmer::type_string())
  if (is.null(budget)) {
    result <- .llm$chat_structured(prompt, type = type, echo = "none")
  } else {
    request <- optimizer_budgeted_provider_call(
      budget = budget,
      model = .llm,
      stage = "gepa_reflection",
      unit_id = unit_id,
      call = function() {
        .llm$chat_structured(prompt, type = type, echo = "none")
      },
      success = function(value, condition) {
        is.null(condition) &&
          is.list(value) &&
          is.character(value$instructions) &&
          length(value$instructions) == 1L &&
          !is.na(value$instructions)
      }
    )
    if (!request$started) {
      return(instruction)
    }
    if (!is.null(request$condition)) {
      rlang::cnd_signal(request$condition)
    }
    result <- request$value
  }

  value <- if (is.list(result)) result[["instructions"]] else NULL
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value)
  ) {
    if (isTRUE(verbose)) {
      cli::cli_warn(
        "GEPA instruction proposer returned an invalid structured response"
      )
    }
    return(NULL)
  }
  value
}

gepa_mutate_component_candidate <- function(
  candidate,
  program,
  failed_examples,
  .llm = NULL,
  verbose = FALSE,
  budget = NULL,
  unit_id = "gepa:component_reflection",
  component_id = NULL,
  component_selector = "round_robin",
  selector_context = list(),
  failure_score = 0
) {
  gepa_validate_component_candidate(candidate, program = program)
  if (!isTRUE(candidate$valid)) {
    return(candidate)
  }
  ids <- names(candidate$components)
  if (length(ids) == 0L) {
    return(candidate)
  }
  component_ids <- if (is.null(component_id)) {
    gepa_component_selector_ids(
      component_selector,
      candidate,
      failed_examples = failed_examples,
      context = selector_context
    )
  } else {
    component_id
  }
  if (
    !is.character(component_ids) ||
      length(component_ids) == 0L ||
      anyNA(component_ids) ||
      anyDuplicated(component_ids) ||
      !all(component_ids %in% ids)
  ) {
    cli::cli_abort(
      "{.arg component_id} must identify one or more unique candidate components",
      class = "dsprrr_gepa_component_error"
    )
  }
  parent_id <- gepa_component_candidate_id(candidate)
  parent_lineage <- gepa_component_candidate_lineage(candidate)
  original <- candidate

  for (component_index in seq_along(component_ids)) {
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      return(original)
    }
    component_id <- component_ids[[component_index]]
    component_unit_id <- if (length(component_ids) == 1L) {
      unit_id
    } else {
      paste0(unit_id, ":component:", component_index)
    }
    materialized <- gepa_materialize_component_candidate(
      program,
      candidate,
      failure_score = failure_score
    )
    if (!materialized$ok) {
      return(gepa_atomic_invalid_candidate(
        original,
        candidate,
        list(
          error_class = materialized$error_class,
          error_message = materialized$error_message
        )
      ))
    }
    component <- candidate$components[[component_id]]

    if (identical(component$kind, "instructions")) {
      value <- gepa_propose_component_instructions(
        component$value,
        failed_examples = failed_examples,
        .llm = .llm,
        verbose = verbose,
        budget = budget,
        unit_id = component_unit_id
      )
      if (
        !is.character(value) ||
          length(value) != 1L ||
          is.na(value)
      ) {
        condition <- gepa_candidate_failure_condition(
          "GEPA instruction proposer returned an invalid value"
        )
        candidate$history <- append(
          candidate$history,
          list(gepa_component_history_entry(
            component,
            "invalid_proposal",
            gepa_flex_proposal(
              "invalid_proposal",
              component$value,
              condition,
              component_unit_id
            )
          ))
        )
        return(gepa_atomic_invalid_candidate(
          original,
          candidate,
          list(
            error_class = class(condition)[1L],
            error_message = conditionMessage(condition)
          )
        ))
      }
      candidate$components[[component_id]]$value <- value
      candidate$history <- append(
        candidate$history,
        list(gepa_component_history_entry(
          component,
          "proposed",
          gepa_flex_proposal(
            "proposed",
            value,
            unit_id = component_unit_id
          )
        ))
      )
      if (
        component_index < length(component_ids) &&
          !is.null(budget) &&
          optimizer_budget_stopped(budget)
      ) {
        return(original)
      }
      next
    }

    target <- gepa_component_target(materialized$program, component$path)
    proposal <- gepa_propose_flex_source(
      target,
      failed_examples = failed_examples,
      .llm = .llm,
      verbose = verbose,
      budget = budget,
      unit_id = component_unit_id,
      program = materialized$program,
      component_path = component$path
    )
    candidate$history <- append(
      candidate$history,
      list(gepa_component_history_entry(
        component,
        proposal$status,
        proposal
      ))
    )
    if (identical(proposal$status, "unchanged_budget_stop")) {
      return(original)
    }
    if (!proposal$valid) {
      return(gepa_atomic_invalid_candidate(
        original,
        candidate,
        list(
          error_class = proposal$error_class,
          error_message = proposal$error_message
        )
      ))
    }
    candidate$components[[component_id]]$value <- proposal$module_src
  }

  child_id <- gepa_component_candidate_id(candidate)
  if (!identical(child_id, parent_id)) {
    attr(candidate, "gepa_merge_subsample_records") <- NULL
    candidate <- gepa_set_component_candidate_lineage(
      candidate,
      parents = parent_id,
      ancestors = c(parent_lineage$parents, parent_lineage$ancestors),
      tag = "reflective_mutation"
    )
  }
  candidate
}

gepa_crossover_component_candidates <- function(parent1, parent2) {
  gepa_validate_component_candidate(parent1)
  gepa_validate_component_candidate(parent2)
  if (!identical(names(parent1$components), names(parent2$components))) {
    cli::cli_abort(
      "GEPA crossover parents have different component layouts",
      class = "dsprrr_gepa_candidate_error"
    )
  }
  child <- parent1
  attr(child, "gepa_merge_subsample_records") <- NULL
  for (id in names(child$components)) {
    left <- parent1$components[[id]]
    right <- parent2$components[[id]]
    if (
      !identical(left$kind, right$kind) ||
        !identical(left$path, right$path)
    ) {
      cli::cli_abort(
        "GEPA crossover parents have incompatible components",
        class = "dsprrr_gepa_candidate_error"
      )
    }
    selected <- if (stats::runif(1L) < 0.5) left else right
    # Complete component values are selected atomically. In particular, JSON
    # sources are never text-spliced or treated as executable code.
    child$components[[id]]$value <- selected$value
  }
  child$valid <- isTRUE(parent1$valid) && isTRUE(parent2$valid)
  # `x$failure <- NULL` would remove the required field from the candidate.
  child["failure"] <- list(NULL)
  child$history <- append(
    child$history,
    list(list(
      status = "component_crossover",
      parent_ids = c(
        gepa_component_candidate_id(parent1),
        gepa_component_candidate_id(parent2)
      )
    ))
  )
  gepa_set_component_candidate_lineage(
    child,
    parents = c(
      gepa_component_candidate_id(parent1),
      gepa_component_candidate_id(parent2)
    ),
    ancestors = c(
      gepa_component_candidate_lineage(parent1)$parents,
      gepa_component_candidate_lineage(parent1)$ancestors,
      gepa_component_candidate_lineage(parent2)$parents,
      gepa_component_candidate_lineage(parent2)$ancestors
    ),
    tag = "component_crossover"
  )
}

gepa_component_candidate_registry <- function(records) {
  registry <- list()
  for (record in records) {
    candidate <- record$candidate %||% NULL
    if (!inherits(candidate, "dsprrr_gepa_component_candidate")) {
      next
    }
    id <- gepa_component_candidate_id(candidate)
    if (is.null(registry[[id]])) {
      registry[[id]] <- list(
        candidate = candidate,
        score = as.numeric(record$scores[[1L]] %||% NA_real_),
        generation = as.integer(record$generation %||% 0L),
        index = as.integer(record$index %||% 0L)
      )
    }
  }
  registry
}

gepa_component_candidate_ancestors <- function(candidate, registry) {
  lineage <- gepa_component_candidate_lineage(candidate)
  pending <- c(lineage$parents, lineage$ancestors)
  found <- character()
  while (length(pending) > 0L) {
    id <- pending[[1L]]
    pending <- pending[-1L]
    if (id %in% found) {
      next
    }
    found <- c(found, id)
    ancestor <- registry[[id]]$candidate %||% NULL
    if (inherits(ancestor, "dsprrr_gepa_component_candidate")) {
      pending <- c(
        pending,
        gepa_component_candidate_lineage(ancestor)$parents,
        gepa_component_candidate_lineage(ancestor)$ancestors
      )
    }
  }
  found
}

gepa_merge_component_candidates <- function(
  parent1,
  parent2,
  registry,
  parent1_score,
  parent2_score
) {
  gepa_validate_component_candidate(parent1)
  gepa_validate_component_candidate(parent2)
  parent1_id <- gepa_component_candidate_id(parent1)
  parent2_id <- gepa_component_candidate_id(parent2)
  ancestors1 <- gepa_component_candidate_ancestors(parent1, registry)
  ancestors2 <- gepa_component_candidate_ancestors(parent2, registry)
  if (parent1_id %in% ancestors2 || parent2_id %in% ancestors1) {
    return(NULL)
  }
  common <- intersect(ancestors1, ancestors2)
  if (length(common) == 0L) {
    return(NULL)
  }
  order_key <- vapply(
    common,
    function(id) {
      entry <- registry[[id]]
      1000000 * (entry$generation %||% 0L) + (entry$index %||% 0L)
    },
    numeric(1)
  )
  ancestor_id <- common[[which.max(order_key)]]
  ancestor_entry <- registry[[ancestor_id]]
  ancestor <- ancestor_entry$candidate %||% NULL
  if (!inherits(ancestor, "dsprrr_gepa_component_candidate")) {
    return(NULL)
  }
  ancestor_score <- ancestor_entry$score %||% NA_real_
  if (
    anyNA(c(ancestor_score, parent1_score, parent2_score)) ||
      ancestor_score > parent1_score ||
      ancestor_score > parent2_score
  ) {
    return(NULL)
  }
  if (
    !identical(names(parent1$components), names(parent2$components)) ||
      !identical(names(parent1$components), names(ancestor$components))
  ) {
    return(NULL)
  }

  values <- function(candidate) {
    vapply(candidate$components, `[[`, character(1), "value")
  }
  ancestor_values <- values(ancestor)
  left_values <- values(parent1)
  right_values <- values(parent2)
  desirable <- (left_values == ancestor_values) !=
    (right_values == ancestor_values)
  if (!any(desirable)) {
    return(NULL)
  }

  child <- ancestor
  attr(child, "gepa_merge_subsample_records") <- NULL
  for (id in names(child$components)) {
    ancestor_value <- ancestor_values[[id]]
    left <- left_values[[id]]
    right <- right_values[[id]]
    selected <- if (identical(left, right)) {
      left
    } else if (identical(left, ancestor_value)) {
      right
    } else if (identical(right, ancestor_value)) {
      left
    } else if (parent1_score > parent2_score) {
      left
    } else if (parent2_score > parent1_score) {
      right
    } else if (stats::runif(1L) < 0.5) {
      left
    } else {
      right
    }
    child$components[[id]]$value <- selected
  }
  child$valid <- TRUE
  child["failure"] <- list(NULL)
  child$history <- append(
    child$history,
    list(list(
      status = "lineage_merge",
      parent_ids = c(parent1_id, parent2_id),
      ancestor_id = ancestor_id
    ))
  )
  gepa_set_component_candidate_lineage(
    child,
    parents = c(parent1_id, parent2_id),
    ancestors = c(
      gepa_component_candidate_lineage(parent1)$parents,
      gepa_component_candidate_lineage(parent1)$ancestors,
      gepa_component_candidate_lineage(parent2)$parents,
      gepa_component_candidate_lineage(parent2)$ancestors,
      ancestor_id
    ),
    ancestor = ancestor_id,
    tag = "lineage_merge"
  )
}

gepa_initial_component_population <- function(
  program,
  population_size,
  .llm = NULL,
  verbose = FALSE,
  budget = NULL,
  failure_score = 0,
  component_selector = "round_robin"
) {
  if (
    !is.numeric(population_size) ||
      length(population_size) != 1L ||
      is.na(population_size) ||
      !is.finite(population_size) ||
      population_size < 1 ||
      population_size != floor(population_size)
  ) {
    cli::cli_abort(
      "{.arg population_size} must be one positive integer",
      class = "dsprrr_gepa_component_error"
    )
  }
  population_size <- as.integer(population_size)
  baseline <- gepa_component_candidate(program)
  population <- vector("list", population_size)
  population[[1L]] <- baseline
  ids <- names(baseline$components)

  if (length(ids) == 0L) {
    return(list(baseline))
  }
  if (population_size == 1L) {
    return(population)
  }
  for (index in seq.int(2L, population_size)) {
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      break
    }
    component_id <- ids[((index - 2L) %% length(ids)) + 1L]
    population[[index]] <- gepa_mutate_component_candidate(
      baseline,
      program = program,
      failed_examples = list(),
      .llm = .llm,
      verbose = verbose,
      budget = budget,
      unit_id = paste0("gepa:initial_component_mutation:", index),
      component_id = if (identical(component_selector, "round_robin")) {
        component_id
      } else {
        NULL
      },
      component_selector = component_selector,
      selector_context = list(
        phase = "initialization",
        generation = 0L,
        index = index
      ),
      failure_score = failure_score
    )
  }
  purrr::compact(population)
}

gepa_component_select_parent <- function(records, ranks, crowding) {
  if (length(records) == 1L) {
    return(records[[1L]])
  }
  candidates <- sample(seq_along(records), size = 2L)
  left <- candidates[[1L]]
  right <- candidates[[2L]]
  if (ranks[[left]] < ranks[[right]]) {
    return(records[[left]])
  }
  if (ranks[[right]] < ranks[[left]]) {
    return(records[[right]])
  }
  if (crowding[[left]] >= crowding[[right]]) {
    records[[left]]
  } else {
    records[[right]]
  }
}

gepa_component_parent_records <- function(records, selection) {
  records <- Filter(gepa_component_record_selectable, records)
  if (!identical(selection, "pareto") || length(records) <= 1L) {
    return(records)
  }
  frontier <- gepa_component_validation_result(
    records,
    track_best_outputs = FALSE
  )$per_val_instance_best_candidates
  candidate_ids <- unique(unlist(frontier, use.names = FALSE))
  scores_matrix <- do.call(
    rbind,
    lapply(records, function(record) record$scores)
  )
  objective_ids <- vapply(
    records[pareto_frontier(scores_matrix)],
    function(record) {
      record$candidate_id %||%
        gepa_component_candidate_id(record$candidate)
    },
    character(1)
  )
  candidate_ids <- union(candidate_ids, objective_ids)
  if (length(candidate_ids) == 0L) {
    return(records)
  }
  selected <- Filter(
    function(record) {
      (record$candidate_id %||%
        gepa_component_candidate_id(record$candidate)) %in%
        candidate_ids
    },
    records
  )
  if (length(selected) > 0L) selected else records
}

gepa_merge_subsample_indices <- function(
  parent1,
  parent2,
  validation_dataset,
  subsample_size = 5L
) {
  n <- nrow(validation_dataset)
  if (n <= 0L) {
    return(integer())
  }
  eval1 <- parent1$primary_eval
  eval2 <- parent2$primary_eval
  if (
    !S7::S7_inherits(eval1, EvalResult) ||
      !S7::S7_inherits(eval2, EvalResult)
  ) {
    return(integer())
  }
  ex1 <- eval1@examples
  ex2 <- eval2@examples
  ids1 <- if ("row_id" %in% names(ex1)) {
    as.integer(ex1$row_id)
  } else {
    seq_len(nrow(ex1))
  }
  ids2 <- if ("row_id" %in% names(ex2)) {
    as.integer(ex2$row_id)
  } else {
    seq_len(nrow(ex2))
  }
  shared <- intersect(ids1, ids2)
  shared <- shared[!is.na(shared) & shared >= 1L & shared <= n]
  if (length(shared) == 0L) {
    return(integer())
  }
  k <- min(as.integer(subsample_size %||% 5L), length(shared))
  s1 <- as.numeric(ex1$score[match(shared, ids1)])
  s2 <- as.numeric(ex2$score[match(shared, ids2)])
  # Prioritize validation rows where parents disagree (complementary wins),
  # matching DSPy GEPA's merge subsample selection.
  diff_score <- abs(s1 - s2)
  diff_score[is.na(diff_score)] <- -1
  ord <- order(-diff_score, shared)
  sort(shared[ord[seq_len(k)]])
}

gepa_gate_merged_candidate <- function(
  merged,
  parent1,
  parent2,
  program,
  validation_dataset,
  primary_metric,
  .task_llm,
  control,
  budget,
  merge_subsample_size = 5L,
  merge_eval_cache = NULL,
  unit_id = "gepa:merge_gate",
  failure_score = 0
) {
  subsample_ids <- gepa_merge_subsample_indices(
    parent1,
    parent2,
    validation_dataset,
    subsample_size = merge_subsample_size
  )
  if (length(subsample_ids) == 0L) {
    return(list(
      accepted = TRUE,
      candidate = merged,
      cached = FALSE,
      records = NULL
    ))
  }

  ex1 <- parent1$primary_eval@examples
  ex2 <- parent2$primary_eval@examples
  ids1 <- if ("row_id" %in% names(ex1)) {
    as.integer(ex1$row_id)
  } else {
    seq_len(nrow(ex1))
  }
  ids2 <- if ("row_id" %in% names(ex2)) {
    as.integer(ex2$row_id)
  } else {
    seq_len(nrow(ex2))
  }
  p1_sub <- failure_adjusted_mean(as.numeric(ex1$score[match(
    subsample_ids,
    ids1
  )]))
  p2_sub <- failure_adjusted_mean(as.numeric(ex2$score[match(
    subsample_ids,
    ids2
  )]))
  parent_vals <- c(p1_sub, p2_sub)
  threshold <- if (all(is.na(parent_vals))) {
    NA_real_
  } else {
    max(parent_vals, na.rm = TRUE)
  }

  cand_id <- gepa_component_candidate_id(merged)
  cache_key <- paste0(cand_id, "::", paste(subsample_ids, collapse = ","))
  if (
    is.environment(merge_eval_cache) &&
      exists(cache_key, envir = merge_eval_cache, inherits = FALSE)
  ) {
    cached_entry <- get(cache_key, envir = merge_eval_cache, inherits = FALSE)
    merge_score <- cached_entry$score
    accepted <- is.na(threshold) ||
      (!is.na(merge_score) && merge_score >= threshold)
    if (isTRUE(accepted) && !is.null(cached_entry$records)) {
      attr(merged, "gepa_merge_subsample_records") <- list(
        candidate_id = cand_id,
        records = cached_entry$records,
        full_validation_complete = isTRUE(
          cached_entry$full_validation_complete
        ),
        eval_result = cached_entry$eval_result
      )
    }
    return(list(
      accepted = accepted,
      candidate = merged,
      merge_score = merge_score,
      threshold = threshold,
      cached = TRUE,
      records = cached_entry$records,
      full_validation_complete = isTRUE(cached_entry$full_validation_complete),
      eval_result = cached_entry$eval_result
    ))
  }

  mat <- gepa_materialize_component_candidate(
    program,
    merged,
    failure_score = failure_score
  )
  if (!mat$ok) {
    return(list(
      accepted = FALSE,
      candidate = merged,
      merge_score = NA_real_,
      threshold = threshold,
      cached = FALSE,
      records = NULL
    ))
  }

  sub_records <- list()
  sub_eval <- with_rollout_scope(
    unit_id,
    optimizer_eval_program(
      mat$program,
      validation_dataset,
      primary_metric,
      .llm = .task_llm,
      control = control,
      budget = budget,
      stage = "gepa_merge_gate",
      unit_id = unit_id,
      on_progress = function(rows, row_index, current_budget) {
        sub_records <<- rows
      },
      row_indices = subsample_ids,
      complete_unit = FALSE,
      .propagate_provider_errors = TRUE
    )
  )
  sub_records <- gepa_enrich_promoted_records(sub_records, sub_eval)
  completed_ids <- vapply(
    sub_records,
    function(row) as.integer(row$row_index %||% NA_integer_),
    integer(1)
  )
  subsample_complete <- all(as.integer(subsample_ids) %in% completed_ids)
  full_validation_complete <- subsample_complete &&
    all(seq_len(nrow(validation_dataset)) %in% completed_ids)
  merge_score <- sub_eval@mean_score
  if (is.environment(merge_eval_cache) && isTRUE(subsample_complete)) {
    assign(
      cache_key,
      list(
        score = merge_score,
        records = sub_records,
        full_validation_complete = full_validation_complete,
        eval_result = sub_eval
      ),
      envir = merge_eval_cache
    )
  }
  accepted <- isTRUE(subsample_complete) &&
    (is.na(threshold) ||
      (!is.na(merge_score) && merge_score >= threshold))
  # Only an accepted probe that continues to validation can defer its trial.
  # A cache hit or a preflight refusal did not evaluate any new rows.
  if (
    !is.null(budget) &&
      length(sub_records) > 0L &&
      (!accepted || optimizer_budget_stopped(budget))
  ) {
    optimizer_budget_count_trial(budget, "gepa_merge_gate", unit_id)
  }
  if (isTRUE(accepted) && length(sub_records) > 0L) {
    attr(merged, "gepa_merge_subsample_records") <- list(
      candidate_id = cand_id,
      records = sub_records,
      full_validation_complete = full_validation_complete,
      eval_result = sub_eval
    )
  }
  list(
    accepted = accepted,
    candidate = merged,
    merge_score = merge_score,
    threshold = threshold,
    cached = FALSE,
    records = sub_records,
    full_validation_complete = full_validation_complete,
    eval_result = sub_eval
  )
}

gepa_next_component_generation <- function(
  records,
  program,
  population_size,
  mutation_rate,
  crossover_rate,
  selection,
  .llm,
  verbose = FALSE,
  budget = NULL,
  generation = NA_integer_,
  failure_score = 0,
  component_selector = "round_robin",
  use_merge = TRUE,
  max_merges = Inf,
  all_records = records,
  validation_dataset = NULL,
  primary_metric = NULL,
  .task_llm = NULL,
  control = NULL,
  merge_subsample_size = 5L,
  merge_eval_cache = NULL,
  trials_per_candidate = 1L
) {
  records <- gepa_component_parent_records(records, selection)
  if (length(records) == 0L) {
    return(list())
  }
  scores_matrix <- do.call(
    rbind,
    lapply(records, function(record) record$scores)
  )
  if (selection == "pareto" && ncol(scores_matrix) > 1L) {
    ranks <- pareto_ranks(scores_matrix)
    crowding <- pareto_crowding_distance(scores_matrix, ranks)
  } else {
    primary <- scores_matrix[, 1L]
    primary[is.na(primary)] <- -Inf
    ranks <- rank(-primary, ties.method = "min")
    crowding <- primary
    crowding[is.infinite(crowding)] <- 0
  }

  registry <- gepa_component_candidate_registry(all_records)
  merge_invocations <- 0L
  lineage_merges <- 0L
  merge_gate_acceptances <- 0L
  merge_gate_rejections <- 0L
  merge_gate_cache_hits <- 0L
  pending_merge_trials <- character()
  population <- vector("list", population_size)
  for (index in seq_len(population_size)) {
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      break
    }
    parent1 <- gepa_component_select_parent(records, ranks, crowding)
    parent2 <- gepa_component_select_parent(records, ranks, crowding)
    child <- parent1$candidate
    attr(child, "gepa_merge_subsample_records") <- NULL
    fresh_merge <- FALSE
    if (stats::runif(1L) < crossover_rate) {
      merged <- NULL
      # Earlier children still need validation. Do not spend their last
      # available trial probing a later child before validation starts.
      can_probe <- is.null(budget$limits$max_trials) ||
        budget$trials + (index - 1) * trials_per_candidate <
          budget$limits$max_trials
      if (isTRUE(use_merge) && merge_invocations < max_merges && can_probe) {
        merge_invocations <- merge_invocations + 1L
        merged <- gepa_merge_component_candidates(
          parent1$candidate,
          parent2$candidate,
          registry = registry,
          parent1_score = parent1$scores[[1L]],
          parent2_score = parent2$scores[[1L]]
        )
        if (
          !is.null(merged) &&
            is.data.frame(validation_dataset) &&
            nrow(validation_dataset) > 0L &&
            is.function(primary_metric) &&
            (is.null(budget) || !optimizer_budget_stopped(budget))
        ) {
          gate <- gepa_gate_merged_candidate(
            merged = merged,
            parent1 = parent1,
            parent2 = parent2,
            program = program,
            validation_dataset = validation_dataset,
            primary_metric = primary_metric,
            .task_llm = .task_llm,
            control = control,
            budget = budget,
            merge_subsample_size = merge_subsample_size,
            merge_eval_cache = merge_eval_cache,
            unit_id = paste0(
              "gepa:generation:",
              generation,
              ":merge_gate:",
              index
            ),
            failure_score = failure_score
          )
          if (isTRUE(gate$cached)) {
            merge_gate_cache_hits <- merge_gate_cache_hits + 1L
          }
          if (isTRUE(gate$accepted)) {
            merged <- gate$candidate
            fresh_merge <- !isTRUE(gate$cached) && length(gate$records) > 0L
            merge_gate_acceptances <- merge_gate_acceptances + 1L
          } else {
            merged <- NULL
            merge_gate_rejections <- merge_gate_rejections + 1L
          }
        }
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
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      merge_attr <- attr(child, "gepa_merge_subsample_records", exact = TRUE)
      if (
        is.list(merge_attr) &&
          identical(
            merge_attr$candidate_id,
            gepa_component_candidate_id(child)
          ) &&
          isTRUE(merge_attr$full_validation_complete)
      ) {
        population[[index]] <- child
      }
      break
    }
    if (stats::runif(1L) < mutation_rate) {
      child <- gepa_mutate_component_candidate(
        child,
        program = program,
        failed_examples = parent1$failed_examples,
        .llm = .llm,
        verbose = verbose,
        budget = budget,
        unit_id = paste0(
          "gepa:generation:",
          generation,
          ":component_mutation:",
          index
        ),
        component_selector = component_selector,
        selector_context = list(
          phase = "search",
          generation = generation,
          index = index,
          parent_ids = c(
            gepa_component_candidate_id(parent1$candidate),
            gepa_component_candidate_id(parent2$candidate)
          )
        ),
        failure_score = failure_score
      )
    }
    if (fresh_merge && !is.null(budget)) {
      if (is.null(attr(child, "gepa_merge_subsample_records", exact = TRUE))) {
        # Mutation discarded the probe. The replacement is a new trial.
        optimizer_budget_count_trial(
          budget,
          "gepa_merge_gate",
          paste0("gepa:generation:", generation, ":merge_gate:", index)
        )
      } else {
        # Share validation's trial ID so a later budget stop can account for
        # queued probes without charging promoted candidates a second time.
        pending_merge_trials <- c(
          pending_merge_trials,
          paste0(
            "gepa:generation:",
            generation,
            ":candidate:",
            index,
            ":metric:1"
          )
        )
      }
    }
    population[[index]] <- child
  }
  population <- purrr::compact(population)
  attr(population, "pending_merge_trials") <- pending_merge_trials
  attr(population, "merge_invocations") <- merge_invocations
  attr(population, "lineage_merges") <- lineage_merges
  attr(population, "merge_gate_acceptances") <- merge_gate_acceptances
  attr(population, "merge_gate_rejections") <- merge_gate_rejections
  attr(population, "merge_gate_cache_hits") <- merge_gate_cache_hits
  population
}

gepa_teleprompter_property <- function(teleprompter, name, default) {
  tryCatch(
    S7::prop(teleprompter, name),
    error = function(error) default
  )
}

gepa_component_selector_label <- function(selector) {
  if (is.function(selector)) "custom" else selector
}

gepa_unique_component_records <- function(records) {
  unique <- list()
  for (record in records) {
    id <- record$candidate_id %||%
      gepa_component_candidate_id(record$candidate)
    if (is.null(unique[[id]])) {
      record$candidate_id <- id
      unique[[id]] <- record
    }
  }
  unname(unique)
}
