# GEPA support for declarative and interpreter-backed Flex components.
#
# This file deliberately stays separate from the GEPA-lite generation loop. It
# supplies a typed candidate protocol that compile_gepa() can opt into when a
# program contains Flex leaves. Source binding stays transactional; executable
# source is evaluated only by the Flex interpreter bridge during candidate
# evaluation.

gepa_flex_paths <- function(program, mutable_only = TRUE) {
  module_graph_check_program(program)
  if (
    !is.logical(mutable_only) ||
      length(mutable_only) != 1L ||
      is.na(mutable_only)
  ) {
    cli::cli_abort(
      "{.arg mutable_only} must be TRUE or FALSE",
      class = "dsprrr_gepa_component_error"
    )
  }

  modules <- if (isTRUE(mutable_only)) {
    named_parameters(program, include_root = TRUE, boundaries = "respect")
  } else {
    named_modules(
      program,
      include_root = TRUE,
      aliases = FALSE,
      boundaries = "cross"
    )
  }
  names(Filter(function(module) inherits(module, "FlexModule"), modules))
}

gepa_program_component_specs <- function(program) {
  module_graph_check_program(program)
  parameters <- named_parameters(
    program,
    include_root = TRUE,
    boundaries = "respect"
  )
  components <- list()

  for (path in names(parameters)) {
    parameter <- parameters[[path]]
    if (inherits(parameter, "FlexModule")) {
      id <- gepa_component_id("module_src", path)
      components[[id]] <- list(
        id = id,
        kind = "module_src",
        path = path,
        value = parameter$module_src
      )
    } else if (inherits(parameter, "PredictModule")) {
      # A Flex source is one complete GEPA component. Its outer instructions
      # remain task context for reflection, but are not evolved independently
      # from the source that implements the module.
      id <- gepa_component_id("instructions", path)
      components[[id]] <- list(
        id = id,
        kind = "instructions",
        path = path,
        value = parameter$signature@instructions
      )
    }
  }

  components
}

gepa_component_id <- function(kind, path) paste0(kind, "::", path)

gepa_component_candidate <- function(program) {
  structure(
    list(
      components = gepa_program_component_specs(program),
      valid = TRUE,
      failure = NULL,
      history = list()
    ),
    class = c("dsprrr_gepa_component_candidate", "list")
  )
}

gepa_component_candidate_id <- function(candidate) {
  gepa_validate_component_candidate(candidate)
  values <- lapply(candidate$components, function(component) {
    component[c("kind", "path", "value")]
  })
  paste0(
    "candidate:",
    substr(
      digest::digest(values, algo = "sha256", serialize = TRUE),
      1L,
      16L
    )
  )
}

gepa_component_candidate_lineage <- function(candidate) {
  gepa_validate_component_candidate(candidate)
  attr(candidate, "gepa_lineage", exact = TRUE) %||%
    list(
      parents = character(),
      ancestors = character(),
      ancestor = NULL,
      tag = "seed"
    )
}

gepa_set_component_candidate_lineage <- function(
  candidate,
  parents = character(),
  ancestors = character(),
  ancestor = NULL,
  tag
) {
  gepa_validate_component_candidate(candidate)
  parents <- unique(as.character(parents))
  ancestors <- unique(as.character(ancestors))
  if (
    anyNA(c(parents, ancestors)) ||
      !all(nzchar(c(parents, ancestors)))
  ) {
    cli::cli_abort(
      "GEPA candidate lineage IDs must be non-empty strings",
      class = "dsprrr_optimizer_invariant_error"
    )
  }
  attr(candidate, "gepa_lineage") <- list(
    parents = parents,
    ancestors = setdiff(ancestors, parents),
    ancestor = ancestor,
    tag = tag
  )
  candidate
}

gepa_component_selector_ids <- function(
  selector,
  candidate,
  failed_examples = list(),
  context = list()
) {
  gepa_validate_component_candidate(candidate)
  ids <- names(candidate$components)
  if (length(ids) == 0L) {
    return(character())
  }

  selected <- if (is.function(selector)) {
    selector(
      component_ids = ids,
      candidate = candidate,
      failed_examples = failed_examples,
      context = context
    )
  } else {
    if (
      !is.character(selector) ||
        length(selector) != 1L ||
        is.na(selector) ||
        !selector %in% c("round_robin", "all")
    ) {
      cli::cli_abort(
        c(
          "Invalid GEPA component selector",
          "i" = "Use {.val round_robin}, {.val all}, or a selector function."
        ),
        class = "dsprrr_gepa_component_selector_error"
      )
    }
    if (identical(selector, "all")) {
      ids
    } else {
      prior <- sum(vapply(
        candidate$history,
        function(entry) {
          is.list(entry) &&
            !is.null(entry$component_id) &&
            entry$component_id %in% ids
        },
        logical(1)
      ))
      ids[[(prior %% length(ids)) + 1L]]
    }
  }

  if (
    !is.character(selected) ||
      length(selected) == 0L ||
      anyNA(selected) ||
      !all(nzchar(selected)) ||
      anyDuplicated(selected) ||
      !all(selected %in% ids)
  ) {
    cli::cli_abort(
      "GEPA component selector must return one or more unique component IDs",
      class = "dsprrr_gepa_component_selector_error"
    )
  }
  selected
}

gepa_validate_component_candidate <- function(candidate, program = NULL) {
  if (!inherits(candidate, "dsprrr_gepa_component_candidate")) {
    cli::cli_abort(
      "GEPA component candidate has an invalid class",
      class = "dsprrr_gepa_candidate_error"
    )
  }
  required <- c("components", "valid", "failure", "history")
  if (
    !is.list(candidate) ||
      !identical(sort(names(candidate)), sort(required))
  ) {
    cli::cli_abort(
      "GEPA component candidate is malformed",
      class = "dsprrr_gepa_candidate_error"
    )
  }
  if (
    !is.logical(candidate$valid) ||
      length(candidate$valid) != 1L ||
      is.na(candidate$valid)
  ) {
    cli::cli_abort(
      "GEPA component candidate validity must be TRUE or FALSE",
      class = "dsprrr_gepa_candidate_error"
    )
  }
  if (!is.list(candidate$history)) {
    cli::cli_abort(
      "GEPA component candidate history must be a list",
      class = "dsprrr_gepa_candidate_error"
    )
  }
  if (!is.null(candidate$failure)) {
    valid_failure <- is.list(candidate$failure) &&
      identical(
        sort(names(candidate$failure)),
        sort(c("error_class", "error_message"))
      ) &&
      all(vapply(
        candidate$failure,
        function(value) {
          is.character(value) && length(value) == 1L && !is.na(value)
        },
        logical(1)
      ))
    if (!valid_failure) {
      cli::cli_abort(
        "GEPA component candidate failure data is malformed",
        class = "dsprrr_gepa_candidate_error"
      )
    }
  }
  if (
    !is.list(candidate$components) ||
      (length(candidate$components) > 0L &&
        is.null(names(candidate$components)))
  ) {
    cli::cli_abort(
      "GEPA candidate components must be a named list",
      class = "dsprrr_gepa_candidate_error"
    )
  }
  if (anyDuplicated(names(candidate$components))) {
    cli::cli_abort(
      "GEPA candidate component IDs must be unique",
      class = "dsprrr_gepa_candidate_error"
    )
  }

  for (id in names(candidate$components)) {
    component <- candidate$components[[id]]
    if (
      !is.list(component) ||
        !identical(
          sort(names(component)),
          sort(c("id", "kind", "path", "value"))
        )
    ) {
      cli::cli_abort(
        "GEPA candidate component {.val {id}} is malformed",
        class = "dsprrr_gepa_candidate_error"
      )
    }
    scalar_strings <- vapply(
      component[c("id", "kind", "path", "value")],
      function(value) {
        is.character(value) &&
          length(value) == 1L &&
          !is.na(value)
      },
      logical(1)
    )
    if (!all(scalar_strings)) {
      cli::cli_abort(
        "GEPA candidate component {.val {id}} must contain scalar strings",
        class = "dsprrr_gepa_candidate_error"
      )
    }
    if (!identical(component$id, id)) {
      cli::cli_abort(
        "GEPA candidate component ID does not match its list key",
        class = "dsprrr_gepa_candidate_error"
      )
    }
    if (!component$kind %in% c("instructions", "module_src")) {
      cli::cli_abort(
        "Unknown GEPA component kind {.val {component$kind}}",
        class = "dsprrr_gepa_candidate_error"
      )
    }
    expected_id <- gepa_component_id(component$kind, component$path)
    if (!identical(component$id, expected_id)) {
      cli::cli_abort(
        "GEPA component identity is inconsistent",
        class = "dsprrr_gepa_candidate_error"
      )
    }
  }

  if (!is.null(program)) {
    expected <- gepa_program_component_specs(program)
    if (!identical(names(candidate$components), names(expected))) {
      cli::cli_abort(
        "GEPA candidate does not contain the complete program component set",
        class = "dsprrr_gepa_candidate_error"
      )
    }
    for (id in names(expected)) {
      actual <- candidate$components[[id]]
      spec <- expected[[id]]
      if (
        !identical(actual$kind, spec$kind) ||
          !identical(actual$path, spec$path)
      ) {
        cli::cli_abort(
          "GEPA candidate component layout does not match the program graph",
          class = "dsprrr_gepa_candidate_error"
        )
      }
    }
  }

  invisible(candidate)
}

gepa_component_target <- function(program, path) {
  modules <- named_modules(
    program,
    include_root = TRUE,
    aliases = FALSE,
    boundaries = "cross"
  )
  target <- modules[[path]]
  if (is.null(target)) {
    cli::cli_abort(
      "GEPA component path {.val {path}} disappeared from the copied program",
      class = c(
        "dsprrr_gepa_component_path_error",
        "dsprrr_optimizer_invariant_error"
      )
    )
  }
  target
}

gepa_failure_score <- function(value) {
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !is.finite(value)
  ) {
    cli::cli_abort(
      "{.arg failure_score} must be one finite number",
      class = "dsprrr_gepa_component_error"
    )
  }
  as.numeric(value)
}

gepa_candidate_failure_condition <- function(message, parent = NULL) {
  rlang::error_cnd(
    class = c("dsprrr_gepa_invalid_candidate", "dsprrr_gepa_candidate_error"),
    message = message,
    parent = parent
  )
}

gepa_failed_materialization <- function(candidate, failure_score, condition) {
  structure(
    list(
      ok = FALSE,
      selectable = FALSE,
      program = NULL,
      candidate = candidate,
      failure_score = failure_score,
      failure_kind = "candidate",
      condition = condition,
      error_class = class(condition)[1L],
      error_message = conditionMessage(condition)
    ),
    class = c("dsprrr_gepa_candidate_materialization", "list")
  )
}

gepa_clone_component_program <- function(program) {
  tryCatch(
    module_graph_copy(program, leaf_deepcopy = FALSE),
    dsprrr_module_graph_copy_clone = function(error) {
      cli::cli_abort(
        "Cannot copy a module for GEPA component evaluation",
        class = "dsprrr_optimizer_invariant_error",
        parent = error
      )
    },
    dsprrr_module_graph_copy_error = function(error) {
      cli::cli_abort(
        "{conditionMessage(error)}",
        class = c(
          "dsprrr_gepa_component_copy_error",
          "dsprrr_optimizer_invariant_error"
        ),
        parent = error
      )
    }
  )
}

gepa_materialize_component_candidate <- function(
  program,
  candidate,
  failure_score = 0
) {
  module_graph_check_program(program)
  failure_score <- gepa_failure_score(failure_score)

  validation_error <- tryCatch(
    {
      gepa_validate_component_candidate(candidate, program = program)
      NULL
    },
    error = function(error) error
  )
  if (!is.null(validation_error)) {
    if (!inherits(validation_error, "dsprrr_gepa_candidate_error")) {
      rlang::cnd_signal(validation_error)
    }
    return(gepa_failed_materialization(
      candidate,
      failure_score,
      gepa_candidate_failure_condition(
        conditionMessage(validation_error),
        parent = validation_error
      )
    ))
  }
  if (!isTRUE(candidate$valid)) {
    message <- candidate$failure$error_message %||%
      "GEPA candidate was marked invalid during proposal"
    return(gepa_failed_materialization(
      candidate,
      failure_score,
      gepa_candidate_failure_condition(message)
    ))
  }

  # Clone every graph identity once, then restore children through the graph
  # adapters. This keeps aliases shared and never mutates an original leaf,
  # including for composites without a bespoke `$deepcopy()` method.
  copied <- gepa_clone_component_program(program)
  kinds <- vapply(candidate$components, `[[`, character(1), "kind")
  apply_order <- c(which(kinds == "instructions"), which(kinds == "module_src"))
  bind_error <- NULL

  for (index in apply_order) {
    component <- candidate$components[[index]]
    target <- gepa_component_target(copied, component$path)
    if (identical(component$kind, "instructions")) {
      target$apply_optimization_params(list(instructions = component$value))
      next
    }
    if (!inherits(target, "FlexModule") || !is.function(target$bind)) {
      cli::cli_abort(
        "GEPA module_src component no longer targets a Flex module",
        class = c(
          "dsprrr_gepa_component_path_error",
          "dsprrr_optimizer_invariant_error"
        )
      )
    }
    bind_error <- tryCatch(
      {
        target$bind(component$value)
        NULL
      },
      error = function(error) error
    )
    if (!is.null(bind_error)) {
      if (!inherits(bind_error, "dsprrr_flex_source_error")) {
        rlang::cnd_signal(bind_error)
      }
      break
    }
  }

  if (!is.null(bind_error)) {
    return(gepa_failed_materialization(
      candidate,
      failure_score,
      gepa_candidate_failure_condition(
        conditionMessage(bind_error),
        parent = bind_error
      )
    ))
  }

  structure(
    list(
      ok = TRUE,
      selectable = TRUE,
      program = copied,
      candidate = candidate,
      failure_score = NA_real_,
      failure_kind = NULL,
      condition = NULL,
      error_class = NA_character_,
      error_message = NA_character_
    ),
    class = c("dsprrr_gepa_candidate_materialization", "list")
  )
}

gepa_invalid_candidate_eval <- function(
  program,
  dataset,
  materialization
) {
  if (!inherits(materialization, "dsprrr_gepa_candidate_materialization")) {
    cli::cli_abort(
      "Invalid GEPA candidate materialization result",
      class = "dsprrr_optimizer_invariant_error"
    )
  }
  n <- nrow(dataset)
  examples <- tibble::tibble(
    row_id = seq_len(n),
    score = rep(materialization$failure_score, n),
    error = rep(materialization$error_message, n),
    error_class = rep(materialization$error_class, n),
    predicted = rep(list(NA), n),
    feedback = rep(materialization$error_message, n),
    program_trace = rep(list(NULL), n)
  )
  for (name in get_input_names(program$signature)) {
    if (name %in% names(dataset)) {
      examples[[paste0("input_", name)]] <- dataset[[name]]
    }
  }

  EvalResult(
    examples = examples,
    mean_score = if (n > 0L) materialization$failure_score else NA_real_,
    n_evaluated = 0L,
    n_errors = as.integer(n),
    input_tokens = 0L,
    output_tokens = 0L,
    total_tokens = 0L,
    total_cost = 0,
    provider_calls = 0L,
    metric_calls = 0L,
    provider_usage_unknown = FALSE,
    token_usage_unknown = FALSE,
    trace_context = current_trace_context()
  )
}

gepa_record_invalid_candidate <- function(
  eval_result,
  budget,
  stage,
  unit_id,
  condition = NULL
) {
  if (is.null(budget)) {
    return(TRUE)
  }
  can_start <- optimizer_budget_preflight(
    budget,
    stage = stage,
    planned = list(trials = 1L),
    unit_id = unit_id,
    work_unit = "optimizer_trial",
    max_started = 0L,
    planned_outcomes = 1L
  )
  if (!can_start) {
    return(FALSE)
  }
  # The row-aligned EvalResult is audit evidence for one malformed proposal,
  # not evidence of N independent runtime/provider failures.
  record_optimizer_outcome(
    budget,
    success = FALSE,
    stage = stage,
    condition = condition
  )
  optimizer_budget_count_trial(budget, stage, unit_id)
  optimizer_budget_complete_unit(budget, unit_id)
  TRUE
}

gepa_minibatch_indices <- function(n, minibatch_size = NULL, step = 1L) {
  n <- as.integer(n)
  if (n <= 0L) {
    return(integer())
  }
  if (is.null(minibatch_size) || minibatch_size >= n) {
    return(seq_len(n))
  }
  k <- as.integer(minibatch_size)
  offset <- ((as.integer(step) - 1L) * k) %% n
  sort(((offset + seq_len(k) - 1L) %% n) + 1L)
}

gepa_discovery_target_rows <- function(discovery_dataset, teleprompter) {
  n <- nrow(discovery_dataset)
  minibatch_size <- gepa_teleprompter_property(
    teleprompter,
    "minibatch_size",
    NULL
  )
  if (is.null(minibatch_size) || minibatch_size >= n) {
    as.integer(n)
  } else {
    as.integer(minibatch_size)
  }
}

gepa_parent_minibatch_score <- function(
  candidate,
  selectable_records,
  row_indices
) {
  parent_ids <- gepa_component_candidate_lineage(candidate)$parents
  if (length(parent_ids) == 0L || length(selectable_records) == 0L) {
    return(NULL)
  }
  candidate_id <- gepa_component_candidate_id(candidate)
  if (candidate_id %in% parent_ids) {
    return(NULL)
  }
  parent_scores <- numeric()
  for (record in selectable_records) {
    rec_id <- record$candidate_id %||%
      gepa_component_candidate_id(record$candidate)
    if (!rec_id %in% parent_ids) {
      next
    }
    eval_res <- record$primary_eval
    if (!S7::S7_inherits(eval_res, EvalResult)) {
      next
    }
    examples <- eval_res@examples
    row_ids <- if ("row_id" %in% names(examples)) {
      as.integer(examples$row_id)
    } else {
      seq_len(nrow(examples))
    }
    matched <- match(row_indices, row_ids)
    if (anyNA(matched)) {
      next
    }
    parent_scores <- c(
      parent_scores,
      failure_adjusted_mean(as.numeric(examples$score[matched]))
    )
  }
  if (length(parent_scores) == 0L) {
    return(NULL)
  }
  if (all(is.na(parent_scores))) {
    return(NA_real_)
  }
  max(parent_scores, na.rm = TRUE)
}

gepa_score_row_prediction <- function(
  prediction,
  expected_row,
  metric,
  row_index,
  primary_row = NULL,
  program_trace = NULL
) {
  prediction_failed <- !is.null(primary_row) &&
    optimizer_error_present(primary_row$error) &&
    (is.null(prediction) ||
      (length(prediction) == 1L && is.atomic(prediction) && is.na(prediction)))

  if (prediction_failed) {
    return(list(
      row_index = as.integer(row_index),
      score = NA_real_,
      error = as.character(primary_row$error),
      predicted = prediction,
      feedback = as.character(primary_row$feedback %||% NA_character_),
      program_trace = program_trace,
      input_tokens = 0L,
      output_tokens = 0L,
      total_tokens = 0L,
      total_cost = 0,
      provider_calls = 0L,
      metric_calls = 0L,
      provider_usage_unknown = FALSE,
      tokens_unknown = FALSE,
      latency_ms = 0
    ))
  }

  err_msg <- NA_character_
  feedback <- NA_character_
  score <- tryCatch(
    {
      normalized <- normalize_metric_result(
        invoke_metric(metric, prediction, expected_row, program_trace)
      )
      feedback <- normalized$feedback
      as.numeric(normalized$score)
    },
    error = function(e) {
      err_msg <<- conditionMessage(e)
      cli::cli_warn(
        c(
          "Metric evaluation failed for row {row_index}",
          "x" = err_msg
        ),
        class = "dsprrr_metric_error"
      )
      NA_real_
    }
  )

  list(
    row_index = as.integer(row_index),
    score = score,
    error = err_msg,
    predicted = prediction,
    feedback = feedback,
    program_trace = program_trace,
    input_tokens = 0L,
    output_tokens = 0L,
    total_tokens = 0L,
    total_cost = 0,
    provider_calls = 0L,
    metric_calls = 1L,
    provider_usage_unknown = FALSE,
    tokens_unknown = FALSE,
    latency_ms = 0
  )
}

gepa_enrich_promoted_records <- function(records, eval_result) {
  if (
    !is.list(records) ||
      length(records) == 0L ||
      !S7::S7_inherits(eval_result, EvalResult) ||
      nrow(eval_result@examples) == 0L
  ) {
    return(records)
  }
  ex <- eval_result@examples
  ex_row_ids <- if ("row_id" %in% names(ex)) {
    as.integer(ex$row_id)
  } else {
    seq_len(nrow(ex))
  }
  has_pred <- "predicted" %in% names(ex)
  has_trace <- "program_trace" %in% names(ex)
  lapply(records, function(rec) {
    idx <- as.integer(rec$row_index %||% NA_integer_)
    pos <- match(idx, ex_row_ids)
    if (!is.na(pos)) {
      if (has_pred) {
        rec["predicted"] <- list(ex$predicted[[pos]])
      }
      if (has_trace) {
        rec["program_trace"] <- list(ex$program_trace[[pos]])
      }
    }
    rec
  })
}

gepa_score_predictions_with_metric <- function(
  dataset,
  metric,
  budget = NULL,
  stage,
  unit_id,
  primary_eval = NULL,
  primary_rows = NULL,
  partial_records = list(),
  on_progress = NULL,
  checkpoint_projection = NULL
) {
  n <- nrow(dataset)
  records <- optimizer_eval_restore_records(partial_records)

  if (n == 0L) {
    if (!is.null(budget) && !optimizer_budget_unit_completed(budget, unit_id)) {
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
          completed = FALSE,
          rows = list()
        ))
      }
      optimizer_budget_count_trial(budget, stage, unit_id)
      optimizer_budget_complete_unit(budget, unit_id)
      if (is.function(on_progress)) {
        on_progress(list())
      }
    }
    return(list(
      eval_result = optimizer_combine_eval_records(list(), dataset),
      completed = TRUE,
      rows = list()
    ))
  }

  # Index primary predictions by dataset row_index
  primary_by_row <- vector("list", n)
  if (!is.null(primary_rows)) {
    for (row in primary_rows) {
      idx <- as.integer(row$row_index)
      if (!is.na(idx) && idx >= 1L && idx <= n) {
        primary_by_row[[idx]] <- row
      }
    }
  } else if (S7::S7_inherits(primary_eval, EvalResult)) {
    ex <- primary_eval@examples
    ex_row_ids <- if ("row_id" %in% names(ex)) {
      as.integer(ex$row_id)
    } else {
      seq_len(nrow(ex))
    }
    has_pred <- "predicted" %in% names(ex)
    has_err <- "error" %in% names(ex)
    has_fb <- "feedback" %in% names(ex)
    has_trace <- "program_trace" %in% names(ex)
    for (pos in seq_len(nrow(ex))) {
      idx <- ex_row_ids[[pos]]
      if (!is.na(idx) && idx >= 1L && idx <= n) {
        primary_by_row[[idx]] <- list(
          row_index = idx,
          predicted = if (has_pred) ex$predicted[[pos]] else NA,
          error = if (has_err) {
            as.character(ex$error[[pos]] %||% NA_character_)
          } else {
            NA_character_
          },
          feedback = if (has_fb) {
            as.character(ex$feedback[[pos]] %||% NA_character_)
          } else {
            NA_character_
          },
          program_trace = if (has_trace) ex$program_trace[[pos]] else NULL
        )
      }
    }
  }

  if (length(records) == 0L && !is.null(budget)) {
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
        eval_result = optimizer_combine_eval_records(records, dataset),
        completed = FALSE,
        rows = records
      ))
    }
  }

  completed_rows <- if (length(records) == 0L) {
    integer()
  } else {
    vapply(records, `[[`, integer(1), "row_index")
  }

  for (row_index in seq_len(n)) {
    if (row_index %in% completed_rows) {
      next
    }
    row_unit_id <- paste0(unit_id, ":row:", row_index)
    if (!is.null(budget)) {
      if (
        !optimizer_budget_preflight(
          budget,
          stage,
          planned = list(metric_calls = 1L),
          unit_id = row_unit_id,
          work_unit = "evaluation_row",
          max_started = 0L
        )
      ) {
        break
      }
    }

    primary_row <- primary_by_row[[row_index]]
    prediction <- if (is.null(primary_row)) NA else primary_row$predicted
    program_trace <- if (is.null(primary_row)) {
      NULL
    } else {
      primary_row$program_trace
    }
    row_record <- gepa_score_row_prediction(
      prediction = prediction,
      expected_row = dataset[row_index, , drop = FALSE],
      metric = metric,
      row_index = row_index,
      primary_row = primary_row,
      program_trace = program_trace
    )

    if (!is.null(budget)) {
      record_optimizer_usage(
        budget,
        list(
          metric_calls = as.integer(row_record$metric_calls),
          provider_calls = 0L,
          input_tokens = 0L,
          output_tokens = 0L,
          total_tokens = 0L,
          total_cost = 0,
          provider_usage_unknown = FALSE,
          token_usage_unknown = FALSE
        ),
        stage = stage,
        unit_id = row_unit_id,
        work_unit = "evaluation_row",
        max_started = 1L
      )
      row_error <- optimizer_error_present(row_record$error) ||
        is.na(row_record$score)
      record_optimizer_outcome(
        budget,
        success = !row_error,
        stage = stage,
        condition = if (
          row_error && optimizer_error_present(row_record$error)
        ) {
          optimizer_error_condition(row_record$error)
        } else if (row_error) {
          simpleError("Metric returned NA score")
        } else {
          NULL
        }
      )
      optimizer_budget_complete_unit(budget, row_unit_id)
    }

    records[[length(records) + 1L]] <- row_record
    if (is.function(on_progress)) {
      projected <- if (is.function(checkpoint_projection)) {
        checkpoint_projection(records)
      } else {
        records
      }
      on_progress(projected)
    }
    if (!is.null(budget) && optimizer_budget_stopped(budget)) {
      break
    }
  }

  eval_result <- optimizer_combine_eval_records(records, dataset)
  if (!is.null(budget)) {
    if (length(records) > 0L) {
      optimizer_budget_count_trial(budget, stage, unit_id)
    }
    if (length(records) == n) {
      optimizer_budget_complete_unit(budget, unit_id)
    }
  }
  completed <- if (is.null(budget)) {
    length(records) == n
  } else {
    optimizer_budget_unit_completed(budget, unit_id)
  }
  projected_rows <- if (is.function(checkpoint_projection)) {
    checkpoint_projection(records)
  } else {
    records
  }
  list(
    eval_result = eval_result,
    completed = completed,
    rows = projected_rows
  )
}

gepa_evaluate_component_candidate <- function(
  program,
  candidate,
  dataset,
  metric,
  .llm = NULL,
  control = NULL,
  budget = NULL,
  stage,
  unit_id,
  failure_score = 0,
  .propagate_provider_errors = TRUE,
  ...
) {
  materialization <- gepa_materialize_component_candidate(
    program,
    candidate,
    failure_score = failure_score
  )
  if (!materialization$ok) {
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
    return(structure(
      list(
        eval_result = eval_result,
        program = NULL,
        materialization = materialization,
        selectable = FALSE,
        completed = completed,
        failure_kind = "candidate"
      ),
      class = c("dsprrr_gepa_candidate_evaluation", "list")
    ))
  }

  # Do not catch evaluation errors here. optimizer_eval_candidate() already
  # keeps ordinary row failures aligned, while provider/infrastructure errors
  # that it deliberately raises must retain their original condition class.
  eval_result <- optimizer_eval_candidate(
    materialization$program,
    dataset,
    metric,
    .llm = .llm,
    control = control,
    budget = budget,
    stage = stage,
    unit_id = unit_id,
    .propagate_provider_errors = .propagate_provider_errors,
    ...
  )
  completed <- if (is.null(budget)) {
    TRUE
  } else {
    optimizer_budget_unit_completed(budget, unit_id)
  }
  structure(
    list(
      eval_result = eval_result,
      program = materialization$program,
      materialization = materialization,
      selectable = isTRUE(completed),
      completed = completed,
      failure_kind = NULL
    ),
    class = c("dsprrr_gepa_candidate_evaluation", "list")
  )
}

gepa_signature_contract <- function(signature) {
  inputs <- lapply(signature@inputs, function(input) {
    list(
      name = input$name,
      description = input$description %||% "",
      schema = flex_type_schema(input$type)
    )
  })
  outputs <- lapply(
    names(flex_signature_output_types(signature)),
    function(name) {
      schema <- flex_type_schema(
        flex_signature_output_types(signature)[[name]]
      )
      list(
        name = name,
        description = schema$description %||% "",
        schema = schema
      )
    }
  )
  list(
    instructions = signature@instructions,
    inputs = inputs,
    outputs = outputs
  )
}

gepa_flex_tool_contract <- function(tool, name) {
  if (inherits(tool, "ellmer::ToolDef")) {
    props <- tryCatch(S7::props(tool), error = function(error) list())
    arguments <- props$arguments %||% NULL
    return(list(
      name = name,
      kind = "tool_def",
      description = props$description %||% "",
      arguments_schema = if (is.null(arguments)) {
        NULL
      } else {
        flex_type_schema(arguments)
      }
    ))
  }

  if (is.function(tool)) {
    tool_formals <- as.list(formals(tool))
    formal_names <- names(tool_formals)
    defaults <- lapply(tool_formals, function(value) {
      text <- paste(deparse(value, width.cutoff = 120L), collapse = " ")
      if (nzchar(text)) text else NULL
    })
    names(defaults) <- formal_names
    return(list(
      name = name,
      kind = "function",
      arguments = formal_names,
      required = formal_names[
        vapply(
          defaults,
          is.null,
          logical(1)
        ) &
          formal_names != "..."
      ],
      defaults = purrr::compact(defaults)
    ))
  }
}

gepa_flex_contract <- function(module, program = module) {
  list(
    task_objective = program$signature@instructions,
    root_signature = gepa_signature_contract(program$signature),
    component_signature = gepa_signature_contract(module$signature),
    source_format = module$source_format,
    max_predictor_calls = module$max_predictor_calls,
    max_tool_calls = module$max_tool_calls,
    require_sandbox = module$require_sandbox,
    available_tools = lapply(names(module$tools), function(name) {
      gepa_flex_tool_contract(module$tools[[name]], name)
    }),
    available_primitives = c(
      "Predict",
      "ChainOfThought",
      "ReAct",
      "ReActV2",
      "RLM",
      "CodeAct",
      "ProgramOfThought",
      "Prediction",
      "Tool"
    )
  )
}

gepa_flex_json <- function(value) {
  tryCatch(
    as.character(jsonlite::toJSON(
      value,
      auto_unbox = TRUE,
      dataframe = "rows",
      null = "null",
      na = "null",
      digits = NA,
      pretty = FALSE
    )),
    error = function(error) {
      as.character(jsonlite::toJSON(
        paste(
          utils::capture.output(utils::str(value, give.attr = FALSE)),
          collapse = " "
        ),
        auto_unbox = TRUE
      ))
    }
  )
}

gepa_flex_component_evidence <- function(
  program,
  component_path,
  example
) {
  root <- list(
    scope = "root_program",
    inputs = example$inputs %||% list(),
    output = example$predicted %||% NA
  )
  if (
    identical(component_path, "$") ||
      is.null(program) ||
      !inherits(program, "PipelineModule") ||
      is.null(example$program_trace)
  ) {
    return(root)
  }

  segments <- module_graph_list_segments(program$steps)
  step_root <- module_graph_append_path("$", "steps")
  step_paths <- vapply(
    segments,
    function(segment) module_graph_append_path(step_root, segment),
    character(1)
  )
  matches <- which(vapply(
    step_paths,
    function(path) {
      identical(component_path, path) ||
        startsWith(component_path, paste0(path, "/"))
    },
    logical(1)
  ))
  if (length(matches) != 1L) {
    return(root)
  }
  events <- example$program_trace$events
  if (!is.list(events) || length(events) == 0L) {
    return(root)
  }
  event <- events[[length(events)]]
  index <- matches[[1L]]
  if (
    !is.list(event$step_inputs) ||
      !is.list(event$step_outputs) ||
      index > length(event$step_inputs) ||
      index > length(event$step_outputs)
  ) {
    return(root)
  }
  list(
    scope = "pipeline_step",
    inputs = event$step_inputs[[index]],
    output = event$step_outputs[[index]]
  )
}

gepa_flex_failure_bundles <- function(
  failed_examples,
  program = NULL,
  component_path = "$"
) {
  lapply(seq_along(failed_examples), function(index) {
    example <- failed_examples[[index]]
    inputs <- example$inputs %||% list()
    if (is.data.frame(inputs)) {
      inputs <- as.list(inputs[1L, , drop = FALSE])
    }
    example$inputs <- inputs
    evidence <- gepa_flex_component_evidence(
      program,
      component_path,
      example
    )
    bundle <- list(
      row_id = example$row_id %||% index,
      component_path = component_path,
      evidence_scope = evidence$scope,
      component_inputs = evidence$inputs,
      component_observed_output = evidence$output,
      expected_program_output = example$expected %||% NA,
      predicted_program_output = example$predicted %||% NA,
      metric_feedback = example$feedback %||% NA_character_
    )
    if (identical(component_path, "$")) {
      bundle$inputs <- inputs
      bundle$expected_output <- example$expected %||% NA
      bundle$predicted_output <- example$predicted %||% NA
    } else {
      bundle$root_inputs <- inputs
    }
    bundle
  })
}

gepa_flex_reflection_prompt <- function(
  module,
  failed_examples,
  program = module,
  component_path = "$"
) {
  contract <- gepa_flex_json(gepa_flex_contract(module, program = program))
  failures <- gepa_flex_json(gepa_flex_failure_bundles(
    failed_examples,
    program = program,
    component_path = component_path
  ))
  common <- c(
    "Return a JSON object field named module_src containing one complete source string.",
    "Return the complete source, not a patch or Markdown fence.",
    "The task objective, signature instructions, field descriptions, types, runtime policy, tools, and call limits are authoritative:",
    contract,
    paste0("Target component graph path: ", component_path),
    "Current complete source:",
    module$module_src,
    "Row-aligned failure bundles keep component observations, root-program truth and prediction, and metric feedback together.",
    "For a nested component, pipeline_step evidence is the observed input/output at its containing pipeline step; root_program evidence is explicitly labeled context, not a claimed leaf-level target.",
    failures
  )
  if (identical(module$source_format, "r")) {
    return(paste(
      c(
        "You are proposing one complete executable R Flex module source.",
        common,
        "The source must define a top-level forward <- function(...) whose named arguments match the outer inputs and whose result supplies every outer output field.",
        "Optimizer-authored source runs only in a fresh configured interpreter. Keep all loops and recursion explicitly bounded and do not rely on files, packages, network access, environment variables, global state, or the host dsprrr namespace.",
        "The guest DSL constructors Predict, ChainOfThought, ReAct, ReActV2, RLM, CodeAct, and ProgramOfThought return callable predictor functions. Use string-form signatures or \"$outer\". Prediction(...) constructs a named result.",
        "Explicit host tools may be called by their listed names or through Tool(\"name\") across the versioned bridge. No other host functions are available.",
        "Predictor calls count against max_predictor_calls; host-tool calls count against max_tool_calls; direct deterministic R consumes neither budget. Values crossing the bridge must be JSON-compatible.",
        "Propose complete R source that addresses the failures and remains within this restricted DSL and runtime policy."
      ),
      collapse = "\n"
    ))
  }
  paste(
    c(
      "You are proposing one complete declarative Flex module source.",
      common,
      "The module_src value itself must be canonicalizable JSON data, not an R expression, function, or executable code.",
      "The source is data only and must use exactly this version 1 schema:",
      '{"schema_version":1,"steps":[{"name":"safe_name","primitive":"predict or chain_of_thought","signature":"$outer or DSPy input -> output","instructions":"optional string","inputs":{"target":"$input.name or $step.earlier.field"}}],"outputs":{"every_outer_output":"$step.name.field"}}',
      "Top-level fields and step fields not shown above are forbidden.",
      "Step names must be unique safe identifiers. Steps are ordered, acyclic, and may reference only outer inputs or earlier step outputs.",
      "Every step input and every outer output must appear exactly once and have a compatible type.",
      "Propose a complete source that addresses the failures while staying within the exact schema and call limit."
    ),
    collapse = "\n"
  )
}

gepa_flex_proposal <- function(
  status,
  module_src,
  condition = NULL,
  unit_id = NULL
) {
  structure(
    list(
      status = status,
      module_src = module_src,
      valid = status %in%
        c(
          "proposed",
          "unchanged_no_proposer",
          "unchanged_budget_stop"
        ),
      condition = condition,
      error_class = if (is.null(condition)) {
        NA_character_
      } else {
        class(condition)[1L]
      },
      error_message = if (is.null(condition)) {
        NA_character_
      } else {
        conditionMessage(condition)
      },
      unit_id = unit_id
    ),
    class = c("dsprrr_gepa_flex_proposal", "list")
  )
}

gepa_flex_response_source <- function(value) {
  if (
    !is.list(value) ||
      !identical(names(value), "module_src") ||
      !is.character(value[["module_src"]]) ||
      length(value[["module_src"]]) != 1L ||
      is.na(value[["module_src"]])
  ) {
    return(NULL)
  }
  value[["module_src"]]
}

gepa_propose_flex_source <- function(
  module,
  failed_examples,
  .llm = NULL,
  verbose = FALSE,
  budget = NULL,
  unit_id = "gepa:flex_reflection",
  program = module,
  component_path = "$"
) {
  if (!inherits(module, "FlexModule")) {
    cli::cli_abort(
      "Flex source proposals require a FlexModule",
      class = "dsprrr_gepa_component_error"
    )
  }
  current <- module$module_src
  if (is.null(.llm)) {
    return(gepa_flex_proposal(
      "unchanged_no_proposer",
      current,
      unit_id = unit_id
    ))
  }
  assert_ellmer_chat(.llm, arg = ".llm")
  .llm <- gepa_clone_reflection_chat(.llm)

  prompt <- gepa_flex_reflection_prompt(
    module,
    failed_examples,
    program = program,
    component_path = component_path
  )
  type <- ellmer::type_object(
    module_src = ellmer::type_string(
      description = if (identical(module$source_format, "r")) {
        "Complete executable R Flex source defining forward()"
      } else {
        "Complete canonicalizable Flex schema version 1 JSON"
      }
    )
  )
  if (!is.null(budget)) {
    request <- optimizer_budgeted_provider_call(
      budget = budget,
      model = .llm,
      stage = "gepa_flex_reflection",
      unit_id = unit_id,
      call = function() {
        .llm$chat_structured(prompt, type = type, echo = "none")
      },
      success = function(value, condition) {
        is.null(condition) && !is.null(gepa_flex_response_source(value))
      }
    )
    if (!request$started) {
      return(gepa_flex_proposal(
        "unchanged_budget_stop",
        current,
        unit_id = unit_id
      ))
    }
    result <- request$value
    provider_condition <- request$condition
  } else {
    provider_condition <- NULL
    result <- .llm$chat_structured(prompt, type = type, echo = "none")
  }

  if (!is.null(provider_condition)) {
    # The budget ledger has already recorded this provider outcome. Re-signal
    # the original condition so infrastructure outages cannot masquerade as a
    # valid unchanged candidate.
    rlang::cnd_signal(provider_condition)
  }

  raw_source <- gepa_flex_response_source(result)
  if (is.null(raw_source)) {
    condition <- gepa_candidate_failure_condition(
      "GEPA Flex proposer did not return one module_src string"
    )
    if (isTRUE(verbose)) {
      cli::cli_warn(conditionMessage(condition))
    }
    return(gepa_flex_proposal(
      "invalid_proposal",
      current,
      condition = condition,
      unit_id = unit_id
    ))
  }

  probe <- module$reset_copy()
  bind_error <- tryCatch(
    {
      probe$bind(raw_source)
      NULL
    },
    error = function(error) error
  )
  if (!is.null(bind_error)) {
    if (!inherits(bind_error, "dsprrr_flex_source_error")) {
      rlang::cnd_signal(bind_error)
    }
    return(gepa_flex_proposal(
      "invalid_proposal",
      current,
      condition = gepa_candidate_failure_condition(
        conditionMessage(bind_error),
        parent = bind_error
      ),
      unit_id = unit_id
    ))
  }

  gepa_flex_proposal(
    "proposed",
    probe$module_src,
    unit_id = unit_id
  )
}


gepa_component_validation_result <- function(
  records,
  track_best_outputs = TRUE
) {
  records <- gepa_unique_component_records(
    Filter(gepa_component_record_selectable, records)
  )
  if (length(records) == 0L) {
    return(list(
      candidates = list(),
      parents = list(),
      val_aggregate_scores = numeric(),
      val_subscores = list(),
      per_val_instance_best_candidates = list(),
      validation_frontier_scores = numeric(),
      best_outputs_valset = if (isTRUE(track_best_outputs)) list() else NULL,
      discovery_eval_counts = integer()
    ))
  }

  candidates <- list()
  parents <- list()
  aggregate_scores <- numeric()
  val_subscores <- list()
  outputs <- list()
  discovery_eval_counts <- integer()
  row_order <- character()

  for (record in records) {
    id <- record$candidate_id
    candidates[[id]] <- gepa_component_candidate_params(record$candidate)
    parents[[id]] <- record$parents %||% character()
    aggregate_scores[[id]] <- as.numeric(record$scores[[1L]])
    discovery_eval_counts[[id]] <- as.integer(
      record$discovery_metric_calls %||% 0L
    )
    evaluation <- record$primary_eval
    if (!S7::S7_inherits(evaluation, EvalResult)) {
      val_subscores[[id]] <- numeric()
      outputs[[id]] <- list()
      next
    }
    examples <- evaluation@examples
    row_ids <- if ("row_id" %in% names(examples)) {
      as.character(examples$row_id)
    } else {
      as.character(seq_len(nrow(examples)))
    }
    row_order <- unique(c(row_order, row_ids))
    scores <- as.numeric(examples$score)
    names(scores) <- row_ids
    val_subscores[[id]] <- scores
    predicted <- if ("predicted" %in% names(examples)) {
      examples$predicted
    } else {
      rep(list(NA), length(row_ids))
    }
    names(predicted) <- row_ids
    outputs[[id]] <- predicted
  }

  winners <- list()
  frontier_scores <- numeric()
  best_outputs <- if (isTRUE(track_best_outputs)) list() else NULL
  for (row_id in row_order) {
    scores <- vapply(
      val_subscores,
      function(candidate_scores) {
        candidate_scores[[row_id]] %||% NA_real_
      },
      numeric(1)
    )
    available <- which(!is.na(scores))
    if (length(available) == 0L) {
      winners[[row_id]] <- character()
      frontier_scores[[row_id]] <- NA_real_
      if (isTRUE(track_best_outputs)) {
        best_outputs[[row_id]] <- list()
      }
      next
    }
    best <- max(scores[available])
    winner_ids <- names(scores)[available[scores[available] == best]]
    winners[[row_id]] <- winner_ids
    frontier_scores[[row_id]] <- best
    if (isTRUE(track_best_outputs)) {
      best_outputs[[row_id]] <- lapply(winner_ids, function(id) {
        list(candidate_id = id, output = outputs[[id]][[row_id]])
      })
    }
  }

  list(
    candidates = candidates,
    parents = parents,
    val_aggregate_scores = aggregate_scores,
    val_subscores = val_subscores,
    per_val_instance_best_candidates = winners,
    validation_frontier_scores = frontier_scores,
    best_outputs_valset = best_outputs,
    discovery_eval_counts = discovery_eval_counts
  )
}

gepa_build_details <- function(
  teleprompter,
  program,
  component_selector,
  use_merge,
  max_merge_invocations,
  merge_invocations,
  successful_merge_count,
  track_best_outputs,
  task_model,
  task_chat_source,
  reflection_model,
  reflection_chat_source,
  mutable_flex_paths,
  component_ids,
  component_semantics,
  best_candidate,
  best_candidate_id,
  best_scores,
  validation_result = NULL,
  objective_pareto_front = list(),
  resume_supported = FALSE,
  search_state = list(),
  all_generations = list(),
  invalid_candidate_count = 0L,
  minibatch_size = NULL,
  minibatch_rejections = 0L,
  merge_gate_acceptances = 0L,
  merge_gate_rejections = 0L,
  merge_gate_cache_hits = 0L,
  optimization_skipped = NULL,
  skip_reason = NULL
) {
  auto_setting <- gepa_teleprompter_property(teleprompter, "auto", NULL)
  max_full_evals_setting <- gepa_teleprompter_property(
    teleprompter,
    "max_full_evals",
    NULL
  )
  out <- list(
    selection = teleprompter@selection,
    population_size = teleprompter@population_size,
    generations = teleprompter@generations,
    auto = auto_setting,
    max_full_evals = max_full_evals_setting,
    budget_driven = !is.null(auto_setting) || !is.null(max_full_evals_setting),
    optimization_mode = "component_candidates",
    component_selector = gepa_component_selector_label(component_selector),
    use_merge = use_merge,
    max_merge_invocations = if (
      !is.null(max_merge_invocations) && is.infinite(max_merge_invocations)
    ) {
      NULL
    } else {
      max_merge_invocations
    },
    merge_invocations = merge_invocations,
    successful_merge_count = successful_merge_count,
    merge_gate_acceptances = as.integer(merge_gate_acceptances),
    merge_gate_rejections = as.integer(merge_gate_rejections),
    merge_gate_cache_hits = as.integer(merge_gate_cache_hits),
    track_best_outputs = track_best_outputs,
    minibatch_size = minibatch_size,
    minibatch_rejections = as.integer(minibatch_rejections)
  )
  if (!is.null(optimization_skipped)) {
    out$optimization_skipped <- optimization_skipped
  }
  if (!is.null(skip_reason)) {
    out$skip_reason <- skip_reason
  }
  c(
    out,
    list(
      model_routing = list(
        task_model = task_model,
        task_chat_source = task_chat_source,
        reflection_model = reflection_model,
        reflection_chat_source = reflection_chat_source,
        reflection_budget_stages = c(
          "gepa_reflection",
          "gepa_flex_reflection"
        )
      ),
      flex_paths = gepa_flex_paths(program, mutable_only = FALSE),
      mutable_flex_paths = mutable_flex_paths,
      component_ids = component_ids,
      component_semantics = component_semantics,
      best_candidate = best_candidate,
      best_candidate_id = best_candidate_id,
      best_scores = best_scores,
      candidates = if (is.null(validation_result)) {
        list()
      } else {
        validation_result$candidates
      },
      parents = if (is.null(validation_result)) {
        list()
      } else {
        validation_result$parents
      },
      val_aggregate_scores = if (is.null(validation_result)) {
        numeric()
      } else {
        validation_result$val_aggregate_scores
      },
      val_subscores = if (is.null(validation_result)) {
        list()
      } else {
        validation_result$val_subscores
      },
      per_val_instance_best_candidates = if (is.null(validation_result)) {
        list()
      } else {
        validation_result$per_val_instance_best_candidates
      },
      validation_frontier_scores = if (is.null(validation_result)) {
        numeric()
      } else {
        validation_result$validation_frontier_scores
      },
      best_outputs_valset = if (is.null(validation_result)) {
        if (track_best_outputs) list() else NULL
      } else {
        validation_result$best_outputs_valset
      },
      discovery_eval_counts = if (is.null(validation_result)) {
        integer()
      } else {
        validation_result$discovery_eval_counts
      },
      objective_pareto_front = objective_pareto_front,
      resume_supported = resume_supported,
      search_state = search_state,
      all_generations = all_generations,
      invalid_candidate_count = invalid_candidate_count
    )
  )
}

compile_gepa_components <- function(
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
  budget,
  trial_log = NULL
) {
  if (!is.data.frame(discovery_dataset)) {
    cli::cli_abort(
      "{.arg trainset} must be a data frame",
      class = "dsprrr_gepa_config_error"
    )
  }
  if (!is.data.frame(validation_dataset)) {
    cli::cli_abort(
      "{.arg valset} must be a data frame or NULL",
      class = "dsprrr_gepa_config_error"
    )
  }
  component_selector <- gepa_teleprompter_property(
    teleprompter,
    "component_selector",
    "round_robin"
  )
  use_merge <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "use_merge",
    TRUE
  ))
  max_merge_invocations <- gepa_teleprompter_property(
    teleprompter,
    "max_merge_invocations",
    5L
  )
  track_best_outputs <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "track_best_outputs",
    FALSE
  ))
  minibatch_size <- gepa_teleprompter_property(
    teleprompter,
    "minibatch_size",
    NULL
  )
  if (is.null(max_merge_invocations)) {
    max_merge_invocations <- Inf
  } else {
    if (
      !is.numeric(max_merge_invocations) ||
        length(max_merge_invocations) != 1L ||
        is.na(max_merge_invocations) ||
        !is.finite(max_merge_invocations) ||
        max_merge_invocations < 0 ||
        max_merge_invocations != floor(max_merge_invocations)
    ) {
      cli::cli_abort(
        "GEPA max_merge_invocations must be one non-negative integer or NULL",
        class = "dsprrr_gepa_component_error"
      )
    }
    max_merge_invocations <- as.integer(max_merge_invocations)
  }
  component_specs <- gepa_program_component_specs(program)
  if (length(component_specs) == 0L) {
    optimized <- gepa_clone_component_program(program)
    budget_summary <- optimizer_budget_summary(budget)
    details <- gepa_build_details(
      teleprompter = teleprompter,
      program = program,
      component_selector = component_selector,
      use_merge = use_merge,
      max_merge_invocations = max_merge_invocations,
      merge_invocations = 0L,
      successful_merge_count = 0L,
      track_best_outputs = track_best_outputs,
      task_model = gepa_chat_model_name(.llm),
      task_chat_source = task_chat_source,
      reflection_model = gepa_chat_model_name(.reflection_llm),
      reflection_chat_source = reflection_chat_source,
      mutable_flex_paths = character(),
      component_ids = character(),
      component_semantics = gepa_component_semantics(track_best_outputs),
      best_candidate = NULL,
      best_candidate_id = NULL,
      best_scores = stats::setNames(
        rep(NA_real_, length(metrics)),
        metric_names
      ),
      resume_supported = FALSE,
      search_state = list(
        schema_version = 1L,
        generations_run = 0L,
        candidate_ids = character(),
        next_generation = 1L
      ),
      minibatch_size = minibatch_size,
      minibatch_rejections = 0L,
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
    return(optimized)
  }

  failure_score <- 0
  population <- gepa_initial_component_population(
    program,
    population_size = teleprompter@population_size,
    .llm = .reflection_llm,
    verbose = teleprompter@verbose,
    budget = budget,
    failure_score = failure_score,
    component_selector = component_selector
  )

  all_generations <- list()
  all_records <- list()
  selectable_records <- list()
  best_record <- NULL
  merge_invocations <- 0L
  lineage_merges <- 0L
  merge_gate_acceptances <- 0L
  merge_gate_rejections <- 0L
  merge_gate_cache_hits <- 0L
  merge_eval_cache <- new.env(parent = emptyenv())
  generations_run <- 0L
  minibatch_rejections <- 0L
  screening_step <- 0L

  for (generation in seq_len(teleprompter@generations)) {
    generations_run <- generation
    if (teleprompter@verbose) {
      cli::cli_alert_info(
        "GEPA generation {generation}/{teleprompter@generations} (component candidates)"
      )
    }
    records <- list()

    for (index in seq_along(population)) {
      if (optimizer_budget_stopped(budget)) {
        break
      }

      candidate <- population[[index]]
      scores <- rep(NA_real_, length(metrics))
      failed_examples <- list()
      primary_eval <- NULL
      discovery_eval <- NULL
      discovery_metric_calls <- 0L
      last_eval <- NULL
      completed_metrics <- 0L
      candidate_valid <- isTRUE(candidate$valid)
      candidate_unit_id <- paste0(
        "gepa:generation:",
        generation,
        ":candidate:",
        index
      )
      metric_unit_ids <- paste0(
        candidate_unit_id,
        ":metric:",
        seq_along(metrics)
      )

      # Minibatch screening: evaluate newly mutated/merged children on a
      # minibatch before committing to full validation. Reuse minibatch row
      # records (or accepted merge-gate records) when promoted so zero LLM
      # calls are wasted.
      screened_out <- FALSE
      merge_sub_attr <- attr(
        candidate,
        "gepa_merge_subsample_records",
        exact = TRUE
      )
      promoted_mb_records <- if (
        is.list(merge_sub_attr) &&
          identical(
            merge_sub_attr$candidate_id,
            gepa_component_candidate_id(candidate)
          ) &&
          length(merge_sub_attr$records) > 0L
      ) {
        merge_sub_attr$records
      } else {
        NULL
      }
      if (
        is.null(promoted_mb_records) &&
          !is.null(minibatch_size) &&
          minibatch_size < nrow(validation_dataset) &&
          isTRUE(candidate_valid) &&
          !optimizer_budget_stopped(budget)
      ) {
        mb_indices <- gepa_minibatch_indices(
          nrow(validation_dataset),
          minibatch_size,
          step = screening_step + 1L
        )
        parent_threshold <- gepa_parent_minibatch_score(
          candidate,
          c(
            selectable_records,
            Filter(gepa_component_record_selectable, records)
          ),
          mb_indices
        )
        if (!is.null(parent_threshold)) {
          screening_step <- screening_step + 1L
          mb_mat <- gepa_materialize_component_candidate(
            program,
            candidate,
            failure_score = failure_score
          )
          if (mb_mat$ok) {
            mb_records <- list()
            mb_eval <- with_rollout_scope(
              candidate_unit_id,
              optimizer_eval_program(
                mb_mat$program,
                validation_dataset,
                metrics[[1L]],
                .llm = .llm,
                control = control,
                budget = budget,
                stage = "gepa_minibatch_screen",
                unit_id = metric_unit_ids[[1L]],
                on_progress = function(rows, row_index, current_budget) {
                  mb_records <<- rows
                },
                row_indices = mb_indices,
                complete_unit = FALSE,
                .propagate_provider_errors = TRUE
              )
            )
            if (optimizer_budget_stopped(budget)) {
              if (length(mb_records) > 0L) {
                optimizer_budget_count_trial(
                  budget,
                  "gepa_minibatch_screen",
                  metric_unit_ids[[1L]]
                )
              }
              break
            }
            mb_score <- mb_eval@mean_score
            if (
              !is.na(parent_threshold) &&
                (is.na(mb_score) || mb_score < parent_threshold)
            ) {
              optimizer_budget_count_trial(
                budget,
                "gepa_minibatch_screen",
                metric_unit_ids[[1L]]
              )
              minibatch_rejections <- minibatch_rejections + 1L
              screened_out <- TRUE
            } else {
              promoted_mb_records <- gepa_enrich_promoted_records(
                mb_records,
                mb_eval
              )
            }
          }
        }
      }
      if (isTRUE(screened_out)) {
        next
      }

      for (metric_index in seq_along(metrics)) {
        if (optimizer_budget_stopped(budget)) {
          break
        }
        evaluated <- if (metric_index == 1L && !is.null(promoted_mb_records)) {
          mat <- gepa_materialize_component_candidate(
            program,
            candidate,
            failure_score = failure_score
          )
          eval_res <- with_rollout_scope(
            candidate_unit_id,
            optimizer_eval_program(
              mat$program,
              validation_dataset,
              metrics[[1L]],
              .llm = .llm,
              control = control,
              budget = budget,
              stage = "gepa_metric_1",
              unit_id = metric_unit_ids[[1L]],
              partial_records = promoted_mb_records,
              .propagate_provider_errors = TRUE
            )
          )
          list(
            eval_result = eval_res,
            materialization = mat,
            completed = optimizer_budget_unit_completed(
              budget,
              metric_unit_ids[[1L]]
            ),
            failure_kind = NULL
          )
        } else if (
          metric_index > 1L &&
            isTRUE(candidate_valid) &&
            S7::S7_inherits(primary_eval, EvalResult)
        ) {
          scored <- gepa_score_predictions_with_metric(
            dataset = validation_dataset,
            metric = metrics[[metric_index]],
            budget = budget,
            stage = paste0("gepa_metric_", metric_index),
            unit_id = metric_unit_ids[[metric_index]],
            primary_eval = primary_eval
          )
          list(
            eval_result = scored$eval_result,
            materialization = NULL,
            completed = scored$completed,
            failure_kind = NULL
          )
        } else {
          with_rollout_scope(
            candidate_unit_id,
            gepa_evaluate_component_candidate(
              program,
              candidate,
              validation_dataset,
              metric = metrics[[metric_index]],
              .llm = .llm,
              control = control,
              budget = budget,
              stage = paste0("gepa_metric_", metric_index),
              unit_id = metric_unit_ids[[metric_index]],
              failure_score = failure_score,
              .propagate_provider_errors = TRUE
            )
          )
        }
        eval_result <- evaluated$eval_result
        if (!S7::S7_inherits(eval_result, EvalResult)) {
          cli::cli_abort(
            c(
              "GEPA Flex evaluation returned an invalid result",
              "i" = "Expected EvalResult, got {.cls {class(eval_result)}}"
            ),
            class = "dsprrr_optimizer_invariant_error"
          )
        }

        if (identical(evaluated$failure_kind, "candidate")) {
          candidate_valid <- FALSE
          if (isTRUE(candidate$valid)) {
            candidate$valid <- FALSE
            candidate$failure <- list(
              error_class = evaluated$materialization$error_class,
              error_message = evaluated$materialization$error_message
            )
          }
        }
        last_eval <- eval_result
        scores[[metric_index]] <- eval_result@mean_score
        if (isTRUE(evaluated$completed)) {
          completed_metrics <- metric_index
        }
        if (metric_index == 1L) {
          primary_eval <- eval_result
          if (identical(discovery_dataset, validation_dataset)) {
            discovery_eval <- eval_result
            discovery_metric_calls <- as.integer(eval_result@metric_calls)
          }
        }
      }

      if (
        isTRUE(candidate_valid) &&
          is.null(discovery_eval) &&
          !optimizer_budget_stopped(budget)
      ) {
        discovery_unit_id <- paste0(candidate_unit_id, ":discovery")
        if (
          !is.null(minibatch_size) &&
            minibatch_size < nrow(discovery_dataset)
        ) {
          disc_step <- (generation - 1L) * length(population) + index
          disc_indices <- gepa_minibatch_indices(
            nrow(discovery_dataset),
            minibatch_size,
            step = disc_step
          )
          disc_mat <- gepa_materialize_component_candidate(
            program,
            candidate,
            failure_score = failure_score
          )
          discovery_eval <- with_rollout_scope(
            candidate_unit_id,
            optimizer_eval_program(
              disc_mat$program,
              discovery_dataset,
              metrics[[1L]],
              .llm = .llm,
              control = control,
              budget = budget,
              stage = "gepa_discovery_metric",
              unit_id = discovery_unit_id,
              row_indices = disc_indices,
              .propagate_provider_errors = TRUE
            )
          )
        } else {
          discovery <- with_rollout_scope(
            candidate_unit_id,
            gepa_evaluate_component_candidate(
              program,
              candidate,
              discovery_dataset,
              metric = metrics[[1L]],
              .llm = .llm,
              control = control,
              budget = budget,
              stage = "gepa_discovery_metric",
              unit_id = discovery_unit_id,
              failure_score = failure_score,
              .propagate_provider_errors = TRUE
            )
          )
          discovery_eval <- discovery$eval_result
        }
        if (!S7::S7_inherits(discovery_eval, EvalResult)) {
          cli::cli_abort(
            "GEPA discovery evaluation returned an invalid result",
            class = "dsprrr_optimizer_invariant_error"
          )
        }
        discovery_metric_calls <- as.integer(discovery_eval@metric_calls)
      }

      if (S7::S7_inherits(discovery_eval, EvalResult)) {
        failed_examples <- gepa_failed_examples(
          discovery_eval,
          discovery_dataset,
          program$signature,
          threshold = teleprompter@metric_threshold,
          output_col = get_metric_field(metrics[[1L]])
        )
      }

      record <- list(
        candidate_id = gepa_component_candidate_id(candidate),
        candidate = candidate,
        parents = gepa_component_candidate_lineage(candidate)$parents,
        lineage = gepa_component_candidate_lineage(candidate),
        candidate_valid = candidate_valid,
        scores = stats::setNames(scores, metric_names),
        primary_eval = primary_eval,
        discovery_eval = discovery_eval,
        failed_examples = failed_examples,
        generation = generation,
        index = index,
        discovery_metric_calls = discovery_metric_calls,
        completed_metrics = completed_metrics,
        complete = all(vapply(
          metric_unit_ids,
          function(unit_id) {
            optimizer_budget_unit_completed(budget, unit_id)
          },
          logical(1)
        )) &&
          !anyNA(scores)
      )
      record$selectable <- gepa_component_record_selectable(record)
      records[[length(records) + 1L]] <- record
      all_records[[length(all_records) + 1L]] <- record

      if (
        !is.null(trial_log) &&
          isTRUE(record$complete) &&
          !is.null(last_eval)
      ) {
        params <- c(
          list(
            generation = generation,
            index = index,
            optimization_mode = "component_candidates"
          ),
          gepa_component_candidate_params(candidate)
        )
        trial <- create_trial(optimizer_name = "GEPA", params = params)
        trial <- start_trial(trial)
        trial <- complete_trial(trial, primary_eval %||% last_eval)
        trial_log$add_trial(trial)
      }

      if (optimizer_budget_stopped(budget)) {
        break
      }
    }

    complete_records <- Filter(
      function(record) isTRUE(record$complete),
      records
    )
    generation_selectable <- Filter(
      gepa_component_record_selectable,
      complete_records
    )
    if (length(generation_selectable) > 0L) {
      selectable_records <- c(selectable_records, generation_selectable)
      scores_matrix <- do.call(
        rbind,
        lapply(selectable_records, function(record) record$scores)
      )
      if (teleprompter@selection == "pareto" && length(metrics) > 1L) {
        ranks <- pareto_ranks(scores_matrix)
        crowding <- pareto_crowding_distance(scores_matrix, ranks)
        best_index <- select_pareto_best(scores_matrix, ranks, crowding)
      } else {
        best_index <- which.max(scores_matrix[, 1L])
      }
      best_record <- selectable_records[[best_index]]
    }

    if (isTRUE(teleprompter@track_stats)) {
      all_generations[[generation]] <- list(
        generation = generation,
        population = complete_records,
        n_selectable = length(generation_selectable),
        n_invalid = sum(
          !vapply(
            complete_records,
            function(record) isTRUE(record$candidate_valid),
            logical(1)
          )
        )
      )
    }

    if (
      optimizer_budget_stopped(budget) ||
        generation == teleprompter@generations ||
        length(selectable_records) == 0L
    ) {
      break
    }
    population <- gepa_next_component_generation(
      selectable_records,
      program = program,
      population_size = teleprompter@population_size,
      mutation_rate = teleprompter@mutation_rate,
      crossover_rate = teleprompter@crossover_rate,
      selection = teleprompter@selection,
      .llm = .reflection_llm,
      verbose = teleprompter@verbose,
      budget = budget,
      generation = generation + 1L,
      failure_score = failure_score,
      component_selector = component_selector,
      use_merge = use_merge,
      max_merges = max(
        0,
        max_merge_invocations - merge_invocations
      ),
      all_records = selectable_records,
      validation_dataset = validation_dataset,
      primary_metric = metrics[[1L]],
      .task_llm = .llm,
      control = control,
      merge_subsample_size = minibatch_size %||% 5L,
      merge_eval_cache = merge_eval_cache,
      trials_per_candidate = length(metrics) +
        !identical(discovery_dataset, validation_dataset)
    )
    merge_invocations <- merge_invocations +
      (attr(population, "merge_invocations", exact = TRUE) %||% 0L)
    lineage_merges <- lineage_merges +
      (attr(population, "lineage_merges", exact = TRUE) %||% 0L)
    merge_gate_acceptances <- merge_gate_acceptances +
      (attr(population, "merge_gate_acceptances", exact = TRUE) %||% 0L)
    merge_gate_rejections <- merge_gate_rejections +
      (attr(population, "merge_gate_rejections", exact = TRUE) %||% 0L)
    merge_gate_cache_hits <- merge_gate_cache_hits +
      (attr(population, "merge_gate_cache_hits", exact = TRUE) %||% 0L)

    if (
      optimizer_budget_stopped(budget) &&
        length(metrics) == 1L &&
        length(population) > 0L
    ) {
      promoted_records <- list()
      for (idx in seq_along(population)) {
        cand <- population[[idx]]
        merge_attr <- attr(cand, "gepa_merge_subsample_records", exact = TRUE)
        if (
          !is.list(merge_attr) ||
            !identical(
              merge_attr$candidate_id,
              gepa_component_candidate_id(cand)
            ) ||
            !isTRUE(merge_attr$full_validation_complete) ||
            !S7::S7_inherits(merge_attr$eval_result, EvalResult) ||
            is.na(merge_attr$eval_result@mean_score)
        ) {
          next
        }
        eval_res <- merge_attr$eval_result
        disc_eval <- if (identical(discovery_dataset, validation_dataset)) {
          eval_res
        } else {
          NULL
        }
        promoted_rec <- list(
          candidate_id = gepa_component_candidate_id(cand),
          candidate = cand,
          parents = gepa_component_candidate_lineage(cand)$parents,
          lineage = gepa_component_candidate_lineage(cand),
          candidate_valid = isTRUE(cand$valid),
          scores = stats::setNames(eval_res@mean_score, metric_names),
          primary_eval = eval_res,
          discovery_eval = disc_eval,
          failed_examples = list(),
          generation = generation + 1L,
          index = idx,
          discovery_metric_calls = if (!is.null(disc_eval)) {
            as.integer(disc_eval@metric_calls)
          } else {
            0L
          },
          completed_metrics = 1L,
          complete = TRUE
        )
        promoted_rec$selectable <- gepa_component_record_selectable(
          promoted_rec
        )
        if (isTRUE(promoted_rec$selectable)) {
          promoted_records[[length(promoted_records) + 1L]] <- promoted_rec
          all_records[[length(all_records) + 1L]] <- promoted_rec
        }
      }
      if (length(promoted_records) > 0L) {
        selectable_records <- c(selectable_records, promoted_records)
        scores_matrix <- do.call(
          rbind,
          lapply(selectable_records, function(record) record$scores)
        )
        best_index <- which.max(scores_matrix[, 1L])
        best_record <- selectable_records[[best_index]]
        if (isTRUE(teleprompter@track_stats)) {
          all_generations[[generation + 1L]] <- list(
            generation = generation + 1L,
            population = promoted_records,
            n_selectable = length(promoted_records),
            n_invalid = 0L
          )
        }
      }
    }
  }

  # A stop can strand already evaluated probes in the last population.
  # optimizer_budget_count_trial() is idempotent for completed validation IDs.
  for (id in attr(population, "pending_merge_trials", exact = TRUE)) {
    optimizer_budget_count_trial(budget, "gepa_merge_gate", id)
  }

  optimized <- if (is.null(best_record)) {
    gepa_clone_component_program(program)
  } else {
    materialized <- gepa_materialize_component_candidate(
      program,
      best_record$candidate,
      failure_score = failure_score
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
      "!" = "Returning unmodified program",
      "i" = "Invalid Flex sources are scored for audit but are never selectable."
    ))
  }

  final_scores <- if (is.null(best_record)) {
    stats::setNames(rep(NA_real_, length(metrics)), metric_names)
  } else {
    best_record$scores
  }
  objective_frontier <- gepa_objective_frontier(selectable_records)

  validation_result <- gepa_component_validation_result(
    selectable_records,
    track_best_outputs = track_best_outputs
  )
  semantics <- gepa_component_semantics(track_best_outputs)
  budget_summary <- optimizer_budget_summary(budget)
  details <- gepa_build_details(
    teleprompter = teleprompter,
    program = program,
    component_selector = component_selector,
    use_merge = use_merge,
    max_merge_invocations = max_merge_invocations,
    merge_invocations = merge_invocations,
    successful_merge_count = lineage_merges,
    track_best_outputs = track_best_outputs,
    task_model = gepa_chat_model_name(.llm),
    task_chat_source = task_chat_source,
    reflection_model = gepa_chat_model_name(.reflection_llm),
    reflection_chat_source = reflection_chat_source,
    mutable_flex_paths = gepa_flex_paths(program),
    component_ids = names(gepa_program_component_specs(program)),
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
    resume_supported = FALSE,
    search_state = list(
      schema_version = 1L,
      generations_run = generations_run,
      candidate_ids = names(validation_result$candidates),
      next_generation = min(
        teleprompter@generations + 1L,
        generations_run + 1L
      )
    ),
    all_generations = all_generations,
    invalid_candidate_count = sum(
      !vapply(
        all_records,
        function(record) isTRUE(record$candidate_valid),
        logical(1)
      )
    ),
    minibatch_size = minibatch_size,
    minibatch_rejections = minibatch_rejections,
    merge_gate_acceptances = merge_gate_acceptances,
    merge_gate_rejections = merge_gate_rejections,
    merge_gate_cache_hits = merge_gate_cache_hits
  )
  selection <- gepa_project_selection(
    validation_result,
    best_record,
    final_scores
  )
  record_optimization_result(
    optimized,
    optimizer = "GEPA",
    status = if (optimizer_budget_stopped(budget)) "partial" else "completed",
    best_score = selection$score,
    best_trial = selection$trial,
    best_params = details$best_candidate %||% list(),
    trials = selection$trials,
    lineage = list(
      best_candidate_id = selection$candidate_id,
      parents = validation_result$parents
    ),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = details
  )

  if (!is.null(trial_log)) {
    trial_log$save()
  }
  optimized
}

gepa_component_record_selectable <- function(record) {
  complete <- isTRUE(record$complete)
  candidate_valid <- inherits(
    record$candidate,
    "dsprrr_gepa_component_candidate"
  ) &&
    isTRUE(record$candidate$valid)
  if (!is.null(record$candidate_valid)) {
    candidate_valid <- candidate_valid && isTRUE(record$candidate_valid)
  }
  complete && candidate_valid
}

gepa_component_candidate_params <- function(candidate) {
  gepa_validate_component_candidate(candidate)
  list(
    component_values = lapply(candidate$components, function(component) {
      list(
        kind = component$kind,
        path = component$path,
        value = component$value
      )
    }),
    candidate_valid = candidate$valid,
    failure = candidate$failure,
    history = candidate$history
  )
}

gepa_component_semantics <- function(
  track_best_outputs = FALSE,
  fine_grained_resume = FALSE
) {
  list(
    complete_program_candidates = TRUE,
    flex_source_is_single_component = TRUE,
    transactional_flex_binding = TRUE,
    validation_instance_frontier = TRUE,
    validation_instance_candidate_selection = TRUE,
    objective_frontier = TRUE,
    component_selection = c("round_robin", "all", "custom"),
    lineage_aware_merge = TRUE,
    merge_subsample_gate = TRUE,
    budget_driven_search = TRUE,
    supports_retained_best_outputs = TRUE,
    retained_best_outputs = isTRUE(track_best_outputs),
    inference_time_candidate_selection = FALSE,
    fine_grained_resume = isTRUE(fine_grained_resume),
    note = paste(
      "GEPA ranks complete program candidates and records the best candidate",
      "set for each validation example. Fine-grained checkpoint resume is",
      "available via optimizer_control(checkpoint_path = ...); inference-time",
      "candidate selection is not yet implemented."
    )
  )
}


gepa_objective_frontier <- function(selectable_records) {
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
  objective_frontier
}

gepa_project_selection <- function(
  validation_result,
  best_record,
  final_scores
) {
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
  list(
    score = best_score,
    trial = if (length(best_trial) && !is.na(best_trial)) best_trial,
    candidate_id = best_candidate_id,
    trials = trials
  )
}
