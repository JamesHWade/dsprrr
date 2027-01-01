# GEPA resumable search state
#
# Checkpointed GEPA uses a closed, data-only state machine. The existing GEPA
# loop remains the path for runs without optimizer checkpoints.

gepa_checkpoint_abort_unsupported <- function(message, path = NULL) {
  details <- c(
    "GEPA checkpoint resume is unsupported for this configuration",
    "i" = message
  )
  if (!is.null(path)) {
    details <- c(details, "x" = "Unsupported value at {.field {path}}.")
  }
  cli::cli_abort(
    details,
    class = "dsprrr_optimizer_checkpoint_unsupported_optimizer"
  )
}

gepa_checkpoint_chat_identity <- function(chat, path, registry = list()) {
  registry_id <- artifact_registry_find(chat, registry)
  if (!is.null(registry_id)) {
    return(list(
      kind = "registered_runtime_v1",
      id_sha256 = optimizer_checkpoint_hash(registry_id),
      interface_sha256 = artifact_runtime_interface(chat)
    ))
  }
  if (!cache_is_trusted_ellmer_chat(chat)) {
    gepa_checkpoint_abort_unsupported(
      "Use an unmodified ellmer Chat (or register a custom Chat in checkpoint_registry) so GEPA can fingerprint its request configuration.",
      path
    )
  }
  turns <- cache_chat_get(
    chat,
    "get_turns",
    required = TRUE
  )
  if (!is.list(turns) || length(turns) > 0L) {
    gepa_checkpoint_abort_unsupported(
      "Checkpointed GEPA requires an empty initial Chat history.",
      path
    )
  }
  tools <- cache_chat_get(
    chat,
    "get_tools",
    required = TRUE
  )
  if (!is.list(tools) || length(tools) > 0L) {
    gepa_checkpoint_abort_unsupported(
      "Checkpointed GEPA does not support Chats with registered tools.",
      path
    )
  }
  system_prompt <- cache_chat_get(
    chat,
    "get_system_prompt",
    required = TRUE
  )
  list(
    kind = "ellmer_chat_v1",
    provider = cache_provider_fingerprint(chat),
    system_prompt = cache_opaque_value(system_prompt),
    tools = list(),
    ellmer_version = as.character(loaded_package_version("ellmer"))
  )
}

gepa_checkpoint_leaf_modules <- function(
  program,
  default_chat = get_default_chat(create = FALSE)
) {
  graph <- module_graph(program, cycles = "error")
  # RLM passes its own resolved Chat explicitly to generate_action and extract.
  # Their attached Chats are not independent task runtimes.
  is_rlm <- vapply(graph$module, inherits, logical(1), "RLMModule")
  for (path in graph$path[is_rlm]) {
    graph <- graph[!startsWith(graph$path, paste0(path, "/")), , drop = FALSE]
  }
  parents <- match(graph$parent_path, graph$path)
  leaves <- which(!seq_len(nrow(graph)) %in% parents)
  nodes <- graph[leaves, , drop = FALSE]
  nodes$chat <- lapply(leaves, function(i) {
    chat <- graph$module[[i]]$chat
    # ParallelModule scopes its Chat to branches without their own Chat.
    # Walk outward so nested parallel branches use the closest scope.
    while (is.null(chat) && !is.na(parents[[i]])) {
      parent <- parents[[i]]
      owner <- graph$module[[parent]]
      if (
        inherits(owner, "ParallelModule") && is.null(graph$module[[i]]$chat)
      ) {
        chat <- owner$chat
      }
      i <- parent
    }
    chat %||% default_chat
  })
  nodes
}

gepa_checkpoint_attach_default_chats <- function(program) {
  # Leave inherited Chats on their owners. Each row copies the entire graph.
  graph <- gepa_checkpoint_leaf_modules(program, default_chat = NULL)
  needs_default <- vapply(graph$chat, is.null, logical(1))
  if (!any(needs_default)) {
    return(program)
  }
  default_chat <- get_default_chat(create = FALSE)
  if (is.null(default_chat)) {
    unbound <- graph$module[needs_default]
    if (all(vapply(unbound, inherits, logical(1), "FnModule"))) {
      return(program)
    }
    cli::cli_abort(
      "No default Chat is available for GEPA checkpoint row evaluation",
      class = "dsprrr_optimizer_checkpoint_fingerprint_error"
    )
  }
  for (index in which(needs_default)) {
    graph$module[[index]]$chat <- clone_ellmer_chat(
      default_chat,
      arg = "default_chat",
      reset_turns = TRUE
    )
  }
  program
}

gepa_checkpoint_task_runtime_identity <- function(
  program,
  .llm,
  registry = list()
) {
  graph <- gepa_checkpoint_leaf_modules(
    program,
    default_chat = .llm %||% get_default_chat(create = FALSE)
  )
  identity <- gepa_checkpoint_primary_runtime_identity(graph, .llm, registry)
  # A compile-time override replaces the action Chat but not a separate
  # Chat supplied for recursive RLM queries.
  for (i in seq_len(nrow(graph))) {
    module <- graph$module[[i]]
    if (
      inherits(module, "RLMModule") &&
        module$max_llm_calls > 0L &&
        !is.null(module$sub_lm)
    ) {
      path <- graph$path[[i]]
      identity$sub_lm[[path]] <- gepa_checkpoint_chat_identity(
        module$sub_lm,
        paste0("task_runtime.", path, ".sub_lm"),
        registry = registry
      )
    }
  }
  identity
}

gepa_checkpoint_primary_runtime_identity <- function(graph, .llm, registry) {
  if (!is.null(.llm)) {
    return(list(
      kind = "override",
      runtime = gepa_checkpoint_chat_identity(
        .llm,
        "task_runtime.override",
        registry = registry
      )
    ))
  }

  identities <- lapply(seq_len(nrow(graph)), function(index) {
    module <- graph$module[[index]]
    chat <- graph$chat[[index]]
    if (is.null(chat) && inherits(module, "FnModule")) {
      return(list(kind = "deterministic_fn"))
    }
    if (is.null(chat)) {
      cli::cli_abort(
        c(
          "No effective task Chat is available for GEPA checkpointing",
          "x" = "{.field {paste0('task_runtime.', graph$path[[index]])}} has no attached or configured default Chat.",
          "i" = "Attach an ellmer Chat, pass {.arg .llm}, or configure a default Chat."
        ),
        class = "dsprrr_optimizer_checkpoint_fingerprint_error"
      )
    }
    gepa_checkpoint_chat_identity(
      chat,
      paste0("task_runtime.", graph$path[[index]]),
      registry = registry
    )
  })
  names(identities) <- graph$path
  list(kind = "program", nodes = identities)
}

gepa_checkpoint_supported_program <- function(program) {
  module_graph_check_program(program)
  specs <- gepa_program_component_specs(program)
  if (
    any(vapply(
      specs,
      function(spec) !spec$kind %in% c("instructions", "module_src"),
      logical(1)
    ))
  ) {
    gepa_checkpoint_abort_unsupported(
      "Checkpointed GEPA only supports instruction and Flex source components."
    )
  }
  if (length(specs) == 0L) {
    return(specs)
  }
  if (
    any(vapply(
      specs,
      function(spec) {
        !is.character(spec$value) ||
          length(spec$value) != 1L ||
          is.na(spec$value)
      },
      logical(1)
    ))
  ) {
    gepa_checkpoint_abort_unsupported(
      "Only scalar text component values can be resumed."
    )
  }
  specs
}

gepa_checkpoint_encode_candidate <- function(candidate) {
  gepa_validate_component_candidate(candidate)
  list(
    components = candidate$components,
    valid = candidate$valid,
    failure = candidate$failure,
    history = candidate$history,
    lineage = gepa_component_candidate_lineage(candidate)
  )
}

gepa_checkpoint_decode_candidate <- function(
  value,
  program,
  component_specs
) {
  expected <- c("components", "valid", "failure", "history", "lineage")
  if (
    !is.list(value) ||
      !identical(names(value), expected) ||
      !is.list(value$components) ||
      !identical(names(value$components), names(component_specs)) ||
      !is.logical(value$valid) ||
      length(value$valid) != 1L ||
      is.na(value$valid) ||
      !is.list(value$history) ||
      !is.list(value$lineage) ||
      !identical(
        names(value$lineage),
        c("parents", "ancestors", "ancestor", "tag")
      )
  ) {
    cli::cli_abort(
      "GEPA checkpoint candidate is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  lineage <- value$lineage
  if (
    !is.character(lineage$parents) ||
      anyNA(lineage$parents) ||
      !all(nzchar(lineage$parents)) ||
      anyDuplicated(lineage$parents) ||
      !is.character(lineage$ancestors) ||
      anyNA(lineage$ancestors) ||
      !all(nzchar(lineage$ancestors)) ||
      anyDuplicated(lineage$ancestors) ||
      !is.null(lineage$ancestor) &&
        (!is.character(lineage$ancestor) ||
          length(lineage$ancestor) != 1L ||
          is.na(lineage$ancestor) ||
          !nzchar(lineage$ancestor)) ||
      !is.character(lineage$tag) ||
      length(lineage$tag) != 1L ||
      is.na(lineage$tag) ||
      !nzchar(lineage$tag)
  ) {
    cli::cli_abort(
      "GEPA checkpoint candidate lineage is malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  for (id in names(component_specs)) {
    component <- value$components[[id]]
    spec <- component_specs[[id]]
    if (
      !is.list(component) ||
        !identical(names(component), c("id", "kind", "path", "value")) ||
        !identical(component$id, id) ||
        !identical(component$kind, spec$kind) ||
        !identical(component$path, spec$path) ||
        !is.character(component$value) ||
        length(component$value) != 1L ||
        is.na(component$value)
    ) {
      cli::cli_abort(
        "GEPA checkpoint candidate component is malformed",
        class = "dsprrr_optimizer_checkpoint_malformed"
      )
    }
  }
  candidate <- structure(
    value[c("components", "valid", "failure", "history")],
    class = c("dsprrr_gepa_component_candidate", "list")
  )
  candidate <- gepa_set_component_candidate_lineage(
    candidate,
    parents = lineage$parents,
    ancestors = lineage$ancestors,
    ancestor = lineage$ancestor,
    tag = lineage$tag
  )
  tryCatch(
    gepa_validate_component_candidate(candidate, program = program),
    error = function(error) {
      cli::cli_abort(
        "GEPA checkpoint candidate does not match the original program",
        class = "dsprrr_optimizer_checkpoint_malformed",
        parent = error
      )
    }
  )
  candidate
}

gepa_checkpoint_project_rows <- function(records) {
  lapply(seq_along(records), function(index) {
    record <- records[[index]]
    if (!is.list(record) || is.null(record$row_index)) {
      cli::cli_abort(
        "GEPA evaluation returned a malformed checkpoint row",
        class = "dsprrr_optimizer_checkpoint_malformed"
      )
    }
    if (
      is.numeric(record$score) &&
        length(record$score) == 1L &&
        !is.na(record$score) &&
        is.infinite(record$score)
    ) {
      cli::cli_abort(
        c(
          "GEPA checkpoint cannot store an infinite metric score",
          "x" = "Evaluation row {record$row_index} returned {.val {record$score}}.",
          "i" = "Checkpointed GEPA metrics must return finite scores or NA."
        ),
        class = "dsprrr_optimizer_checkpoint_unsafe_value"
      )
    }
    sanitized_prediction <- tryCatch(
      optimizer_checkpoint_sanitize(
        record$predicted,
        paste0("progress.evaluation_rows[[", index, "]].predicted")
      ),
      error = function(error) {
        cli::cli_abort(
          c(
            "GEPA checkpoint cannot store this prediction value",
            "x" = "The value for evaluation row {record$row_index} is not plain data.",
            "i" = "Use scalar or nested data values without runtime objects or custom classes."
          ),
          class = "dsprrr_optimizer_checkpoint_unsafe_value",
          parent = error
        )
      }
    )
    record["predicted"] <- list(sanitized_prediction)
    record$program_trace <- NULL
    record
  })
}

gepa_checkpoint_validate_rows <- function(rows, dataset, path) {
  if (!is.list(rows)) {
    cli::cli_abort(
      "GEPA checkpoint evaluation rows are malformed",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  if (length(rows) == 0L) {
    return(invisible(rows))
  }
  indices <- integer(length(rows))
  for (index in seq_along(rows)) {
    row <- rows[[index]]
    allowed <- c(
      "row_index",
      "score",
      "error",
      "predicted",
      "feedback",
      "input_tokens",
      "output_tokens",
      "total_tokens",
      "total_cost",
      "provider_calls",
      "metric_calls",
      "provider_usage_unknown",
      "tokens_unknown",
      "latency_ms",
      "error_class"
    )
    required <- setdiff(allowed, c("error_class"))
    if (
      !is.list(row) ||
        length(setdiff(names(row), allowed)) > 0L ||
        !all(required %in% names(row)) ||
        "program_trace" %in% names(row) ||
        !is.integer(row$row_index) ||
        length(row$row_index) != 1L ||
        is.na(row$row_index) ||
        row$row_index < 1L ||
        row$row_index > nrow(dataset) ||
        !is.numeric(row$score) ||
        length(row$score) != 1L ||
        !is.character(row$error) ||
        length(row$error) != 1L ||
        !is.character(row$feedback) ||
        length(row$feedback) != 1L ||
        !is.logical(row$provider_usage_unknown) ||
        length(row$provider_usage_unknown) != 1L ||
        is.na(row$provider_usage_unknown) ||
        !is.logical(row$tokens_unknown) ||
        length(row$tokens_unknown) != 1L ||
        is.na(row$tokens_unknown) ||
        !is.numeric(row$input_tokens) ||
        length(row$input_tokens) != 1L ||
        !is.numeric(row$output_tokens) ||
        length(row$output_tokens) != 1L ||
        !is.numeric(row$total_tokens) ||
        length(row$total_tokens) != 1L ||
        !is.numeric(row$total_cost) ||
        length(row$total_cost) != 1L ||
        !is.numeric(row$provider_calls) ||
        length(row$provider_calls) != 1L ||
        !is.numeric(row$metric_calls) ||
        length(row$metric_calls) != 1L ||
        !is.numeric(row$latency_ms) ||
        length(row$latency_ms) != 1L ||
        !is.null(row$error_class) &&
          (!is.character(row$error_class) ||
            length(row$error_class) != 1L)
    ) {
      cli::cli_abort(
        "GEPA checkpoint evaluation row is malformed",
        class = "dsprrr_optimizer_checkpoint_malformed"
      )
    }
    indices[[index]] <- row$row_index
    tryCatch(
      optimizer_checkpoint_sanitize(
        row$predicted,
        paste0(path, "[[", index, "]].predicted")
      ),
      error = function(error) {
        cli::cli_abort(
          "GEPA checkpoint prediction value is not plain data",
          class = "dsprrr_optimizer_checkpoint_malformed",
          parent = error
        )
      }
    )
  }
  if (anyDuplicated(indices) || is.unsorted(indices, strictly = TRUE)) {
    cli::cli_abort(
      "GEPA checkpoint evaluation row indices are duplicated or unordered",
      class = "dsprrr_optimizer_checkpoint_malformed"
    )
  }
  invisible(rows)
}

gepa_checkpoint_initial_state <- function(program, component_specs) {
  baseline <- gepa_component_candidate(program)
  list(
    schema_version = 1L,
    phase = "initializing",
    generation = 1L,
    generations_completed = 0L,
    population = list(gepa_checkpoint_encode_candidate(baseline)),
    next_population = list(),
    next_proposal_index = 2L,
    active_proposal = NULL,
    candidate_index = 1L,
    active_candidate = NULL,
    active_evaluation = NULL,
    generation_record_keys = character(),
    all_records = list(),
    best_record_key = NULL,
    merge_invocations = 0L,
    lineage_merges = 0L,
    all_generations = list(),
    termination = NULL,
    no_mutable_components = length(component_specs) == 0L,
    screening_step = 0L,
    minibatch_rejections = 0L,
    generation_screened_out = 0L
  )
}

gepa_checkpoint_state_fields <- function() {
  c(
    "schema_version",
    "phase",
    "generation",
    "generations_completed",
    "population",
    "next_population",
    "next_proposal_index",
    "active_proposal",
    "candidate_index",
    "active_candidate",
    "active_evaluation",
    "generation_record_keys",
    "all_records",
    "best_record_key",
    "merge_invocations",
    "lineage_merges",
    "all_generations",
    "termination",
    "no_mutable_components",
    "screening_step",
    "minibatch_rejections",
    "generation_screened_out"
  )
}

gepa_is_scalar_int <- function(x, min = NULL, max = NULL) {
  is.integer(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    (is.null(min) || x >= min) &&
    (is.null(max) || x <= max)
}

gepa_is_scalar_string <- function(x, nonempty = FALSE, choices = NULL) {
  is.character(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    (!nonempty || nzchar(x)) &&
    (is.null(choices) || x %in% choices)
}

gepa_is_scalar_num <- function(x) {
  is.numeric(x) && length(x) == 1L
}

gepa_is_named_record <- function(x, fields) {
  is.list(x) && identical(names(x), fields)
}

gepa_checkpoint_malformed <- function(message, record_key = NULL) {
  cli::cli_abort(
    message,
    class = "dsprrr_optimizer_checkpoint_malformed",
    record_key = record_key
  )
}

gepa_checkpoint_same_number <- function(actual, expected) {
  length(actual) == 1L &&
    length(expected) == 1L &&
    if (is.na(actual) || is.na(expected)) {
      is.na(actual) && is.na(expected)
    } else {
      identical(as.numeric(actual), as.numeric(expected))
    }
}

gepa_checkpoint_aggregate_score <- function(rows, dataset, path) {
  if (length(rows) != nrow(dataset)) {
    gepa_checkpoint_malformed(
      paste0(path, " does not contain every evaluation row.")
    )
  }
  as.numeric(optimizer_combine_eval_records(rows, dataset)@mean_score)
}

gepa_checkpoint_sum_metric_calls <- function(rows) {
  if (length(rows) == 0L) {
    return(0)
  }
  values <- vapply(rows, function(row) row$metric_calls, numeric(1))
  if (anyNA(values)) NA_real_ else sum(values)
}

gepa_checkpoint_completed_row_units <- function(budget, unit_id, rows) {
  if (length(rows) == 0L) {
    return(TRUE)
  }
  all(vapply(
    rows,
    function(row) {
      paste0(unit_id, ":row:", row$row_index) %in% budget$completed_units
    },
    logical(1)
  ))
}

gepa_validate_state_header <- function(state, component_specs, teleprompter) {
  valid <- gepa_is_named_record(state, gepa_checkpoint_state_fields()) &&
    identical(state$schema_version, 1L) &&
    gepa_is_scalar_string(
      state$phase,
      choices = c(
        "initializing",
        "evaluating",
        "selecting",
        "proposing",
        "complete"
      )
    ) &&
    gepa_is_scalar_int(
      state$generation,
      min = 1L,
      max = teleprompter@generations + 1L
    ) &&
    gepa_is_scalar_int(
      state$generations_completed,
      min = 0L,
      max = teleprompter@generations
    ) &&
    is.list(state$population) &&
    length(state$population) <= teleprompter@population_size &&
    is.list(state$next_population) &&
    length(state$next_population) <= teleprompter@population_size &&
    gepa_is_scalar_int(
      state$next_proposal_index,
      min = 1L,
      max = teleprompter@population_size + 1L
    ) &&
    gepa_is_scalar_int(
      state$candidate_index,
      min = 1L,
      max = length(state$population) + 1L
    ) &&
    is.character(state$generation_record_keys) &&
    !anyNA(state$generation_record_keys) &&
    all(nzchar(state$generation_record_keys)) &&
    !anyDuplicated(state$generation_record_keys) &&
    is.list(state$all_records) &&
    is.list(state$all_generations) &&
    gepa_is_scalar_int(state$merge_invocations, min = 0L) &&
    gepa_is_scalar_int(
      state$lineage_merges,
      min = 0L,
      max = state$merge_invocations
    ) &&
    rlang::is_bool(state$no_mutable_components) &&
    gepa_is_scalar_int(state$screening_step, min = 0L) &&
    gepa_is_scalar_int(state$minibatch_rejections, min = 0L) &&
    gepa_is_scalar_int(
      state$generation_screened_out,
      min = 0L,
      max = state$minibatch_rejections
    ) &&
    (is.null(state$termination) ||
      gepa_is_scalar_string(state$termination, nonempty = TRUE)) &&
    (is.null(state$best_record_key) ||
      gepa_is_scalar_string(state$best_record_key))
  if (!valid) {
    gepa_checkpoint_malformed("GEPA checkpoint search state is malformed")
  }
  if (!identical(state$no_mutable_components, length(component_specs) == 0L)) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint mutable-component scope is incompatible"
    )
  }
}

gepa_validate_committed_records <- function(
  state,
  program,
  component_specs,
  metric_names,
  validation_dataset,
  discovery_dataset,
  teleprompter,
  budget
) {
  record_keys <- names(state$all_records)
  if (length(state$all_records) == 0L) {
    record_keys <- character()
  } else if (
    is.null(record_keys) ||
      anyNA(record_keys) ||
      !all(nzchar(record_keys)) ||
      anyDuplicated(record_keys)
  ) {
    gepa_checkpoint_malformed("GEPA checkpoint record keys are malformed")
  }
  fields <- c(
    "record_key",
    "candidate",
    "candidate_id",
    "parents",
    "lineage",
    "candidate_valid",
    "scores",
    "metric_rows",
    "discovery_rows",
    "discovery_complete",
    "discovery_metric_calls",
    "completed_metrics",
    "complete",
    "generation",
    "index"
  )
  for (key in record_keys) {
    record <- state$all_records[[key]]
    valid_record <- gepa_is_named_record(record, fields) &&
      identical(record$record_key, key) &&
      gepa_is_scalar_string(record$candidate_id) &&
      is.character(record$parents) &&
      is.list(record$lineage) &&
      rlang::is_bool(record$candidate_valid) &&
      is.numeric(record$scores) &&
      length(record$scores) == length(metric_names) &&
      identical(names(record$scores), metric_names) &&
      is.list(record$metric_rows) &&
      length(record$metric_rows) == length(metric_names) &&
      is.list(record$discovery_rows) &&
      rlang::is_bool(record$discovery_complete) &&
      isTRUE(record$discovery_complete) &&
      gepa_is_scalar_num(record$discovery_metric_calls) &&
      rlang::is_bool(record$complete) &&
      isTRUE(record$complete) &&
      gepa_is_scalar_int(record$completed_metrics) &&
      record$completed_metrics == length(metric_names) &&
      gepa_is_scalar_int(
        record$generation,
        min = 1L,
        max = teleprompter@generations
      ) &&
      gepa_is_scalar_int(
        record$index,
        min = 1L,
        max = teleprompter@population_size
      )
    if (!valid_record) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint candidate record is malformed",
        record_key = key
      )
    }
    candidate <- gepa_checkpoint_decode_candidate(
      record$candidate,
      program,
      component_specs
    )
    if (
      !identical(gepa_component_candidate_id(candidate), record$candidate_id) ||
        !identical(isTRUE(candidate$valid), isTRUE(record$candidate_valid)) ||
        !identical(
          gepa_component_candidate_lineage(candidate),
          record$lineage
        ) ||
        !identical(
          gepa_component_candidate_lineage(candidate)$parents,
          record$parents
        ) ||
        !identical(
          key,
          gepa_checkpoint_record_key(record$generation, record$index)
        )
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint candidate lineage or identity does not match",
        record_key = key
      )
    }
    for (metric_index in seq_along(metric_names)) {
      metric_rows <- record$metric_rows[[metric_index]]
      row_path <- paste0(
        "all_records.",
        key,
        ".metric_rows[[",
        metric_index,
        "]]"
      )
      gepa_checkpoint_validate_rows(metric_rows, validation_dataset, row_path)
      metric_unit <- paste0(
        "gepa:generation:",
        record$generation,
        ":candidate:",
        record$index,
        ":metric:",
        metric_index
      )
      if (
        !metric_unit %in% budget$completed_units ||
          (isTRUE(record$candidate_valid) &&
            !gepa_checkpoint_completed_row_units(
              budget,
              metric_unit,
              metric_rows
            ))
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint candidate metric is not committed in the budget ledger.",
          record_key = key
        )
      }
      if (
        !gepa_checkpoint_same_number(
          record$scores[[metric_index]],
          gepa_checkpoint_aggregate_score(
            metric_rows,
            validation_dataset,
            row_path
          )
        )
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint metric score does not match its evaluation rows.",
          record_key = key
        )
      }
    }
    gepa_checkpoint_validate_rows(
      record$discovery_rows,
      discovery_dataset,
      paste0("all_records.", key, ".discovery_rows")
    )
    expected_discovery_calls <- 0
    if (isTRUE(record$candidate_valid)) {
      if (identical(validation_dataset, discovery_dataset)) {
        if (!identical(record$discovery_rows, record$metric_rows[[1L]])) {
          gepa_checkpoint_malformed(
            "GEPA checkpoint discovery rows do not match validation evidence.",
            record_key = key
          )
        }
        expected_discovery_calls <- gepa_checkpoint_sum_metric_calls(
          record$metric_rows[[1L]]
        )
      } else {
        expected_discovery_rows <- gepa_discovery_target_rows(
          discovery_dataset,
          teleprompter
        )
        if (length(record$discovery_rows) != expected_discovery_rows) {
          gepa_checkpoint_malformed(
            "GEPA checkpoint discovery rows are incomplete.",
            record_key = key
          )
        }
        discovery_unit <- paste0(
          "gepa:generation:",
          record$generation,
          ":candidate:",
          record$index,
          ":discovery"
        )
        if (
          !discovery_unit %in% budget$completed_units ||
            !gepa_checkpoint_completed_row_units(
              budget,
              discovery_unit,
              record$discovery_rows
            )
        ) {
          gepa_checkpoint_malformed(
            "GEPA checkpoint discovery evaluation is not committed in the budget ledger.",
            record_key = key
          )
        }
        expected_discovery_calls <- gepa_checkpoint_sum_metric_calls(
          record$discovery_rows
        )
      }
    } else if (
      identical(validation_dataset, discovery_dataset) &&
        !identical(record$discovery_rows, record$metric_rows[[1L]])
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint invalid-candidate discovery evidence is inconsistent.",
        record_key = key
      )
    }
    if (
      !gepa_checkpoint_same_number(
        record$discovery_metric_calls,
        expected_discovery_calls
      )
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint discovery usage does not match its evaluation rows.",
        record_key = key
      )
    }
  }
  record_keys
}

gepa_validate_generation_summaries <- function(
  state,
  record_keys,
  teleprompter
) {
  if (!all(state$generation_record_keys %in% record_keys)) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint state references a missing candidate record"
    )
  }
  if (length(state$generation_record_keys) > 0L) {
    generation_records <- state$all_records[state$generation_record_keys]
    if (
      any(vapply(
        generation_records,
        function(record) !identical(record$generation, state$generation),
        logical(1)
      ))
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint current-generation records have invalid linkage"
      )
    }
  }
  expected_current_keys <- record_keys[vapply(
    state$all_records,
    function(record) identical(record$generation, state$generation),
    logical(1)
  )]
  if (!identical(state$generation_record_keys, expected_current_keys)) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint current-generation record order is inconsistent."
    )
  }
  if (length(state$all_generations) > 0L) {
    if (
      is.null(names(state$all_generations)) ||
        anyDuplicated(names(state$all_generations))
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint generation summaries are malformed"
      )
    }
    summary_fields <- c(
      "generation",
      "record_keys",
      "n_selectable",
      "n_invalid"
    )
    for (generation_name in names(state$all_generations)) {
      summary <- state$all_generations[[generation_name]]
      if (
        !gepa_is_named_record(summary, summary_fields) ||
          !gepa_is_scalar_int(summary$generation) ||
          !is.character(summary$record_keys) ||
          anyNA(summary$record_keys) ||
          !all(summary$record_keys %in% record_keys) ||
          !gepa_is_scalar_int(summary$n_selectable, min = 0L) ||
          !gepa_is_scalar_int(summary$n_invalid, min = 0L)
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint generation summary is malformed."
        )
      }
      expected_generation_keys <- record_keys[vapply(
        state$all_records,
        function(record) {
          identical(record$generation, summary$generation) &&
            isTRUE(record$complete)
        },
        logical(1)
      )]
      expected_selectable <- sum(vapply(
        state$all_records[expected_generation_keys],
        function(record) isTRUE(record$candidate_valid),
        logical(1)
      ))
      expected_invalid <- sum(vapply(
        state$all_records[expected_generation_keys],
        function(record) !isTRUE(record$candidate_valid),
        logical(1)
      ))
      if (
        !identical(generation_name, as.character(summary$generation)) ||
          !identical(summary$record_keys, expected_generation_keys) ||
          !identical(summary$n_selectable, as.integer(expected_selectable)) ||
          !identical(summary$n_invalid, as.integer(expected_invalid))
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint generation summary does not match committed records."
        )
      }
    }
  }
  track_stats <- isTRUE(gepa_teleprompter_property(
    teleprompter,
    "track_stats",
    TRUE
  ))
  if (!track_stats && length(state$all_generations) > 0L) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint contains generation summaries while tracking is disabled."
    )
  }
  if (track_stats) {
    completed_summary_names <- if (state$generations_completed > 0L) {
      as.character(seq_len(state$generations_completed))
    } else {
      character()
    }
    if (!all(completed_summary_names %in% names(state$all_generations))) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint is missing a completed generation summary."
      )
    }
    allowed_summary_names <- unique(c(
      completed_summary_names,
      as.character(state$generation)
    ))
    if (!all(names(state$all_generations) %in% allowed_summary_names)) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint has a summary for an uncommitted generation."
      )
    }
    if (identical(state$phase, "complete") && !state$no_mutable_components) {
      max_rec_gen <- if (length(state$all_records) == 0L) {
        0L
      } else {
        max(vapply(state$all_records, `[[`, integer(1), "generation"))
      }
      gen_mismatch <- if (state$minibatch_rejections == 0L) {
        state$generations_completed != max_rec_gen
      } else {
        max_rec_gen > state$generations_completed
      }
      if (
        length(state$all_records) == 0L ||
          gen_mismatch ||
          !identical(names(state$all_generations), completed_summary_names)
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint completed generation history is incomplete."
        )
      }
    }
  }
}

gepa_validate_active_candidate <- function(
  state,
  program,
  component_specs,
  metric_names,
  validation_dataset,
  discovery_dataset,
  teleprompter,
  budget
) {
  active <- state$active_candidate
  if (is.null(active)) {
    return(invisible(NULL))
  }
  expected_active <- c(
    "candidate",
    "generation",
    "index",
    "scores",
    "metric_rows",
    "discovery_rows",
    "discovery_complete",
    "discovery_metric_calls",
    "completed_metrics",
    "candidate_valid",
    "minibatch_screen_complete"
  )
  valid <- gepa_is_named_record(active, expected_active) &&
    identical(active$generation, state$generation) &&
    identical(active$index, state$candidate_index) &&
    is.numeric(active$scores) &&
    length(active$scores) == length(metric_names) &&
    is.list(active$metric_rows) &&
    length(active$metric_rows) == length(metric_names) &&
    is.list(active$discovery_rows) &&
    rlang::is_bool(active$discovery_complete) &&
    gepa_is_scalar_num(active$discovery_metric_calls) &&
    gepa_is_scalar_int(
      active$completed_metrics,
      min = 0L,
      max = length(metric_names)
    ) &&
    rlang::is_bool(active$candidate_valid) &&
    rlang::is_bool(active$minibatch_screen_complete)
  if (!valid) {
    gepa_checkpoint_malformed("GEPA checkpoint active candidate is malformed")
  }
  for (metric_index in seq_along(metric_names)) {
    gepa_checkpoint_validate_rows(
      active$metric_rows[[metric_index]],
      validation_dataset,
      paste0("active_candidate.metric_rows[[", metric_index, "]]")
    )
  }
  gepa_checkpoint_validate_rows(
    active$discovery_rows,
    discovery_dataset,
    "active_candidate.discovery_rows"
  )
  candidate <- gepa_checkpoint_decode_candidate(
    active$candidate,
    program,
    component_specs
  )
  if (
    !identical(isTRUE(candidate$valid), isTRUE(active$candidate_valid)) ||
      state$candidate_index > length(state$population) ||
      !identical(
        gepa_component_candidate_id(candidate),
        gepa_component_candidate_id(gepa_checkpoint_decode_candidate(
          state$population[[state$candidate_index]],
          program,
          component_specs
        ))
      )
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint active candidate does not match the population cursor"
    )
  }
  if (!identical(names(active$scores), metric_names)) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint active metric names are malformed."
    )
  }
  for (metric_index in seq_along(metric_names)) {
    rows <- active$metric_rows[[metric_index]]
    metric_unit <- paste0(
      "gepa:generation:",
      state$generation,
      ":candidate:",
      state$candidate_index,
      ":metric:",
      metric_index
    )
    if (metric_index <= active$completed_metrics) {
      if (
        !metric_unit %in% budget$completed_units ||
          !gepa_checkpoint_same_number(
            active$scores[[metric_index]],
            gepa_checkpoint_aggregate_score(
              rows,
              validation_dataset,
              paste0("active_candidate.metric_rows[[", metric_index, "]]")
            )
          ) ||
          (isTRUE(active$candidate_valid) &&
            !gepa_checkpoint_completed_row_units(budget, metric_unit, rows))
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint active metric score or ledger does not match its rows."
        )
      }
    } else if (length(rows) != 0L || !is.na(active$scores[[metric_index]])) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint contains uncommitted metric evidence."
      )
    }
  }
  if (isTRUE(active$discovery_complete)) {
    if (
      identical(validation_dataset, discovery_dataset) &&
        active$completed_metrics >= 1L
    ) {
      if (
        !identical(active$discovery_rows, active$metric_rows[[1L]]) ||
          !gepa_checkpoint_same_number(
            active$discovery_metric_calls,
            gepa_checkpoint_sum_metric_calls(active$metric_rows[[1L]])
          )
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint active discovery evidence is inconsistent."
        )
      }
    } else if (isTRUE(active$candidate_valid)) {
      expected_discovery_rows <- gepa_discovery_target_rows(
        discovery_dataset,
        teleprompter
      )
      if (
        active$completed_metrics != length(metric_names) ||
          length(active$discovery_rows) != expected_discovery_rows ||
          !gepa_checkpoint_same_number(
            active$discovery_metric_calls,
            gepa_checkpoint_sum_metric_calls(active$discovery_rows)
          )
      ) {
        gepa_checkpoint_malformed(
          "GEPA checkpoint active discovery evaluation is incomplete."
        )
      }
    } else if (
      length(active$discovery_rows) != 0L ||
        !gepa_checkpoint_same_number(active$discovery_metric_calls, 0)
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint invalid-candidate discovery evidence is inconsistent."
      )
    }
  } else if (
    length(active$discovery_rows) != 0L ||
      !gepa_checkpoint_same_number(active$discovery_metric_calls, 0)
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint has uncommitted discovery evidence."
    )
  }
}

gepa_validate_active_evaluation <- function(
  state,
  metric_names,
  validation_dataset,
  discovery_dataset,
  budget
) {
  evaluation <- state$active_evaluation
  if (is.null(evaluation)) {
    return(invisible(NULL))
  }
  expected_eval <- c("role", "metric_index", "unit_id", "rows")
  dataset <- if (identical(evaluation$role, "discovery")) {
    discovery_dataset
  } else {
    validation_dataset
  }
  valid <- gepa_is_named_record(evaluation, expected_eval) &&
    gepa_is_scalar_string(
      evaluation$role,
      choices = c("metric", "discovery", "minibatch_screen")
    ) &&
    gepa_is_scalar_int(
      evaluation$metric_index,
      min = 1L,
      max = length(metric_names)
    ) &&
    (!evaluation$role %in% c("discovery", "minibatch_screen") ||
      evaluation$metric_index == 1L) &&
    gepa_is_scalar_string(evaluation$unit_id) &&
    is.list(evaluation$rows)
  if (!valid) {
    gepa_checkpoint_malformed("GEPA checkpoint active evaluation is malformed")
  }
  gepa_checkpoint_validate_rows(
    evaluation$rows,
    dataset,
    "active_evaluation.rows"
  )
  active_candidate <- state$active_candidate
  expected_unit <- if (identical(evaluation$role, "discovery")) {
    paste0(
      "gepa:generation:",
      state$generation,
      ":candidate:",
      state$candidate_index,
      ":discovery"
    )
  } else {
    paste0(
      "gepa:generation:",
      state$generation,
      ":candidate:",
      state$candidate_index,
      ":metric:",
      evaluation$metric_index
    )
  }
  rows_consistent <- if (isTRUE(active_candidate$candidate_valid)) {
    gepa_checkpoint_completed_row_units(
      budget,
      evaluation$unit_id,
      evaluation$rows
    )
  } else {
    length(evaluation$rows) == 0L ||
      (length(evaluation$rows) == nrow(dataset) &&
        evaluation$unit_id %in% budget$completed_units)
  }
  if (
    is.null(active_candidate) ||
      !identical(evaluation$unit_id, expected_unit) ||
      (!evaluation$role %in% c("discovery", "minibatch_screen") &&
        evaluation$metric_index != active_candidate$completed_metrics + 1L) ||
      (identical(evaluation$role, "minibatch_screen") &&
        (active_candidate$completed_metrics != 0L ||
          isTRUE(active_candidate$minibatch_screen_complete))) ||
      !rows_consistent
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint active evaluation cursor is inconsistent"
    )
  }
  if (
    identical(evaluation$role, "discovery") &&
      isTRUE(active_candidate$discovery_complete)
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint discovery evaluation was already committed"
    )
  }
}

gepa_validate_active_proposal <- function(
  state,
  program,
  component_specs,
  record_keys
) {
  proposal <- state$active_proposal
  if (is.null(proposal)) {
    return(invisible(NULL))
  }
  expected_proposal <- c(
    "kind",
    "candidate",
    "parent1_record_key",
    "parent1_id",
    "parent2_id",
    "component_id",
    "unit_id",
    "selector_context",
    "mutation",
    "merge_invocation_delta",
    "lineage_merge_delta",
    "staged_candidate",
    "next_component_index"
  )
  valid <- gepa_is_named_record(proposal, expected_proposal) &&
    gepa_is_scalar_string(
      proposal$kind,
      choices = c("initial", "generation")
    ) &&
    (is.null(proposal$parent1_record_key) ||
      (gepa_is_scalar_string(proposal$parent1_record_key) &&
        proposal$parent1_record_key %in% record_keys)) &&
    gepa_is_scalar_string(proposal$parent1_id) &&
    gepa_is_scalar_string(proposal$parent2_id) &&
    rlang::is_bool(proposal$mutation) &&
    (is.null(proposal$component_id) ||
      (is.character(proposal$component_id) &&
        length(proposal$component_id) >= 1L &&
        !anyNA(proposal$component_id) &&
        all(nzchar(proposal$component_id)) &&
        !anyDuplicated(proposal$component_id) &&
        all(proposal$component_id %in% names(component_specs)))) &&
    identical(isTRUE(proposal$mutation), !is.null(proposal$component_id)) &&
    gepa_is_scalar_string(proposal$unit_id) &&
    identical(isTRUE(proposal$mutation), nzchar(proposal$unit_id)) &&
    is.list(proposal$selector_context) &&
    gepa_is_scalar_int(proposal$merge_invocation_delta, min = 0L) &&
    gepa_is_scalar_int(
      proposal$lineage_merge_delta,
      min = 0L,
      max = proposal$merge_invocation_delta
    ) &&
    gepa_is_scalar_int(
      proposal$next_component_index,
      min = 1L,
      max = max(1L, length(proposal$component_id)) + 1L
    ) &&
    (is.null(proposal$staged_candidate) || proposal$next_component_index > 1L)
  if (!valid) {
    gepa_checkpoint_malformed("GEPA checkpoint active proposal is malformed")
  }
  if (!is.null(proposal$staged_candidate)) {
    gepa_checkpoint_decode_candidate(
      proposal$staged_candidate,
      program,
      component_specs
    )
  }
  candidate <- gepa_checkpoint_decode_candidate(
    proposal$candidate,
    program,
    component_specs
  )
  if (
    identical(proposal$kind, "initial") &&
      !identical(gepa_component_candidate_id(candidate), proposal$parent1_id)
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint initialization proposal parent is malformed"
    )
  }
  if (
    identical(proposal$kind, "generation") &&
      (is.null(proposal$parent1_record_key) ||
        !identical(
          state$all_records[[proposal$parent1_record_key]]$candidate_id,
          proposal$parent1_id
        ) ||
        !proposal$parent2_id %in%
          vapply(state$all_records, `[[`, character(1), "candidate_id"))
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint proposal parent linkage is malformed"
    )
  }
}

gepa_validate_phase_cursors <- function(state, teleprompter) {
  if (identical(state$phase, "initializing")) {
    if (
      length(state$population) != state$next_proposal_index - 1L ||
        state$next_proposal_index > teleprompter@population_size ||
        length(state$all_records) != 0L ||
        length(state$generation_record_keys) != 0L
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint initialization cursor is inconsistent."
      )
    }
  } else if (identical(state$phase, "proposing")) {
    if (
      length(state$population) != teleprompter@population_size ||
        length(state$next_population) != state$next_proposal_index - 1L ||
        state$next_proposal_index > teleprompter@population_size ||
        state$candidate_index != 1L ||
        length(state$generation_record_keys) != 0L
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint proposal cursor is inconsistent."
      )
    }
  } else if (state$phase %in% c("evaluating", "selecting")) {
    if (
      length(state$population) != teleprompter@population_size ||
        length(state$generation_record_keys) + state$generation_screened_out !=
          state$candidate_index - 1L ||
        (state$phase == "selecting" &&
          state$candidate_index != length(state$population) + 1L) ||
        (state$candidate_index <= length(state$population) &&
          is.null(state$active_candidate) &&
          !is.null(state$active_evaluation)) ||
        (state$candidate_index > length(state$population) &&
          (!is.null(state$active_candidate) ||
            !is.null(state$active_evaluation)))
    ) {
      gepa_checkpoint_malformed(
        "GEPA checkpoint evaluation cursor is inconsistent."
      )
    }
  }
  if (
    (identical(state$phase, "selecting") &&
      (state$candidate_index <= length(state$population) ||
        !is.null(state$active_candidate) ||
        !is.null(state$active_evaluation))) ||
      (state$phase %in%
        c("initializing", "proposing") &&
        (!is.null(state$active_candidate) ||
          !is.null(state$active_evaluation))) ||
      (identical(state$phase, "complete") &&
        (is.null(state$termination) ||
          !is.null(state$active_proposal) ||
          !is.null(state$active_candidate) ||
          !is.null(state$active_evaluation))) ||
      (identical(state$phase, "proposing") && state$generation < 2L) ||
      (identical(state$phase, "initializing") && state$generation != 1L)
  ) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint phase cursors are inconsistent"
    )
  }
}

gepa_checkpoint_state_validate <- function(
  state,
  program,
  component_specs,
  metric_names,
  validation_dataset,
  discovery_dataset,
  teleprompter,
  budget
) {
  gepa_validate_state_header(state, component_specs, teleprompter)
  decode_candidates <- function(values, path) {
    lapply(seq_along(values), function(index) {
      tryCatch(
        gepa_checkpoint_decode_candidate(
          values[[index]],
          program,
          component_specs
        ),
        error = function(error) {
          if (inherits(error, "dsprrr_optimizer_checkpoint_malformed")) {
            stop(error)
          }
          cli::cli_abort(
            "GEPA checkpoint candidate state is malformed",
            class = "dsprrr_optimizer_checkpoint_malformed",
            path = paste0(path, "[[", index, "]"),
            parent = error
          )
        }
      )
    })
  }
  decode_candidates(state$population, "population")
  decode_candidates(state$next_population, "next_population")

  record_keys <- gepa_validate_committed_records(
    state = state,
    program = program,
    component_specs = component_specs,
    metric_names = metric_names,
    validation_dataset = validation_dataset,
    discovery_dataset = discovery_dataset,
    teleprompter = teleprompter,
    budget = budget
  )
  expected_best_record_key <- gepa_checkpoint_best_record_key(
    state$all_records,
    teleprompter@selection,
    metric_names
  )
  if (!identical(state$best_record_key, expected_best_record_key)) {
    gepa_checkpoint_malformed(
      "GEPA checkpoint best-record key does not match committed evaluation scores."
    )
  }
  gepa_validate_generation_summaries(state, record_keys, teleprompter)
  if (
    !is.null(state$best_record_key) && !state$best_record_key %in% record_keys
  ) {
    gepa_checkpoint_malformed("GEPA checkpoint best-record key is missing")
  }
  gepa_validate_active_candidate(
    state = state,
    program = program,
    component_specs = component_specs,
    metric_names = metric_names,
    validation_dataset = validation_dataset,
    discovery_dataset = discovery_dataset,
    teleprompter = teleprompter,
    budget = budget
  )
  gepa_validate_active_evaluation(
    state = state,
    metric_names = metric_names,
    validation_dataset = validation_dataset,
    discovery_dataset = discovery_dataset,
    budget = budget
  )
  gepa_validate_active_proposal(state, program, component_specs, record_keys)
  gepa_validate_phase_cursors(state, teleprompter)
  invisible(state)
}
