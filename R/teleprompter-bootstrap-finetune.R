# BootstrapFinetune Teleprompter
#
# Distills prompt-based programs into fine-tuned model weights via
# provider-neutral supervised fine-tuning (SFT) backends.

#' BootstrapFinetune: distill teacher traces into fine-tuned model weights
#'
#' @include teleprompter.R optimizer-core.R optimizer-logging.R finetune-backend.R
#'
#' @description
#' `BootstrapFinetune()` implements DSPy's weight-distillation optimizer. It
#' runs a teacher program (typically already optimized with [BootstrapFewShot()],
#' [MIPROv2()], or [GEPA()]) across `trainset`, optionally filters successful
#' traces with `metric`, converts each predictor's inputs and outputs into
#' standardized chat-SFT training examples, submits them to a
#' [finetune_backend()], and returns a student program wired to the resulting
#' fine-tuned model(s) with few-shot demonstrations stripped by default.
#'
#' @details
#' Works on single modules as well as composite programs (`PipelineModule`,
#' `ParallelModule`, and custom [module_graph()] composites), respecting
#' [freeze_modules()].
#'
#' When `multitask = TRUE` (the default), traces from every tunable predictor
#' in the program graph are pooled into a single fine-tuning dataset and one
#' fine-tuned model is attached across predictors. When `multitask = FALSE`,
#' each predictor path receives its own dataset and fine-tuning job.
#'
#' When `metric` is `NULL`, all successful teacher traces are retained, enabling
#' distillation on unlabeled inputs. When `metric` is provided, only traces
#' passing `metric_threshold` (or scoring strictly above `0` when
#' `metric_threshold` is `NULL`) are included in the fine-tuning dataset.
#'
#' @param metric Optional metric function used to filter teacher traces. When
#'   `NULL` (the default), all successful teacher traces are kept (unlabeled
#'   distillation).
#' @param metric_threshold Optional numeric threshold for keeping a teacher
#'   trace when `metric` is provided. `NULL` keeps traces with `score > 0`.
#' @param max_errors Integer; stop after this many consecutive failed teacher
#'   evaluations when [compile()] gets no `control` (default `5L`).
#' @param backend A [finetune_backend()] object controlling how training data
#'   is exported or submitted (for example [finetune_jsonl_backend()] or
#'   [finetune_openai_backend()]). `NULL` defaults to
#'   `finetune_jsonl_backend()`.
#' @param target_model Optional base model identifier to fine-tune (for example
#'   `"gpt-4o-mini-2024-07-18"`). When `NULL`, inferred from `.student_llm` or
#'   `.llm` if available.
#' @param multitask Logical scalar: `TRUE` (the default) pools traces across
#'   all predictors into one fine-tuning job; `FALSE` trains one model per
#'   predictor.
#' @param train_kwargs Named list of backend-specific training hyperparameters
#'   (for example `list(n_epochs = 3L)`).
#' @param strip_demos Logical scalar: `TRUE` (the default) clears few-shot
#'   demonstrations on the fine-tuned student predictors because those
#'   behaviors are distilled into model weights.
#' @param num_threads Optional positive integer concurrency hint (default
#'   `NULL`).
#' @param seed Optional random seed for shuffling training records before
#'   submission (default `0L`).
#' @param log_dir Optional directory for a [TrialLog].
#'
#' @return A `BootstrapFinetune` object to pass to [compile()].
#' @family teleprompters
#' @export
#' @examples
#' tp <- BootstrapFinetune(
#'   metric = metric_exact_match(field = "answer"),
#'   backend = finetune_jsonl_backend(dir = tempdir()),
#'   target_model = "gpt-4o-mini-2024-07-18"
#' )
#' tp
BootstrapFinetune <- S7::new_class(
  "BootstrapFinetune",
  parent = Teleprompter,
  properties = list(
    backend = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (!is.null(value) && !inherits(value, "dsprrr_finetune_backend")) {
          return("backend must be a dsprrr_finetune_backend or NULL")
        }
        NULL
      }
    ),
    target_model = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (is.null(value)) {
          return(NULL)
        }
        if (
          !is.character(value) ||
            length(value) != 1L ||
            is.na(value) ||
            !nzchar(trimws(value))
        ) {
          return("target_model must be a single non-empty string or NULL")
        }
        NULL
      }
    ),
    multitask = prop_scalar_bool("multitask", default = TRUE),
    train_kwargs = S7::new_property(
      S7::class_list,
      default = list(),
      validator = function(value) {
        if (length(value) > 0L && is.null(names(value))) {
          return("train_kwargs must be a named list")
        }
        NULL
      }
    ),
    strip_demos = prop_scalar_bool("strip_demos", default = TRUE),
    num_threads = prop_optional_seed(
      default = NULL,
      whole_number = TRUE,
      min = 1L,
      message = "num_threads must be a positive integer or NULL"
    ),
    seed = prop_optional_seed(default = 0L),
    log_dir = prop_optional_log_dir()
  )
)

#' Validate that a target predictor's active adapter is supported for training export
#' @noRd
finetune_validate_target_adapter <- function(predictor, path = "$") {
  active_adapter <- resolve_module_adapter(predictor)
  if (
    is.null(active_adapter) ||
      S7::S7_inherits(active_adapter, ChatAdapter) ||
      S7::S7_inherits(active_adapter, JSONAdapter)
  ) {
    return(active_adapter)
  }
  cli::cli_abort(
    c(
      "Unsupported adapter {.cls {class(active_adapter)[1L]}} on target {.val {path}} for training record formatting",
      "i" = "Supported adapters are {.code NULL} (native structured output), {.fn ChatAdapter}, and {.fn JSONAdapter}."
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
}

#' Validate that a teacher predictor can supply raw decision evidence for a student target
#' @noRd
finetune_validate_target_decisions <- function(
  student_target,
  teacher_target = NULL,
  path = "$"
) {
  student_decisions <- module_decisions(student_target)
  if (length(student_decisions) == 0L || is.null(teacher_target)) {
    return(invisible(NULL))
  }
  teacher_decisions <- module_decisions(teacher_target)
  missing_fields <- setdiff(names(student_decisions), names(teacher_decisions))
  if (length(missing_fields) > 0L) {
    cli::cli_abort(
      c(
        "Decision-enabled student target {.val {path}} requires a teacher with matching {.fn with_decisions} fields",
        "x" = "Missing decision fields on teacher: {.field {missing_fields}}"
      ),
      class = "dsprrr_optimizer_ineligible_error"
    )
  }
  for (field in names(student_decisions)) {
    s_dec <- student_decisions[[field]]
    t_dec <- teacher_decisions[[field]]
    if (!identical(s_dec$kind, t_dec$kind)) {
      cli::cli_abort(
        c(
          "Decision-enabled student target {.val {path}} has incompatible teacher decision kind for {.field {field}}",
          "x" = "Student uses {.val {s_dec$kind}}, teacher uses {.val {t_dec$kind}}."
        ),
        class = "dsprrr_optimizer_ineligible_error"
      )
    }
    if (isTRUE(t_dec$optional) && !isTRUE(s_dec$optional)) {
      cli::cli_abort(
        c(
          "Decision-enabled student target {.val {path}} requires {.field {field}} while teacher marks it optional"
        ),
        class = "dsprrr_optimizer_ineligible_error"
      )
    }
    if (identical(s_dec$kind, "choice")) {
      s_vals <- as.character(s_dec$values %||% character())
      t_vals <- as.character(t_dec$values %||% character())
      if (!setequal(s_vals, t_vals)) {
        cli::cli_abort(
          c(
            "Decision-enabled student target {.val {path}} has incompatible teacher choice options for {.field {field}}",
            "x" = "Student expects {.val {s_vals}}, teacher produces {.val {t_vals}}."
          ),
          class = "dsprrr_optimizer_ineligible_error"
        )
      }
    } else if (identical(s_dec$kind, "score")) {
      s_vals <- as.character(s_dec$values %||% character())
      t_vals <- as.character(t_dec$values %||% character())
      if (!identical(s_vals, t_vals)) {
        cli::cli_abort(
          c(
            "Decision-enabled student target {.val {path}} has incompatible teacher score levels for {.field {field}}",
            "x" = "Student expects {.val {s_vals}}, teacher produces {.val {t_vals}}."
          ),
          class = "dsprrr_optimizer_ineligible_error"
        )
      }
    }
  }
  invisible(NULL)
}

#' Extract a single dataset row's input cells, unwrapping list-columns
#' @noRd
finetune_extract_row_inputs <- function(row_df, input_names) {
  cols <- intersect(input_names, names(row_df))
  stats::setNames(
    lapply(cols, function(col) row_df[[col]][[1L]]),
    cols
  )
}

#' Validate target module compatibility for chat training record formatting
#' @noRd
finetune_validate_target_module <- function(predictor, path = "$") {
  if (
    inherits(predictor, "ReactModule") &&
      identical(
        predictor$config$.react_finalization %||% "structured",
        "submit"
      )
  ) {
    cli::cli_abort(
      c(
        "Submit-finalized ReAct target {.val {path}} is not supported for chat training record export",
        "x" = "{.code finalization = \"submit\"} requires tool-call submissions that chat record formatting does not emit.",
        "i" = "Use {.code finalization = \"structured\"} on {.fn react} targets."
      ),
      class = "dsprrr_optimizer_ineligible_error"
    )
  }
  finetune_validate_target_adapter(predictor, path = path)
}

#' Extract one row of a data frame as a named list, unwrapping list-columns
#' @noRd
finetune_extract_df_row <- function(df, i) {
  col_names <- names(df)
  stats::setNames(
    lapply(col_names, function(col) {
      column <- df[[col]]
      if (is.data.frame(column)) {
        finetune_extract_df_row(column, i)
      } else {
        column[[i]]
      }
    }),
    col_names
  )
}

#' Preserve schema-declared array shapes before JSON serialization with auto_unbox = TRUE
#' @noRd
finetune_prepare_json_value <- function(value, type_spec) {
  if (is.null(value) || is.null(type_spec)) {
    return(value)
  }
  if (inherits(type_spec, "ellmer::TypeArray")) {
    item_spec <- tryCatch(type_spec@items, error = function(e) NULL)
    items <- if (is.list(value) && !is.data.frame(value)) {
      unname(value)
    } else if (is.data.frame(value)) {
      lapply(seq_len(nrow(value)), function(i) {
        finetune_extract_df_row(value, i)
      })
    } else {
      as.list(unname(value))
    }
    prepared <- lapply(
      items,
      finetune_prepare_json_value,
      type_spec = item_spec
    )
    return(I(prepared))
  }
  if (inherits(type_spec, "ellmer::TypeObject") && is.list(value)) {
    if (length(value) && is.null(names(value))) {
      return(value)
    }
    props <- adapter_output_specs(type_spec)
    # Retain permitted extra fields, but never export ignored properties.
    fields <- names(props)
    if (isTRUE(type_spec@additional_properties)) {
      fields <- c(fields, setdiff(names(value), names(type_spec@properties)))
    }
    out <- value[names(value) %in% fields]
    if (!length(out)) {
      return(stats::setNames(list(), character()))
    }
    for (nm in intersect(names(out), names(props))) {
      out[nm] <- list(finetune_prepare_json_value(out[[nm]], props[[nm]]))
    }
    return(out)
  }
  value
}

#' Format a single ChatAdapter field value while preserving array/object JSON shapes
#' @noRd
finetune_format_chat_adapter_field <- function(value, type_spec) {
  if (
    inherits(type_spec, "ellmer::TypeArray") ||
      inherits(type_spec, "ellmer::TypeObject")
  ) {
    prepared <- finetune_prepare_json_value(value, type_spec)
    return(as.character(jsonlite::toJSON(
      prepared,
      auto_unbox = TRUE,
      null = "null"
    )))
  }
  chat_adapter_format_value(value)
}

#' Format a structured output value using ChatAdapter marker syntax
#' @noRd
finetune_format_chat_adapter_output <- function(output, output_type) {
  output_specs <- adapter_output_specs(output_type)
  output_names <- names(output_specs)
  lines <- character()
  if (!inherits(output_type, "ellmer::TypeObject")) {
    val <- if (
      is.list(output) &&
        !is.null(names(output)) &&
        output_names[[1L]] %in% names(output)
    ) {
      output[[output_names[[1L]]]]
    } else {
      output
    }
    lines <- c(
      paste0("[[ ## ", output_names[[1L]], " ## ]]"),
      finetune_format_chat_adapter_field(val, output_specs[[1L]])
    )
  } else {
    out_list <- if (is.list(output) && !is.null(names(output))) {
      output
    } else if (length(output_names) == 1L) {
      stats::setNames(list(output), output_names[[1L]])
    } else {
      cli::cli_abort(
        "Cannot format unnamed output for multi-field ChatAdapter signature",
        class = "dsprrr_optimizer_ineligible_error"
      )
    }
    for (name in intersect(output_names, names(out_list))) {
      lines <- c(
        lines,
        paste0("[[ ## ", name, " ## ]]"),
        finetune_format_chat_adapter_field(
          out_list[[name]],
          output_specs[[name]]
        )
      )
    }
  }
  paste(c(lines, "[[ ## completed ## ]]"), collapse = "\n")
}

#' Serialize one ellmer Content attachment for chat fine-tuning JSONL records
#' @noRd
finetune_serialize_content_part <- function(item) {
  if (inherits(item, "ellmer::ContentImageRemote")) {
    image_url <- list(url = S7::prop(item, "url"))
    detail <- tryCatch(S7::prop(item, "detail"), error = function(e) NULL)
    if (is.character(detail) && length(detail) == 1L && nzchar(detail)) {
      image_url$detail <- detail
    }
    return(list(type = "image_url", image_url = image_url))
  }
  if (inherits(item, "ellmer::ContentImageInline")) {
    mime <- S7::prop(item, "type")
    data <- S7::prop(item, "data")
    return(list(
      type = "image_url",
      image_url = list(url = paste0("data:", mime, ";base64,", data))
    ))
  }
  if (inherits(item, "ellmer::ContentPDF")) {
    mime <- tryCatch(S7::prop(item, "type"), error = function(e) {
      "application/pdf"
    })
    data <- S7::prop(item, "data")
    filename <- tryCatch(S7::prop(item, "filename"), error = function(e) {
      "document.pdf"
    })
    return(list(
      type = "file",
      file = list(
        filename = filename,
        file_data = paste0("data:", mime, ";base64,", data)
      )
    ))
  }
  if (inherits(item, "ellmer::ContentText")) {
    return(list(type = "text", text = S7::prop(item, "text")))
  }
  cli::cli_abort(
    c(
      "Unsupported multimodal attachment {.cls {class(item)[1L]}} for training record export",
      "i" = "Supported attachments are {.cls ellmer::ContentImageRemote}, {.cls ellmer::ContentImageInline}, {.cls ellmer::ContentPDF}, and {.cls ellmer::ContentText}."
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
}

#' Format a predictor trace into one chat-SFT training record
#' @noRd
finetune_format_chat_record <- function(
  predictor,
  inputs,
  output,
  strip_demos = TRUE,
  path = "$",
  raw_output = NULL,
  system_prompt = NULL
) {
  clean_mod <- copy_module(predictor)
  if (isTRUE(strip_demos)) {
    clean_mod$demos <- list()
  }
  active_adapter <- finetune_validate_target_module(clean_mod, path = path)
  decisions <- module_decisions(clean_mod)
  req_output_type <- decision_request_type(
    clean_mod$signature@output_type,
    decisions
  )
  target_output <- output
  if (length(decisions) > 0L) {
    if (is.null(raw_output)) {
      cli::cli_abort(
        c(
          "Cannot format training record for decision-enabled target {.val {path}} without pre-decoding probability evidence",
          "i" = "Ensure the teacher predictor runs with matching {.fn with_decisions} configuration."
        ),
        class = "dsprrr_optimizer_ineligible_error"
      )
    }
    # The teacher can decode more fields than the student. Keep those native
    # values and restore evidence only where the student requests it.
    fields <- intersect(names(decisions), names(raw_output))
    target_output[fields] <- raw_output[fields]
  }

  request <- build_module_request(clean_mod, inputs)
  system_content <- system_prompt %||% request$system_prompt %||% ""

  if (S7::S7_inherits(active_adapter, ChatAdapter)) {
    demos <- clean_mod$demos %||% list()
    # A fieldless object occupies a single answer section in both the
    # prompt and the target. Keep its JSON intact, including explicit nulls.
    if (!length(adapter_output_specs(req_output_type))) {
      demos <- lapply(demos, function(demo) {
        if (!is.null(demo$output)) {
          demo$output <- list(
            answer = finetune_format_chat_adapter_field(
              demo$output,
              req_output_type
            )
          )
        }
        demo
      })
      target_output <- list(answer = target_output)
      req_output_type <- ellmer::type_object(answer = req_output_type)
    }
    sig <- adapter_effective_signature(clean_mod$signature, req_output_type)
    user_content <- adapter_format_module_prompt(
      active_adapter,
      sig,
      inputs,
      demos = demos,
      template_prompt = adapter_rendered_template(clean_mod, inputs)
    )
    assistant_content <- finetune_format_chat_adapter_output(
      target_output,
      req_output_type
    )
  } else if (
    S7::S7_inherits(active_adapter, JSONAdapter) &&
      !isTRUE(active_adapter@use_native_structured_output)
  ) {
    sig <- adapter_effective_signature(clean_mod$signature, req_output_type)
    user_content <- adapter_format_module_prompt(
      active_adapter,
      sig,
      inputs,
      demos = clean_mod$demos %||% list(),
      template_prompt = adapter_rendered_template(clean_mod, inputs)
    )
    output_specs <- adapter_output_specs(req_output_type)
    prepared <- finetune_prepare_json_value(target_output, req_output_type)
    out_obj <- if (
      inherits(req_output_type, "ellmer::TypeObject") &&
        is.list(prepared) &&
        !is.null(names(prepared))
    ) {
      prepared
    } else {
      stats::setNames(list(prepared), names(output_specs)[[1L]])
    }
    assistant_content <- as.character(jsonlite::toJSON(
      out_obj,
      auto_unbox = TRUE,
      null = "null"
    ))
  } else {
    user_content <- request$user_message %||% request$full_prompt %||% ""
    is_plain_scalar_string <- !inherits(req_output_type, "ellmer::TypeArray") &&
      !inherits(req_output_type, "ellmer::TypeObject") &&
      is.character(target_output) &&
      length(target_output) == 1L
    assistant_content <- if (is_plain_scalar_string) {
      target_output
    } else {
      prepared <- finetune_prepare_json_value(target_output, req_output_type)
      as.character(jsonlite::toJSON(
        prepared,
        auto_unbox = TRUE,
        null = "null"
      ))
    }
  }

  content_inputs <- unname(Filter(is_content_input, inputs))
  user_msg_content <- if (length(content_inputs) > 0L) {
    parts <- c(
      list(list(type = "text", text = user_content)),
      lapply(content_inputs, finetune_serialize_content_part)
    )
    I(parts)
  } else {
    user_content
  }

  messages <- list()
  if (
    is.character(system_content) &&
      length(system_content) == 1L &&
      !is.na(system_content) &&
      nzchar(trimws(system_content))
  ) {
    messages[[length(messages) + 1L]] <- list(
      role = "system",
      content = system_content
    )
  }
  messages[[length(messages) + 1L]] <- list(
    role = "user",
    content = user_msg_content
  )
  messages[[length(messages) + 1L]] <- list(
    role = "assistant",
    content = assistant_content
  )

  list(
    predictor_path = path,
    messages = messages
  )
}

#' Compile method for BootstrapFinetune
#' @noRd
compile_bootstrap_finetune <- function(
  teleprompter,
  program,
  trainset,
  teacher = NULL,
  .llm = NULL,
  .student_llm = NULL,
  control = NULL,
  ...
) {
  if (!inherits(program, "Module")) {
    cli::cli_abort("BootstrapFinetune requires a Module object")
  }
  if (!is.data.frame(trainset)) {
    cli::cli_abort("{.arg trainset} must be a data frame")
  }
  if (nrow(trainset) == 0L) {
    cli::cli_warn("Empty trainset provided, returning unmodified program")
    return(program)
  }
  if (!is.null(teacher) && !inherits(teacher, "Module")) {
    cli::cli_abort("{.arg teacher} must be a Module object or NULL")
  }

  targets <- Filter(
    function(mod) inherits(mod, "PredictModule"),
    graph_demo_targets(program, boundaries = "respect")
  )
  if (length(targets) == 0L) {
    targets <- Filter(
      function(mod) inherits(mod, "PredictModule"),
      graph_instruction_targets(program, boundaries = "respect")
    )
  }
  if (length(targets) == 0L) {
    cli::cli_abort(
      c(
        "BootstrapFinetune requires at least one mutable PredictModule target in the program graph",
        "i" = "Modules without prompt-template predictors (such as standalone RAGModule) are not supported."
      ),
      class = "dsprrr_optimizer_ineligible_error"
    )
  }
  target_paths <- names(targets)
  is_single_root <- length(target_paths) == 1L && identical(target_paths, "$")

  control <- optimizer_control_for_teleprompter(
    teleprompter,
    control = control
  )
  budget <- new_optimizer_budget(control)
  backend <- teleprompter@backend %||% finetune_jsonl_backend()

  if (!is.null(teleprompter@seed) && !is.na(teleprompter@seed)) {
    withr::local_seed(as.integer(teleprompter@seed))
  }

  teacher_prog <- copy_module(teacher %||% program)
  teacher_targets <- stats::setNames(
    lapply(target_paths, function(path) {
      graph_target_module(teacher_prog, path)
    }),
    target_paths
  )

  for (path in target_paths) {
    student_target <- graph_target_module(program, path)
    finetune_validate_target_module(student_target, path = path)
    finetune_validate_target_decisions(
      student_target,
      teacher_target = teacher_targets[[path]],
      path = path
    )
  }

  input_names <- get_input_names(program$signature)
  metric <- teleprompter@metric
  threshold <- teleprompter@metric_threshold

  records_by_path <- stats::setNames(
    vector("list", length(target_paths)),
    target_paths
  )
  n_collected <- 0L
  n_kept <- 0L
  kept_scores <- numeric()

  # Trace teacher across trainset rows under OptimizerBudget control
  for (row_idx in seq_len(nrow(trainset))) {
    if (optimizer_budget_stopped(budget)) {
      break
    }
    unit_id <- paste0("bootstrap_finetune:trace:row:", row_idx)
    if (
      !optimizer_budget_preflight(
        budget,
        stage = "bootstrap_finetune_trace",
        planned = list(
          metric_calls = if (is.null(metric)) 0L else 1L,
          provider_calls = 1L,
          input_tokens = 1L,
          output_tokens = 1L,
          total_tokens = 1L
        ),
        unit_id = unit_id,
        work_unit = "bootstrap_finetune_row",
        max_started = 0L
      )
    ) {
      break
    }

    row_df <- trainset[row_idx, , drop = FALSE]
    example_inputs <- finetune_extract_row_inputs(row_df, input_names)
    row_teacher <- copy_module(teacher_prog)
    row_llm <- if (!is.null(.llm)) {
      clone_ellmer_chat(.llm, arg = ".llm", reset_turns = TRUE)
    } else {
      NULL
    }
    if (is.null(row_llm)) {
      row_teacher <- optimizer_clone_program_leaf_chats(row_teacher)
      default_chat <- get_default_chat(create = FALSE)
      if (!is.null(default_chat)) {
        graph <- module_leaf_nodes(row_teacher, cycles = "error")
        for (leaf in graph$module) {
          if (
            inherits(leaf, "PredictModule") &&
              is.null(tryCatch(leaf$chat, error = function(e) NULL))
          ) {
            leaf$chat <- clone_ellmer_chat(
              default_chat,
              arg = "default_chat",
              reset_turns = TRUE
            )
          }
        }
      }
    }
    row_teacher_targets <- stats::setNames(
      lapply(target_paths, function(path) {
        graph_target_module(row_teacher, path)
      }),
      target_paths
    )
    collector <- new_predictor_trace_collector(row_teacher_targets)
    trace_count_before <- length(row_teacher$state$traces %||% list())

    run_out <- tryCatch(
      {
        on.exit(clear_predictor_trace_collector(collector), add = TRUE)
        with_dsprrr_context_sync(
          list(bootstrap_trace_collector = collector),
          row_teacher$forward(
            example_inputs,
            .llm = row_llm,
            trace = TRUE
          )
        )
      },
      error = function(e) e
    )

    if (inherits(run_out, "condition")) {
      record_optimizer_usage(
        budget,
        optimizer_unknown_provider_usage(),
        stage = "bootstrap_finetune_trace",
        unit_id = unit_id,
        work_unit = "bootstrap_finetune_row",
        max_started = 1L
      )
      record_optimizer_outcome(
        budget,
        success = FALSE,
        stage = "bootstrap_finetune_trace",
        condition = run_out
      )
      optimizer_budget_complete_unit(budget, unit_id)
      next
    }

    n_collected <- n_collected + 1L
    captured <- collect_predictor_traces(collector, target_paths)
    prediction <- optimizer_forward_output(run_out)
    trace_events <- new_evaluation_trace_events(
      row_teacher,
      trace_count_before
    )
    row_meta <- if (
      is.data.frame(run_out) &&
        "metadata" %in% names(run_out) &&
        nrow(run_out) > 0L
    ) {
      run_out$metadata[[1L]] %||% list()
    } else {
      list()
    }
    row_meta <- utils::modifyList(
      program_trace_event_metadata(trace_events),
      row_meta
    )
    row_usage <- optimizer_forward_usage(row_teacher, run_out)
    row_usage$metric_calls <- if (is.null(metric)) 0L else 1L

    # Evaluate metric if supplied
    keep <- TRUE
    score_val <- NA_real_
    if (!is.null(metric)) {
      metric_res <- tryCatch(
        {
          prog_trace <- new_program_trace(
            events = trace_events,
            metadata = row_meta,
            row_id = row_idx,
            epoch = 1L
          )
          normalize_metric_result(
            invoke_metric(metric, prediction, row_df, prog_trace)
          )
        },
        error = function(e) e
      )
      if (inherits(metric_res, "condition")) {
        record_optimizer_usage(
          budget,
          row_usage,
          stage = "bootstrap_finetune_trace",
          unit_id = unit_id,
          work_unit = "bootstrap_finetune_row",
          max_started = 1L
        )
        record_optimizer_outcome(
          budget,
          success = FALSE,
          stage = "bootstrap_finetune_trace",
          condition = metric_res
        )
        optimizer_budget_complete_unit(budget, unit_id)
        next
      }
      score_val <- metric_res$score
      keep <- if (is.na(score_val)) {
        FALSE
      } else if (!is.null(threshold)) {
        score_val >= threshold
      } else {
        score_val > 0
      }
    }

    record_optimizer_usage(
      budget,
      row_usage,
      stage = "bootstrap_finetune_trace",
      unit_id = unit_id,
      work_unit = "bootstrap_finetune_row",
      max_started = 1L
    )
    record_optimizer_outcome(
      budget,
      success = TRUE,
      stage = "bootstrap_finetune_trace"
    )
    optimizer_budget_complete_unit(budget, unit_id)

    if (!isTRUE(keep)) {
      next
    }
    n_kept <- n_kept + 1L
    if (!is.na(score_val)) {
      kept_scores <- c(kept_scores, score_val)
    }

    for (path in target_paths) {
      traces <- captured[[path]] %||% list()
      if (length(traces) == 0L && is_single_root) {
        traces <- list(list(inputs = example_inputs, output = prediction))
      }
      student_target <- graph_target_module(program, path)
      for (tr in traces) {
        rec <- finetune_format_chat_record(
          predictor = student_target,
          inputs = tr$inputs,
          output = tr$output,
          strip_demos = teleprompter@strip_demos,
          path = path,
          raw_output = tr$raw_output %||% NULL
        )
        records_by_path[[path]][[length(records_by_path[[path]]) + 1L]] <- rec
      }
    }
  }

  all_records <- unlist(records_by_path, recursive = FALSE, use.names = FALSE)
  if (length(all_records) == 0L) {
    cli::cli_warn(
      "BootstrapFinetune collected zero qualifying training examples; returning unmodified student copy"
    )
    student <- copy_module(program)
    budget_summary <- optimizer_budget_summary(budget)
    record_optimization_result(
      student,
      optimizer = "BootstrapFinetune",
      status = if (optimizer_budget_stopped(budget)) "partial" else "completed",
      best_score = if (length(kept_scores) > 0L) {
        mean(kept_scores)
      } else {
        NA_real_
      },
      best_params = list(
        backend = backend$name,
        multitask = teleprompter@multitask,
        n_examples = 0L
      ),
      trials = tibble::tibble(),
      budget = budget_summary,
      stop_reason = optimization_stop_reason(budget_summary) %||%
        "no_training_data",
      extensions = list(
        backend = backend$name,
        multitask = teleprompter@multitask,
        target_paths = target_paths,
        n_traces_collected = n_collected,
        n_traces_kept = n_kept,
        jobs = list(),
        fine_tuned_models = character()
      )
    )
    return(student)
  }

  template_chat <- .student_llm %||% .llm %||% program$chat
  target_model <- teleprompter@target_model %||%
    if (!is.null(template_chat)) {
      tryCatch(template_chat$get_model(), error = function(e) NULL)
    } else {
      NULL
    }

  submit_and_poll <- function(dataset, job_name, paths) {
    if (length(dataset) > 1L) {
      dataset <- dataset[sample.int(length(dataset))]
    }
    job <- backend$start(
      dataset = dataset,
      target_model = target_model,
      train_kwargs = teleprompter@train_kwargs,
      metadata = list(
        job_name = job_name,
        target_paths = paths,
        multitask = teleprompter@multitask
      )
    )
    if (!inherits(job, "dsprrr_finetune_job")) {
      job <- new_finetune_job(
        id = job$id %||% job_name,
        backend = backend$name,
        status = job$status %||% "succeeded",
        target_model = job$target_model %||% target_model,
        fine_tuned_model = job$fine_tuned_model %||% NULL,
        n_examples = job$n_examples %||% length(dataset),
        dataset_path = job$dataset_path %||% NULL,
        metrics = job$metrics %||% list(),
        error = job$error %||% NULL
      )
    }
    job <- backend$poll(job)
    if (!identical(job$status, "succeeded")) {
      cli::cli_abort(
        c(
          "Fine-tuning job {.val {job$id}} did not succeed (status: {.val {job$status}})",
          if (!is.null(job$error)) c("x" = "{job$error}")
        ),
        class = "dsprrr_finetune_job_failed"
      )
    }
    job
  }

  student <- copy_module(program)
  jobs <- list()
  fine_tuned_models <- character()

  if (isTRUE(teleprompter@multitask)) {
    job <- submit_and_poll(all_records, "multitask", target_paths)
    jobs[["multitask"]] <- job
    if (!is.null(job$fine_tuned_model)) {
      fine_tuned_models[["multitask"]] <- job$fine_tuned_model
    }
    ft_chat <- backend$as_chat(job, template_chat = template_chat)
    for (path in target_paths) {
      target_mod <- graph_target_module(student, path)
      if (!is.null(ft_chat)) {
        if (isTRUE(teleprompter@strip_demos)) {
          target_mod$demos <- list()
        }
        target_mod$chat <- ft_chat
      }
    }
  } else {
    for (path in target_paths) {
      path_records <- records_by_path[[path]]
      if (length(path_records) == 0L) {
        next
      }
      job <- submit_and_poll(path_records, path, path)
      jobs[[path]] <- job
      if (!is.null(job$fine_tuned_model)) {
        fine_tuned_models[[path]] <- job$fine_tuned_model
      }
      ft_chat <- backend$as_chat(job, template_chat = template_chat)
      target_mod <- graph_target_module(student, path)
      if (!is.null(ft_chat)) {
        if (isTRUE(teleprompter@strip_demos)) {
          target_mod$demos <- list()
        }
        target_mod$chat <- ft_chat
      }
    }
  }

  if (!is_single_root) {
    module_graph_refresh_all(student)
  }

  budget_summary <- optimizer_budget_summary(budget)
  job_summaries <- lapply(jobs, finetune_job_summary)
  trials <- tibble::tibble(
    trial_id = seq_along(job_summaries),
    job_id = vapply(job_summaries, `[[`, character(1), "id"),
    target = names(job_summaries),
    status = vapply(job_summaries, `[[`, character(1), "status"),
    n_examples = vapply(job_summaries, `[[`, integer(1), "n_examples"),
    fine_tuned_model = vapply(
      job_summaries,
      `[[`,
      character(1),
      "fine_tuned_model"
    )
  )

  record_optimization_result(
    student,
    optimizer = "BootstrapFinetune",
    status = if (optimizer_budget_stopped(budget)) "partial" else "completed",
    best_score = if (length(kept_scores) > 0L) mean(kept_scores) else NA_real_,
    best_trial = if (nrow(trials) > 0L) 1L else NULL,
    best_params = list(
      backend = backend$name,
      multitask = teleprompter@multitask,
      n_examples = length(all_records),
      n_jobs = length(jobs)
    ),
    trials = trials,
    lineage = list(
      target_paths = target_paths,
      fine_tuned_models = fine_tuned_models
    ),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = list(
      backend = backend$name,
      multitask = teleprompter@multitask,
      strip_demos = teleprompter@strip_demos,
      target_model = target_model,
      target_paths = target_paths,
      n_traces_collected = n_collected,
      n_traces_kept = n_kept,
      jobs = job_summaries,
      fine_tuned_models = fine_tuned_models
    )
  )

  student
}

# Print a BootstrapFinetune object through its S7 method.
print_bootstrap_finetune <- function(x, ...) {
  cli::cli_h3("BootstrapFinetune Teleprompter")
  cli::cli_text(
    "{.field backend}: {if (is.null(x@backend)) 'jsonl (default)' else x@backend$name}"
  )
  cli::cli_text(
    "{.field target_model}: {x@target_model %||% '(inferred from Chat)'}"
  )
  cli::cli_text("{.field multitask}: {x@multitask}")
  cli::cli_text("{.field strip_demos}: {x@strip_demos}")
  if (!is.null(x@metric_threshold)) {
    cli::cli_text("{.field metric_threshold}: {x@metric_threshold}")
  }
  if (!is.null(x@seed)) {
    cli::cli_text("{.field seed}: {x@seed}")
  }
  invisible(x)
}
