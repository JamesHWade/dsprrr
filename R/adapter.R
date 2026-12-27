# Adapter abstraction (ChatAdapter + JSONAdapter with fallback) ------------

#' Base Adapter class for prompt formatting and output parsing
#'
#' @description
#' Adapters decouple a [signature()] and [module()] from how prompts are
#' rendered for a language model and how responses are parsed back into typed R
#' values (analogous to DSPy's `Adapter` layer).
#'
#' Adapter demonstrations show the input and final answer. Intermediate
#' tool trajectories are included only by the native prompt formatter.
#'
#' Custom subclasses of Adapter must implement both [adapter_format()] and
#' [adapter_parse()]. Formatting returns one prompt string and accepts
#' `template_prompt` through `...`. When `include_instructions = FALSE` is
#' supplied through `...`, the instructions are already in the system
#' message. Omit them from the user prompt. Parsing returns a typed prediction.
#' The base class alone cannot execute a request.
#'
#' Built-in adapters:
#' - [JSONAdapter()]: prefers `ellmer`'s native structured outputs
#'   (`chat_structured()`), with automatic fallback to text JSON extraction and
#'   repair on failure.
#' - [ChatAdapter()]: formats inputs, demonstrations, and outputs with
#'   DSPy-style `[[ ## field ## ]]` section markers over plain `chat()`,
#'   falling back to [JSONAdapter()] if parsing fails.
#'
#' Activate an adapter on a module via `config = list(adapter = ChatAdapter())`
#' or scope one across calls with [with_adapter()] / [local_adapter()]. When no
#' adapter is configured, `dsprrr` uses its direct `chat_structured()` path
#' unchanged.
#'
#' @param use_native_function_calling Logical; whether tool-calling modules
#'   such as [react()] should use `ellmer`'s native tool-calling API (`TRUE`,
#'   default) or fall back to a text-based ReAct tool loop (`FALSE`).
#' @param fallback Logical; whether parse or structured-output failures should
#'   automatically fall back to a secondary parsing strategy (default `TRUE`).
#'
#' @return An S7 `Adapter` object.
#' @export
#' @family adapters
#' @examples
#' ChatAdapter()
#' JSONAdapter()
Adapter <- S7::new_class(
  "Adapter",
  properties = list(
    use_native_function_calling = S7::new_property(
      S7::class_logical,
      default = TRUE,
      validator = function(value) {
        if (!rlang::is_bool(value)) {
          return("use_native_function_calling must be TRUE or FALSE")
        }
        NULL
      }
    ),
    fallback = S7::new_property(
      S7::class_logical,
      default = TRUE,
      validator = function(value) {
        if (!rlang::is_bool(value)) {
          return("fallback must be TRUE or FALSE")
        }
        NULL
      }
    )
  )
)

#' JSON adapter with native structured outputs and JSON-repair fallback
#'
#' @description
#' `JSONAdapter()` uses `ellmer`'s native structured output mode
#' (`chat_structured()`) when `use_native_structured_output = TRUE`. If the
#' provider call fails or `use_native_structured_output = FALSE`, it prompts
#' the model to emit JSON matching the signature's output schema and parses the
#' response with optional JSON repair (stripping code fences, extracting the
#' outermost JSON object, and removing trailing commas).
#'
#' @inheritParams Adapter
#' @param use_native_structured_output Logical; try `chat_structured()` first
#'   before falling back to text JSON prompting (default `TRUE`).
#' @param repair_json Logical; attempt lightweight repair on slightly malformed
#'   JSON text (code fences, prose wrappers, trailing commas) (default `TRUE`).
#'
#' @return An S7 `JSONAdapter` object.
#' @export
#' @family adapters
#' @examples
#' adapter <- JSONAdapter()
#' sig <- signature("question -> answer: string, confidence: number")
#' adapter_format(adapter, sig, list(question = "What is 2 + 2?"))
#' adapter_parse(adapter, '{"answer": "4", "confidence": 0.99}', sig@output_type)
JSONAdapter <- S7::new_class(
  "JSONAdapter",
  parent = Adapter,
  properties = list(
    use_native_structured_output = S7::new_property(
      S7::class_logical,
      default = TRUE,
      validator = function(value) {
        if (!rlang::is_bool(value)) {
          return("use_native_structured_output must be TRUE or FALSE")
        }
        NULL
      }
    ),
    repair_json = S7::new_property(
      S7::class_logical,
      default = TRUE,
      validator = function(value) {
        if (!rlang::is_bool(value)) {
          return("repair_json must be TRUE or FALSE")
        }
        NULL
      }
    )
  )
)

#' Chat adapter with DSPy `[[ ## field ## ]]` markers and JSON fallback
#'
#' @description
#' `ChatAdapter()` renders signature inputs, demonstrations, and output schemas
#' using DSPy-style `[[ ## field_name ## ]]` markers and parses the model's
#' plain-text response back into typed fields. When `fallback = TRUE` (the
#' default), parse failures automatically retry with `fallback_adapter`
#' (defaulting to [JSONAdapter()]).
#'
#' @inheritParams Adapter
#' @param fallback_adapter Optional `Adapter` used when `ChatAdapter` fails to
#'   parse the model output and `fallback = TRUE`. Defaults to `NULL`, which
#'   uses `JSONAdapter()`.
#'
#' @return An S7 `ChatAdapter` object.
#' @export
#' @family adapters
#' @examples
#' adapter <- ChatAdapter()
#' sig <- signature("question -> answer: string")
#' adapter_format(adapter, sig, list(question = "What is 2 + 2?"))
#' adapter_parse(
#'   adapter,
#'   "[[ ## answer ## ]]\n4\n\n[[ ## completed ## ]]",
#'   sig@output_type
#' )
ChatAdapter <- S7::new_class(
  "ChatAdapter",
  parent = Adapter,
  properties = list(
    fallback_adapter = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (!is.null(value) && !S7::S7_inherits(value, Adapter)) {
          return("fallback_adapter must be an Adapter object or NULL")
        }
        NULL
      }
    )
  )
)

print_adapter <- function(x, ...) {
  cli::cli_h3("{class(x)[1]}")
  cli::cli_bullets(c(
    "*" = "Native function calling: {x@use_native_function_calling}",
    "*" = "Fallback enabled: {x@fallback}"
  ))
  if (S7::S7_inherits(x, JSONAdapter)) {
    cli::cli_bullets(c(
      "*" = "Native structured output: {x@use_native_structured_output}",
      "*" = "JSON repair: {x@repair_json}"
    ))
  }
  invisible(x)
}

#' Format a prompt using an Adapter
#'
#' @param adapter An [Adapter()] object (such as [ChatAdapter()] or
#'   [JSONAdapter()]).
#' @param signature A [signature()] object.
#' @param inputs Named list of input values.
#' @param demos Optional list of demonstration examples.
#' @param ... Additional arguments passed to adapter methods.
#'
#' @return A character string prompt formatted by `adapter`.
#' @export
#' @family adapters
adapter_format <- S7::new_generic(
  "adapter_format",
  "adapter",
  function(adapter, signature, inputs, demos = list(), ...) {
    S7::S7_dispatch()
  }
)

#' Parse model output using an Adapter
#'
#' @param adapter An [Adapter()] object (such as [ChatAdapter()] or
#'   [JSONAdapter()]).
#' @param response Character string (or already-structured value) returned by
#'   the model.
#' @param output_type An `ellmer` output type object (such as
#'   `signature@output_type`).
#' @param ... Additional arguments passed to adapter methods.
#'
#' @return Parsed and type-coerced R output matching `output_type`.
#' @export
#' @family adapters
adapter_parse <- S7::new_generic(
  "adapter_parse",
  "adapter",
  function(adapter, response, output_type, ...) {
    S7::S7_dispatch()
  }
)

# Output schema inspection helpers ----------------------------------------

#' Return named output field specs for an ellmer output type
#' @noRd
adapter_output_specs <- function(output_type) {
  if (inherits(output_type, "ellmer::TypeObject")) {
    return(ellmer_object_fields(output_type, character())$properties)
  }
  list(output = output_type)
}

adapter_describe_field <- function(spec, label = adapter_type_label(spec)) {
  desc <- spec@description
  if (rlang::is_string(desc) && nzchar(desc)) {
    paste0(label, ": ", desc)
  } else {
    label
  }
}

#' Describe an ellmer type concisely for adapter prompts
#' @noRd
adapter_type_label <- function(type_spec) {
  if (inherits(type_spec, "ellmer::TypeBasic")) {
    return(type_spec@type)
  }
  if (inherits(type_spec, "ellmer::TypeEnum")) {
    return(paste0(
      "one of: ",
      paste(sprintf('"%s"', type_spec@values), collapse = ", ")
    ))
  }
  if (inherits(type_spec, "ellmer::TypeArray")) {
    return(paste0("JSON array of ", adapter_describe_field(type_spec@items)))
  }
  if (inherits(type_spec, "ellmer::TypeObject")) {
    props <- adapter_output_specs(type_spec)
    if (!length(props) && isTRUE(type_spec@additional_properties)) {
      return("JSON object with arbitrary keys")
    }
    fields <- vapply(
      names(props),
      function(nm) {
        paste0('"', nm, '": <', adapter_describe_field(props[[nm]]), ">")
      },
      character(1)
    )
    return(paste0("JSON object {", paste(fields, collapse = ", "), "}"))
  }
  "value"
}

#' Convert an adapter-parsed value into the signature output contract
#' @noRd
adapter_coerce_value <- function(value, spec, path) {
  coerce_ellmer_value(
    value,
    spec,
    path,
    abort = function(path, expected, value) {
      cli::cli_abort(
        "Adapter output field {.field {path}} must be {expected}.",
        class = "dsprrr_adapter_parse_error"
      )
    }
  )
}

adapter_coerce_output <- function(parsed, output_type) {
  is_object <- inherits(output_type, "ellmer::TypeObject")
  specs <- adapter_output_specs(output_type)
  field_names <- names(specs)

  if (!is_object) {
    val <- if (
      is.list(parsed) &&
        !is.null(names(parsed)) &&
        length(parsed) == 1L &&
        names(parsed)[[1L]] %in% c("output", "answer", "result")
    ) {
      parsed[[1L]]
    } else {
      parsed
    }
    return(tryCatch(
      adapter_coerce_value(val, output_type, path = "output"),
      error = function(e) {
        cli::cli_abort(
          c(
            "Adapter could not coerce output to expected type",
            "x" = conditionMessage(e)
          ),
          class = "dsprrr_adapter_parse_error",
          parent = e
        )
      }
    ))
  }

  if (!is.list(parsed) || is.null(names(parsed))) {
    cli::cli_abort(
      "Adapter expected a named list of output fields: {.field {field_names}}",
      class = "dsprrr_adapter_parse_error"
    )
  }

  required_fields <- field_names[vapply(
    specs,
    function(spec) tryCatch(isTRUE(spec@required), error = function(e) TRUE),
    logical(1)
  )]
  missing <- setdiff(required_fields, names(parsed))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Adapter output is missing required fields",
        "x" = "Missing: {.field {missing}}",
        "i" = "Expected: {.field {field_names}}"
      ),
      class = "dsprrr_adapter_parse_error"
    )
  }

  present <- intersect(field_names, names(parsed))
  result <- if (isTRUE(output_type@additional_properties)) {
    ignored <- setdiff(names(output_type@properties), field_names)
    as.list(parsed)[!names(parsed) %in% ignored]
  } else {
    as.list(parsed)[present]
  }
  for (field in present) {
    value <- tryCatch(
      adapter_coerce_value(parsed[[field]], specs[[field]], path = field),
      error = function(e) {
        cli::cli_abort(
          c(
            "Adapter could not coerce field {.field {field}}",
            "x" = conditionMessage(e)
          ),
          class = "dsprrr_adapter_parse_error",
          parent = e
        )
      }
    )
    # A supplied optional null is distinct from an omitted field.
    result[field] <- list(value)
  }
  result
}

# A schema without visible fields needs one JSON object, including for demos.
adapter_format_whole_object <- function(value, output_type) {
  if (is.list(value) && !length(value)) {
    return("{}")
  }
  value <- adapter_coerce_output(value, output_type)
  as.character(jsonlite::toJSON(
    adapter_json_value(value, output_type),
    auto_unbox = TRUE,
    null = "null"
  ))
}

#' Extract one row of a data frame as a named list, unwrapping list-columns
#' @noRd
adapter_data_frame_row <- function(df, i) {
  col_names <- names(df)
  stats::setNames(
    lapply(col_names, function(col) {
      column <- df[[col]]
      if (is.data.frame(column)) {
        adapter_data_frame_row(column, i)
      } else {
        column[[i]]
      }
    }),
    col_names
  )
}

#' Preserve schema-declared array shapes before JSON serialization with auto_unbox = TRUE
#' @noRd
adapter_json_value <- function(value, type_spec) {
  if (is.null(value) || is.null(type_spec)) {
    return(value)
  }
  if (inherits(type_spec, "ellmer::TypeArray")) {
    item_spec <- tryCatch(type_spec@items, error = function(e) NULL)
    items <- if (is.list(value) && !is.data.frame(value)) {
      unname(value)
    } else if (is.data.frame(value)) {
      lapply(seq_len(nrow(value)), function(i) {
        adapter_data_frame_row(value, i)
      })
    } else {
      as.list(unname(value))
    }
    prepared <- lapply(
      items,
      adapter_json_value,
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
      out[nm] <- list(adapter_json_value(out[[nm]], props[[nm]]))
    }
    return(out)
  }
  value
}

#' Format a single ChatAdapter field value while preserving array/object JSON shapes
#' @noRd
adapter_format_field <- function(value, type_spec) {
  if (
    inherits(type_spec, "ellmer::TypeArray") ||
      inherits(type_spec, "ellmer::TypeObject")
  ) {
    prepared <- adapter_json_value(value, type_spec)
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
adapter_format_answer <- function(output, output_type) {
  output_specs <- adapter_output_specs(output_type)
  output_names <- names(output_specs)
  if (!length(output_specs)) {
    return(paste(
      "[[ ## answer ## ]]",
      adapter_format_whole_object(output, output_type),
      "[[ ## completed ## ]]",
      sep = "\n"
    ))
  }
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
      adapter_format_field(val, output_specs[[1L]])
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
        adapter_format_field(
          out_list[[name]],
          output_specs[[name]]
        )
      )
    }
  }
  paste(c(lines, "[[ ## completed ## ]]"), collapse = "\n")
}

# ChatAdapter format & parse ----------------------------------------------

#' Format a value for a ChatAdapter marker block
#' @noRd
chat_adapter_format_value <- function(value) {
  if (is.null(value)) {
    return("null")
  }
  if (is.list(value) || (is.atomic(value) && length(value) > 1L)) {
    return(as.character(jsonlite::toJSON(
      value,
      auto_unbox = TRUE,
      null = "null",
      pretty = FALSE
    )))
  }
  if (is.logical(value)) {
    return(if (isTRUE(value)) "true" else "false")
  }
  as.character(value)
}

#' Parse a single raw section string for a ChatAdapter field
#' @noRd
chat_adapter_parse_field <- function(raw_text, type_spec, field_name) {
  trimmed <- trimws(raw_text)
  if (identical(trimmed, "null") && isFALSE(type_spec@required)) {
    return(NULL)
  }
  if (inherits(type_spec, "ellmer::TypeBasic")) {
    if (identical(type_spec@type, "string")) {
      return(trimmed)
    }
    if (identical(type_spec@type, "boolean")) {
      return(trimmed)
    }
    if (type_spec@type %in% c("number", "integer")) {
      return(trimmed)
    }
  }
  if (inherits(type_spec, "ellmer::TypeEnum")) {
    # Strip optional surrounding quotes
    unquoted <- gsub('^"(.*)"$', "\\1", trimmed)
    unquoted <- gsub("^'(.*)'$", "\\1", unquoted)
    return(unquoted)
  }
  if (
    inherits(type_spec, "ellmer::TypeArray") ||
      inherits(type_spec, "ellmer::TypeObject")
  ) {
    parsed <- tryCatch(
      adapter_parse_json_text(trimmed, repair = TRUE),
      error = function(e) {
        cli::cli_abort(
          c(
            "Could not parse JSON for ChatAdapter field {.field {field_name}}",
            "x" = conditionMessage(e)
          ),
          class = "dsprrr_adapter_parse_error",
          parent = e
        )
      }
    )
    return(parsed)
  }
  trimmed
}

S7::method(adapter_format, ChatAdapter) <- function(
  adapter,
  signature,
  inputs,
  demos = list(),
  ...
) {
  if (!S7::S7_inherits(signature, Signature)) {
    cli::cli_abort("{.arg signature} must be a Signature object")
  }

  output_specs <- adapter_output_specs(signature@output_type)
  whole_object <- !length(output_specs)
  if (whole_object) {
    output_specs <- list(answer = signature@output_type)
  }
  output_names <- names(output_specs)

  parts <- character()

  # Field descriptions & format instructions
  input_desc <- vapply(
    signature@inputs,
    function(spec) {
      desc <- spec$description %||% ""
      if (nzchar(desc)) {
        paste0("- `", spec$name, "`: ", desc)
      } else {
        paste0("- `", spec$name, "`")
      }
    },
    character(1)
  )
  output_desc <- vapply(
    output_names,
    function(name) {
      spec <- output_specs[[name]]
      type_lbl <- adapter_type_label(spec)
      adapter_describe_field(spec, paste0("- `", name, "` (", type_lbl, ")"))
    },
    character(1)
  )

  dots <- list(...)
  format_lines <- c(
    if (
      !identical(dots$include_instructions, FALSE) &&
        nzchar(signature@instructions)
    ) {
      c(signature@instructions, "")
    },
    if (length(input_desc) > 0L) c("Your input fields are:", input_desc, ""),
    "Your output fields are:",
    output_desc,
    "",
    "All interactions will be structured in the following format, with the appropriate values filled in:",
    vapply(
      output_names,
      function(name) paste0("[[ ## ", name, " ## ]]\n{", name, "}"),
      character(1)
    ),
    "[[ ## completed ## ]]"
  )
  parts <- c(parts, paste(format_lines, collapse = "\n"))

  # Format demonstrations
  if (length(demos) > 0L) {
    demo_blocks <- vapply(
      demos,
      function(demo) {
        block <- character()
        if (is.list(demo$inputs)) {
          for (name in names(demo$inputs)) {
            block <- c(
              block,
              paste0("[[ ## ", name, " ## ]]"),
              chat_adapter_format_value(demo$inputs[[name]])
            )
          }
        }
        block <- c(
          block,
          if (!is.null(demo$output)) {
            adapter_format_answer(demo$output, signature@output_type)
          } else {
            "[[ ## completed ## ]]"
          }
        )
        paste(block, collapse = "\n")
      },
      character(1)
    )
    parts <- c(
      parts,
      paste(c("Examples:", "", demo_blocks), collapse = "\n\n")
    )
  }

  # Format current inputs (or rendered module template when provided)
  template_prompt <- dots$template_prompt %||% NULL
  has_template <- is.character(template_prompt) &&
    length(template_prompt) == 1L &&
    !is.na(template_prompt) &&
    nzchar(template_prompt)

  input_lines <- character()
  if (has_template) {
    input_lines <- c(input_lines, template_prompt)
  } else {
    for (name in names(inputs)) {
      input_lines <- c(
        input_lines,
        paste0("[[ ## ", name, " ## ]]"),
        format_prompt_value(inputs[[name]])
      )
    }
  }
  input_lines <- c(
    input_lines,
    paste0(
      "Respond with the corresponding output fields, starting with `[[ ## ",
      output_names[[1L]],
      " ## ]]`, and ending with `[[ ## completed ## ]]`."
    )
  )
  parts <- c(parts, paste(input_lines, collapse = "\n"))

  paste(parts, collapse = "\n\n")
}

S7::method(adapter_parse, ChatAdapter) <- function(
  adapter,
  response,
  output_type,
  ...
) {
  if (!is.character(response) || length(response) != 1L || is.na(response)) {
    cli::cli_abort(
      "ChatAdapter requires a single character response string",
      class = "dsprrr_adapter_parse_error"
    )
  }

  output_specs <- adapter_output_specs(output_type)
  whole_object <- !length(output_specs)
  output_names <- if (whole_object) "answer" else names(output_specs)

  pattern <- "\\[\\[\\s*##\\s*([\\p{L}\\p{M}\\p{N}_.-]+)\\s*##\\s*\\]\\]"
  matches <- gregexpr(pattern, response, perl = TRUE)[[1L]]
  if (length(matches) == 1L && matches[[1L]] == -1L) {
    cli::cli_abort(
      c(
        "ChatAdapter found no `[[ ## field ## ]]` markers in response",
        "i" = "Expected markers for: {.field {output_names}}"
      ),
      class = "dsprrr_adapter_parse_error"
    )
  }

  match_lengths <- attr(matches, "match.length")
  key_start <- attr(matches, "capture.start")[, 1L]
  field_keys <- substring(
    response,
    key_start,
    key_start + attr(matches, "capture.length")[, 1L] - 1L
  )

  sections <- list()
  for (i in seq_along(matches)) {
    key <- field_keys[[i]]
    start_pos <- matches[[i]] + match_lengths[[i]]
    end_pos <- if (i < length(matches)) {
      matches[[i + 1L]] - 1L
    } else {
      nchar(response)
    }
    raw_val <- if (end_pos >= start_pos) {
      substr(response, start_pos, end_pos)
    } else {
      ""
    }
    is_end_marker <- identical(tolower(key), "completed") &&
      (!(key %in% output_names) ||
        (i == length(matches) &&
          (!nzchar(trimws(raw_val)) || key %in% names(sections))))
    if (is_end_marker) {
      next
    }
    sections[[key]] <- raw_val
  }

  if (whole_object) {
    if (is.null(sections[["answer"]])) {
      cli::cli_abort(
        "ChatAdapter expected a JSON object in the `[[ ## answer ## ]]` section",
        class = "dsprrr_adapter_parse_error"
      )
    }
    parsed <- chat_adapter_parse_field(
      sections[["answer"]],
      output_type,
      "answer"
    )
    return(adapter_coerce_output(parsed, output_type))
  }

  # For single non-object outputs, allow matching either the field name or
  # any single extracted section if only one field was expected
  if (
    !inherits(output_type, "ellmer::TypeObject") &&
      !"output" %in% names(sections) &&
      length(sections) == 1L
  ) {
    sections[["output"]] <- sections[[1L]]
  }

  parsed <- list()
  for (name in intersect(output_names, names(sections))) {
    value <- chat_adapter_parse_field(
      sections[[name]],
      output_specs[[name]],
      field_name = name
    )
    parsed[name] <- list(value)
  }

  adapter_coerce_output(parsed, output_type)
}

# JSONAdapter format & parse ----------------------------------------------

#' Remove trailing commas outside JSON string literals
#' @noRd
adapter_strip_trailing_json_commas <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  if (n == 0L) {
    return(text)
  }
  keep <- rep(TRUE, n)
  in_string <- FALSE
  escaped <- FALSE
  for (i in seq_len(n)) {
    ch <- chars[[i]]
    if (in_string) {
      if (escaped) {
        escaped <- FALSE
      } else if (identical(ch, "\\")) {
        escaped <- TRUE
      } else if (identical(ch, "\"")) {
        in_string <- FALSE
      }
      next
    }
    if (identical(ch, "\"")) {
      in_string <- TRUE
      next
    }
    if (identical(ch, ",")) {
      j <- i + 1L
      while (j <= n && chars[[j]] %in% c(" ", "\t", "\r", "\n")) {
        j <- j + 1L
      }
      if (j <= n && chars[[j]] %in% c("}", "]")) {
        keep[[i]] <- FALSE
      }
    }
  }
  paste0(chars[keep], collapse = "")
}

#' Extract and optionally repair JSON text from an LLM response
#' @noRd
adapter_repair_json_text <- function(text) {
  cleaned <- trimws(text)

  # Strip markdown code fences ```json ... ``` or ``` ... ```
  fence_match <- regexpr(
    "```(?:json|JSON)?\\s*\\n([\\s\\S]*?)\\n?```",
    cleaned,
    perl = TRUE
  )
  if (fence_match[[1L]] != -1L) {
    block <- regmatches(cleaned, fence_match)
    cleaned <- sub("^```(?:json|JSON)?\\s*\\n?", "", block, perl = TRUE)
    cleaned <- sub("\\n?```$", "", cleaned, perl = TRUE)
    cleaned <- trimws(cleaned)
  }

  # If prose wraps a JSON object or array, extract the outermost container
  if (!grepl("^\\s*[\\{\\[]", cleaned)) {
    obj_start <- regexpr("\\{", cleaned)
    arr_start <- regexpr("\\[", cleaned)
    starts <- c(obj_start[[1L]], arr_start[[1L]])
    starts <- starts[starts > 0L]
    if (length(starts) > 0L) {
      first_pos <- min(starts)
      open_char <- substr(cleaned, first_pos, first_pos)
      close_char <- if (identical(open_char, "{")) "}" else "]"
      # Find last matching closing delimiter
      chars <- strsplit(cleaned, "", fixed = TRUE)[[1L]]
      close_positions <- which(chars == close_char)
      if (length(close_positions) > 0L) {
        last_pos <- max(close_positions)
        if (last_pos >= first_pos) {
          cleaned <- substr(cleaned, first_pos, last_pos)
        }
      }
    }
  }

  # Remove trailing commas before closing } or ] without mutating string values
  cleaned <- adapter_strip_trailing_json_commas(cleaned)
  trimws(cleaned)
}

#' Parse JSON text with optional lightweight repair
#' @noRd
adapter_parse_json_text <- function(text, repair = TRUE) {
  if (!is.character(text) || length(text) != 1L || is.na(text)) {
    cli::cli_abort(
      "JSONAdapter requires a single character response string",
      class = "dsprrr_adapter_parse_error"
    )
  }

  first_try <- tryCatch(
    jsonlite::fromJSON(text, simplifyVector = FALSE),
    error = function(e) e
  )
  if (!inherits(first_try, "error")) {
    return(first_try)
  }

  if (!isTRUE(repair)) {
    cli::cli_abort(
      c(
        "JSONAdapter failed to parse JSON response",
        "x" = conditionMessage(first_try)
      ),
      class = "dsprrr_adapter_parse_error",
      parent = first_try
    )
  }

  repaired <- adapter_repair_json_text(text)
  tryCatch(
    jsonlite::fromJSON(repaired, simplifyVector = FALSE),
    error = function(e) {
      cli::cli_abort(
        c(
          "JSONAdapter failed to parse JSON response even after repair",
          "x" = conditionMessage(e)
        ),
        class = "dsprrr_adapter_parse_error",
        parent = e
      )
    }
  )
}

S7::method(adapter_format, JSONAdapter) <- function(
  adapter,
  signature,
  inputs,
  demos = list(),
  ...
) {
  if (!S7::S7_inherits(signature, Signature)) {
    cli::cli_abort("{.arg signature} must be a Signature object")
  }

  output_specs <- adapter_output_specs(signature@output_type)
  output_names <- names(output_specs)

  parts <- character()
  dots <- list(...)
  if (
    !identical(dots$include_instructions, FALSE) &&
      nzchar(signature@instructions)
  ) {
    parts <- c(parts, signature@instructions)
  }

  schema_lines <- vapply(
    output_names,
    function(name) {
      paste0(
        '  "',
        name,
        '": <',
        adapter_describe_field(output_specs[[name]]),
        ">"
      )
    },
    character(1)
  )
  schema <- if (!length(output_specs)) {
    paste("Respond with a valid", adapter_describe_field(signature@output_type))
  } else {
    paste(
      c(
        "Respond with a valid JSON object containing these fields:",
        "{",
        paste(schema_lines, collapse = ",\n"),
        "}"
      ),
      collapse = "\n"
    )
  }
  parts <- c(parts, schema)

  if (length(demos) > 0L) {
    demo_lines <- character()
    for (i in seq_along(demos)) {
      demo <- demos[[i]]
      demo_lines <- c(demo_lines, paste0("Example ", i, ":"))
      if (is.list(demo$inputs)) {
        for (name in names(demo$inputs)) {
          demo_lines <- c(
            demo_lines,
            paste0(name, ": ", format_prompt_value(demo$inputs[[name]]))
          )
        }
      }
      out <- demo$output
      if (!is.null(out)) {
        demo_json <- if (!length(output_specs)) {
          adapter_format_whole_object(out, signature@output_type)
        } else {
          out_obj <- if (is.list(out) && !is.null(names(out))) {
            out
          } else {
            stats::setNames(list(out), output_names[[1L]])
          }
          for (name in intersect(names(out_obj), output_names)) {
            out_obj[name] <- list(adapter_json_value(
              out_obj[[name]],
              output_specs[[name]]
            ))
          }
          if (inherits(signature@output_type, "ellmer::TypeObject")) {
            ignored <- setdiff(
              names(signature@output_type@properties),
              output_names
            )
            out_obj <- out_obj[!names(out_obj) %in% ignored]
          }
          as.character(jsonlite::toJSON(
            out_obj,
            auto_unbox = TRUE,
            null = "null"
          ))
        }
        demo_lines <- c(demo_lines, paste0("JSON: ", demo_json))
      }
      demo_lines <- c(demo_lines, "")
    }
    parts <- c(parts, paste(demo_lines, collapse = "\n"))
  }

  template_prompt <- dots$template_prompt %||% NULL
  input_text <- if (
    is.character(template_prompt) &&
      length(template_prompt) == 1L &&
      !is.na(template_prompt) &&
      nzchar(template_prompt)
  ) {
    template_prompt
  } else {
    format_inputs(inputs, signature@inputs)
  }
  parts <- c(parts, input_text, "Return ONLY the JSON object.")

  paste(parts, collapse = "\n\n")
}

S7::method(adapter_parse, JSONAdapter) <- function(
  adapter,
  response,
  output_type,
  ...
) {
  parsed <- if (is.character(response) && length(response) == 1L) {
    adapter_parse_json_text(response, repair = adapter@repair_json)
  } else {
    response
  }
  adapter_coerce_output(parsed, output_type)
}

# Task-local scoping ------------------------------------------------------

#' Scope an Adapter to a block of code or function
#'
#' @description
#' `with_adapter()` evaluates `code` with a task-local [Adapter()] (such as
#' [ChatAdapter()] or [JSONAdapter()]). `local_adapter()` binds the adapter
#' until the calling function exits. `get_adapter()` returns the currently
#' scoped adapter, or `NULL` when none is active.
#'
#' Modules that specify `config = list(adapter = ...)` take precedence over the
#' scoped adapter.
#'
#' @param adapter An [Adapter()] object, or `NULL` to clear the scoped adapter
#'   within the block.
#' @param code Expression to evaluate with the scoped adapter.
#' @param .env Environment whose exit ends the scope for `local_adapter()`.
#'
#' @return `with_adapter()` returns the value of `code`. `local_adapter()`
#'   returns `NULL` invisibly. `get_adapter()` returns the active `Adapter` or
#'   `NULL`.
#' @export
#' @family adapters
#' @examples
#' get_adapter()
#' with_adapter(ChatAdapter(), {
#'   get_adapter()
#' })
with_adapter <- function(adapter, code) {
  validate_adapter(adapter)
  with_dsprrr_context(list(adapter = adapter), code)
}

#' @rdname with_adapter
#' @export
local_adapter <- function(adapter, .env = parent.frame()) {
  validate_adapter(adapter)
  local_dsprrr_context(list(adapter = adapter), .env = .env)
  invisible(NULL)
}

#' @rdname with_adapter
#' @export
get_adapter <- function() {
  if (dsprrr_context_has("adapter")) {
    return(dsprrr_context_get("adapter"))
  }
  NULL
}

validate_adapter <- function(adapter) {
  if (is.null(adapter)) {
    return(invisible(NULL))
  }
  if (!S7::S7_inherits(adapter, Adapter)) {
    cli::cli_abort(
      "{.arg adapter} must be an Adapter object or {.code NULL}",
      class = "dsprrr_adapter_config_error"
    )
  }
  for (generic in list(adapter_format, adapter_parse)) {
    method <- tryCatch(
      S7::method(generic, object = adapter),
      error = function(e) NULL
    )
    if (!is.function(method)) {
      cli::cli_abort(
        "Adapter {.cls {class(adapter)[1L]}} must implement both {.fn adapter_format} and {.fn adapter_parse}.",
        class = "dsprrr_adapter_config_error"
      )
    }
  }
  if (S7::S7_inherits(adapter, ChatAdapter) && adapter@fallback) {
    validate_adapter(adapter@fallback_adapter)
  }
  invisible(adapter)
}

resolve_module_adapter <- function(module = NULL) {
  adapter <- module$config[["adapter"]] %||% get_adapter()
  validate_adapter(adapter)
  adapter
}

# Execution helpers -------------------------------------------------------

#' Build an adapter-formatted multimodal payload when content inputs are present
#' @noRd
adapter_build_payload <- function(prompt_text, inputs = list()) {
  content_inputs <- unname(Filter(is_content_input, inputs))
  if (length(content_inputs) > 0L) {
    c(list(ellmer::ContentText(prompt_text)), content_inputs)
  } else {
    prompt_text
  }
}

#' Invoke plain text chat on an ellmer Chat
#' @noRd
adapter_chat_text <- function(llm, payload) {
  parts <- prompt_parts(payload)
  args <- parts
  chat_formals <- names(formals(llm$chat))
  if ("echo" %in% chat_formals) {
    args$echo <- "none"
  }
  response <- with_sync_provider_span(
    llm,
    "chat",
    payload,
    do.call(llm$chat, args)
  )
  if (is.character(response) && length(response) == 1L) {
    # ellmer_output carries a display class that interferes with JSON
    # repair and cannot be serialized in training records.
    return(as.character(response))
  }
  turn <- tryCatch(llm$last_turn(role = "assistant"), error = function(e) NULL)
  if (!is.null(turn) && inherits(turn, "S7_object")) {
    text <- tryCatch(turn@text, error = function(e) NULL)
    if (is.character(text) && length(text) == 1L) {
      return(text)
    }
  }
  as.character(response)[[1L]]
}

#' Construct an effective Signature matching the request output schema
#' @noRd
adapter_effective_signature <- function(signature, output_type) {
  if (identical(output_type, signature@output_type)) {
    return(signature)
  }
  Signature(
    inputs = signature@inputs,
    output_type = output_type,
    instructions = signature@instructions
  )
}

# A retry can fail without appending a turn. Record the actual request at
# dispatch, independently of the provider's history and the GRPO collector.
adapter_attempt <- function(
  request,
  formatted = NULL,
  inputs = list(),
  replay = FALSE
) {
  state <- request$attempts
  if (!is.null(formatted)) {
    request <- build_prompt_request(
      formatted,
      inputs = inputs,
      system_prompt = request$system_prompt,
      prompt_cache = request$prompt_cache
    )
  }
  if (!is.null(state)) {
    state$prompts <- c(state$prompts, request$full_prompt)
    state$calls <- (state$calls %||% 0L) + as.integer(!replay)
    state$request <- request[c(
      "prompt",
      "full_prompt",
      "payload",
      "user_message"
    )]
  }
  request$payload
}

adapter_completed_request <- function(request) {
  last <- request$attempts$request
  if (length(last)) {
    request[names(last)] <- last
  }
  request
}

adapter_usage <- function(request, usage) {
  if (!is.null(request$attempts)) {
    usage$provider_calls <- max(
      request$attempts$calls %||% 0L,
      usage$provider_calls,
      na.rm = TRUE
    )
  }
  usage
}

# Suppress cached instructions at formatting time. Clearing them on the
# signature would invalidate tasks that have no input fields.
adapter_format_request <- function(
  adapter,
  module,
  inputs,
  request,
  output_type,
  use_template
) {
  sig <- adapter_effective_signature(module$signature, output_type)
  demos <- if (inherits(module, "PredictModule")) {
    module$demos %||% list()
  } else {
    list()
  }
  template <- if (use_template) request$template_prompt
  if (is.null(request$system_prompt)) {
    return(adapter_format_module_prompt(adapter, sig, inputs, demos, template))
  }
  if (identical(request$prompt_cache$prefix, "instructions_and_demos")) {
    demos <- list()
  }
  adapter_format(
    adapter,
    sig,
    inputs,
    demos = demos,
    template_prompt = template,
    include_instructions = FALSE
  )
}

#' Format a prompt for an Adapter while preserving module templates
#' @noRd
adapter_format_module_prompt <- function(
  adapter,
  signature,
  inputs,
  demos = list(),
  template_prompt = NULL
) {
  if (is.null(template_prompt)) {
    adapter_format(adapter, signature, inputs, demos = demos)
  } else {
    adapter_format(
      adapter,
      signature,
      inputs,
      demos = demos,
      template_prompt = template_prompt
    )
  }
}

# A native structured call can leave the original JSON on the Chat even
# when conversion failed. Never use a turn from an earlier request.
adapter_native_response_text <- function(llm, turns_before) {
  turns <- verified_chat_turn_delta(llm, turns_before)
  if (!length(turns)) {
    return(NULL)
  }
  turn <- turns[[length(turns)]]
  if (!inherits(turn, "ellmer::AssistantTurn")) {
    return(NULL)
  }
  for (part in turn@contents) {
    if (inherits(part, "ellmer::ContentJson")) {
      return(part@string)
    }
  }
  if (nzchar(turn@text)) turn@text
}

#' Execute a module request through an active Adapter (sync)
#' @noRd
adapter_call_llm <- function(
  adapter,
  module,
  llm,
  inputs,
  request,
  output_type,
  .cache = NULL,
  rollout_id = NULL,
  .observer = NULL,
  use_template = TRUE
) {
  # Only GRPO needs the sampled exchanges. Capture text before parsing or
  # repair, and keep retries in order on the same predictor invocation.
  collector <- dsprrr_context_get("bootstrap_trace_collector")
  capture <- isTRUE(collector$full_trajectory)
  exchange <- function(payload, text) {
    if (capture) {
      list(list(payload = payload, text = text))
    }
  }

  if (S7::S7_inherits(adapter, ChatAdapter)) {
    formatted <- adapter_format_request(
      adapter,
      module,
      inputs,
      request,
      output_type,
      use_template
    )
    payload <- adapter_attempt(request, formatted, inputs)
    text_response <- adapter_chat_text(llm, payload)
    parsed <- tryCatch(
      adapter_parse(adapter, text_response, output_type),
      dsprrr_adapter_parse_error = function(e) e
    )
    if (!inherits(parsed, "dsprrr_adapter_parse_error")) {
      return(list(
        output = parsed,
        adapter = "ChatAdapter",
        fallback = FALSE,
        exchanges = exchange(payload, text_response),
        prompt = formatted
      ))
    }

    if (!isTRUE(adapter@fallback)) {
      rlang::cnd_signal(parsed)
    }

    fb <- adapter@fallback_adapter %||% JSONAdapter()
    # The initial ChatAdapter text request already incurred a provider call, so
    # a cached fallback must not mark the whole invocation as a provider-free hit.
    if (is.function(.observer)) {
      .observer("bypass")
    }
    turns_before_fallback <- batch_chat_turns(llm)
    fallback_hit <- FALSE
    fb_res <- adapter_call_llm(
      adapter = fb,
      module = module,
      llm = llm,
      inputs = inputs,
      request = request,
      output_type = output_type,
      .cache = .cache,
      rollout_id = rollout_id,
      .observer = function(status, ...) {
        fallback_hit <<- identical(status, "hit")
      },
      use_template = use_template
    )
    if (fallback_hit) {
      fb_res$turns_before_replay <- turns_before_fallback
    }
    fb_res$adapter <- paste0("ChatAdapter->", fb_res$adapter)
    fb_res$fallback <- TRUE
    fb_res$exchanges <- c(exchange(payload, text_response), fb_res$exchanges)
    return(fb_res)
  }

  if (S7::S7_inherits(adapter, JSONAdapter)) {
    attempts <- NULL
    if (isTRUE(adapter@use_native_structured_output)) {
      if (capture) {
        before <- batch_chat_turns(llm)
      }
      native_res <- tryCatch(
        call_llm_request(
          llm = llm,
          request = request,
          output_type = output_type,
          .cache = .cache,
          rollout_id = rollout_id,
          .observer = function(status, ...) {
            adapter_attempt(request, replay = identical(status, "hit"))
            if (is.function(.observer)) .observer(status, ...)
          }
        ),
        error = function(e) e
      )
      if (capture) {
        text <- adapter_native_response_text(llm, before)
        if (!is.null(text) || !inherits(native_res, "error")) {
          attempts <- exchange(request$payload, text)
        }
      }
      if (!inherits(native_res, "error")) {
        return(list(
          output = native_res,
          adapter = "JSONAdapter",
          fallback = FALSE,
          exchanges = attempts,
          prompt = request$full_prompt
        ))
      }
      if (!isTRUE(adapter@fallback)) {
        rlang::cnd_signal(native_res)
      }
    }

    formatted <- adapter_format_request(
      adapter,
      module,
      inputs,
      request,
      output_type,
      use_template
    )
    payload <- adapter_attempt(request, formatted, inputs)
    text_response <- adapter_chat_text(llm, payload)
    parsed <- adapter_parse(adapter, text_response, output_type)
    return(list(
      output = parsed,
      adapter = "JSONAdapter",
      fallback = isTRUE(adapter@use_native_structured_output),
      exchanges = c(attempts, exchange(payload, text_response)),
      prompt = formatted
    ))
  }

  # Custom Adapter subclass: use adapter_format + chat + adapter_parse
  formatted <- adapter_format_request(
    adapter,
    module,
    inputs,
    request,
    output_type,
    use_template
  )
  payload <- adapter_attempt(request, formatted, inputs)
  text_response <- adapter_chat_text(llm, payload)
  parsed <- adapter_parse(adapter, text_response, output_type)
  list(
    output = parsed,
    adapter = class(adapter)[1L],
    fallback = FALSE,
    exchanges = exchange(payload, text_response),
    prompt = formatted
  )
}

#' Execute a module request through an active Adapter (async)
#' @noRd
adapter_call_llm_async <- function(
  adapter,
  module,
  llm,
  inputs,
  request,
  output_type,
  .cache = NULL,
  use_template = TRUE,
  is_cancelled = NULL
) {
  cancelled <- function() {
    is.function(is_cancelled) && isTRUE(is_cancelled())
  }
  cancelled_cnd <- function() {
    rlang::error_cnd(
      class = c("dsprrr_react_async_aborted", "dsprrr_react_async_cancelled"),
      message = "Async adapter execution cancelled"
    )
  }
  if (cancelled()) {
    return(promises::promise_reject(cancelled_cnd()))
  }

  call_chat_async <- function(payload) {
    if (cancelled()) {
      return(promises::promise_reject(cancelled_cnd()))
    }
    chat_async <- tryCatch(llm[["chat_async"]], error = function(e) NULL)
    if (!is.function(chat_async)) {
      cli::cli_abort(
        "Async adapter execution requires {.code chat_async()} on the Chat",
        class = "dsprrr_async_chat_method_unsupported"
      )
    }
    with_async_provider_span(
      llm,
      "chat_async",
      payload,
      do.call(chat_async, prompt_parts(payload))
    )
  }

  if (S7::S7_inherits(adapter, ChatAdapter)) {
    formatted <- adapter_format_request(
      adapter,
      module,
      inputs,
      request,
      output_type,
      use_template
    )
    payload <- adapter_attempt(request, formatted, inputs)
    return(promises::then(
      call_chat_async(payload),
      onFulfilled = function(text_response) {
        if (cancelled()) {
          rlang::cnd_signal(cancelled_cnd())
        }
        parsed <- tryCatch(
          adapter_parse(adapter, text_response, output_type),
          dsprrr_adapter_parse_error = function(e) e
        )
        if (!inherits(parsed, "dsprrr_adapter_parse_error")) {
          return(list(
            output = parsed,
            adapter = "ChatAdapter",
            fallback = FALSE,
            lookup = list(status = "bypass")
          ))
        }
        if (!isTRUE(adapter@fallback)) {
          rlang::cnd_signal(parsed)
        }
        if (cancelled()) {
          rlang::cnd_signal(cancelled_cnd())
        }
        fb <- adapter@fallback_adapter %||% JSONAdapter()
        turns_before_fallback <- batch_chat_turns(llm)
        promises::then(
          adapter_call_llm_async(
            adapter = fb,
            module = module,
            llm = llm,
            inputs = inputs,
            request = request,
            output_type = output_type,
            .cache = .cache,
            use_template = use_template,
            is_cancelled = is_cancelled
          ),
          function(fb_res) {
            if (identical(fb_res$lookup$status, "hit")) {
              fb_res$turns_before_replay <- turns_before_fallback
            }
            if (
              is.list(fb_res$lookup) &&
                identical(fb_res$lookup$status, "miss") &&
                !is.null(fb_res$lookup$key) &&
                !cancelled()
            ) {
              cache_structured_store(
                lookup = fb_res$lookup,
                llm = llm,
                result = fb_res$output
              )
            }
            if (cancelled()) {
              rlang::cnd_signal(cancelled_cnd())
            }
            fb_res$adapter <- paste0("ChatAdapter->", fb_res$adapter)
            fb_res$fallback <- TRUE
            # Initial ChatAdapter call already hit the provider; do not report a cache hit.
            fb_res$lookup <- list(status = "bypass")
            fb_res
          }
        )
      }
    ))
  }

  if (S7::S7_inherits(adapter, JSONAdapter)) {
    json_text_fallback <- function(was_fallback) {
      if (cancelled()) {
        return(promises::promise_reject(cancelled_cnd()))
      }
      formatted <- adapter_format_request(
        adapter,
        module,
        inputs,
        request,
        output_type,
        use_template
      )
      payload <- adapter_attempt(request, formatted, inputs)
      promises::then(
        call_chat_async(payload),
        function(text_response) {
          if (cancelled()) {
            rlang::cnd_signal(cancelled_cnd())
          }
          list(
            output = adapter_parse(adapter, text_response, output_type),
            adapter = "JSONAdapter",
            fallback = was_fallback,
            lookup = list(status = "bypass")
          )
        }
      )
    }

    if (isTRUE(adapter@use_native_structured_output)) {
      lookup <- cache_structured_lookup(
        llm,
        request$payload,
        output_type,
        .cache = .cache,
        async = TRUE
      )
      if (identical(lookup$status, "hit")) {
        adapter_attempt(request, replay = TRUE)
        return(promises::promise_resolve(list(
          output = lookup$result,
          adapter = "JSONAdapter",
          fallback = FALSE,
          lookup = lookup
        )))
      }
      chat_structured_async <- tryCatch(
        llm[["chat_structured_async"]],
        error = function(e) NULL
      )
      native_promise <- if (!is.function(chat_structured_async)) {
        promises::promise_reject(
          rlang::error_cnd(
            class = "dsprrr_async_chat_method_unsupported",
            message = "The resolved Chat does not support `chat_structured_async()`"
          )
        )
      } else {
        adapter_attempt(request)
        args <- c(prompt_parts(request$payload), list(type = output_type))
        run_context <- chat_run_context(llm, "chat_structured_async")
        if (!is.null(run_context)) {
          args$run_context <- run_context
        }
        tryCatch(
          with_async_provider_span(
            llm,
            "chat_structured_async",
            request$payload,
            do.call(chat_structured_async, args)
          ),
          error = function(e) promises::promise_reject(e)
        )
      }
      return(promises::then(
        native_promise,
        onFulfilled = function(val) {
          if (cancelled()) {
            rlang::cnd_signal(cancelled_cnd())
          }
          list(
            output = val,
            adapter = "JSONAdapter",
            fallback = FALSE,
            lookup = lookup
          )
        },
        onRejected = function(err) {
          if (cancelled()) {
            rlang::cnd_signal(cancelled_cnd())
          }
          if (!isTRUE(adapter@fallback)) {
            rlang::cnd_signal(err)
          }
          json_text_fallback(TRUE)
        }
      ))
    }

    return(json_text_fallback(FALSE))
  }

  formatted <- adapter_format_request(
    adapter,
    module,
    inputs,
    request,
    output_type,
    use_template
  )
  payload <- adapter_attempt(request, formatted, inputs)
  promises::then(
    call_chat_async(payload),
    function(text_response) {
      if (cancelled()) {
        rlang::cnd_signal(cancelled_cnd())
      }
      list(
        output = adapter_parse(adapter, text_response, output_type),
        adapter = class(adapter)[1L],
        fallback = FALSE,
        lookup = list(status = "bypass")
      )
    }
  )
}

# Text-based ReAct tool loop when use_native_function_calling = FALSE -----

#' Format ReAct tool descriptions for text-based tool calling
#' @noRd
adapter_format_react_tools <- function(tools) {
  if (length(tools) == 0L) {
    return("(no tools available)")
  }
  vapply(
    tools,
    function(tool) {
      arg_names <- names(tool@arguments@properties)
      sig_str <- paste0(tool@name, "(", paste(arg_names, collapse = ", "), ")")
      paste0("- ", sig_str, ": ", tool@description %||% "")
    },
    character(1)
  ) |>
    paste(collapse = "\n")
}

#' Parse a text-based ReAct action turn
#' @noRd
adapter_parse_react_action <- function(text) {
  extract_field <- function(name) {
    pattern <- paste0(
      "(?:\\[\\[\\s*##\\s*",
      name,
      "\\s*##\\s*\\]\\]|",
      name,
      ":)\\s*([\\s\\S]*?)(?=(?:\\[\\[\\s*##|\\n(?:Thought|Action|Action Input|Final Answer):|$))"
    )
    m <- regexec(pattern, text, perl = TRUE, ignore.case = TRUE)
    caps <- regmatches(text, m)[[1L]]
    if (length(caps) >= 2L) trimws(caps[[2L]]) else NULL
  }

  action <- extract_field("Action")
  action_input <- extract_field("Action Input")
  thought <- extract_field("Thought")
  list(thought = thought, action = action, action_input = action_input)
}

#' Parse and execute a single text-based ReAct tool invocation
#' @noRd
adapter_execute_react_text_tool <- function(
  tool_map,
  action_name,
  action_input,
  iteration,
  request_index
) {
  tool <- tool_map[[action_name]]
  if (is.null(tool)) {
    return(paste0("Error: Unknown tool '", action_name, "'."))
  }

  parsed_args <- if (!is.null(action_input) && nzchar(trimws(action_input))) {
    tryCatch(
      list(
        ok = TRUE,
        value = adapter_parse_json_text(action_input, repair = TRUE)
      ),
      error = function(e) {
        list(ok = FALSE, message = conditionMessage(e))
      }
    )
  } else {
    list(ok = TRUE, value = list())
  }

  if (!isTRUE(parsed_args$ok)) {
    return(paste0("Error: Invalid Action Input JSON: ", parsed_args$message))
  }

  args <- parsed_args$value
  if (is.null(args)) {
    args <- list()
  } else if (!is.list(args)) {
    args <- list(args)
  }

  tryCatch(
    {
      res <- lifecycle_with_span(
        component_kind = "tool",
        component_name = action_name,
        expr = do.call(tool, args),
        attributes = list(
          tool_name = action_name,
          iteration = iteration,
          request_index = request_index
        ),
        payload = list(arguments = args),
        on_end = function(value) list(payload = list(result = value))
      )
      if (is.character(res) && length(res) == 1L) {
        res
      } else {
        as.character(jsonlite::toJSON(res, auto_unbox = TRUE))
      }
    },
    error = function(e) paste0("Tool error: ", conditionMessage(e))
  )
}

#' Reject submit finalization when native function calling is disabled
#' @noRd
assert_react_text_tools_finalization <- function(module) {
  finalization <- validate_react_finalization(
    module$config$.react_finalization %||% "structured"
  )
  if (identical(finalization, "submit")) {
    cli::cli_abort(
      c(
        "ReAct {.code finalization = \"submit\"} requires native function calling",
        "x" = "The active adapter sets {.code use_native_function_calling = FALSE}.",
        "i" = "Use {.code finalization = \"structured\"} or enable native function calling on the adapter."
      ),
      class = "dsprrr_react_finalization_error"
    )
  }
  invisible(finalization)
}

#' Temporarily clear native tools registered on a Chat during text-tool ReAct
#' @noRd
adapter_suspend_native_tools <- function(llm) {
  get_tools <- tryCatch(llm[["get_tools"]], error = function(e) NULL)
  set_tools <- tryCatch(llm[["set_tools"]], error = function(e) NULL)
  if (!is.function(get_tools) || !is.function(set_tools)) {
    return(function() invisible(NULL))
  }
  original_tools <- tryCatch(get_tools(), error = function(e) NULL)
  if (is.null(original_tools) || length(original_tools) == 0L) {
    return(function() invisible(NULL))
  }
  set_tools(list())
  restored <- FALSE
  function() {
    if (!restored) {
      restored <<- TRUE
      tryCatch(set_tools(original_tools), error = function(e) NULL)
    }
    invisible(NULL)
  }
}

react_forward_text_tools <- function(
  module,
  inputs,
  request,
  llm,
  adapter,
  trace = TRUE,
  .history = NULL
) {
  assert_react_text_tools_finalization(module)
  restore_tools <- adapter_suspend_native_tools(llm)
  on.exit(restore_tools(), add = TRUE)
  collector <- dsprrr_context_get("bootstrap_trace_collector")
  system_prompt <- graph_rollout_system_prompt(collector, llm)
  start_time <- Sys.time()
  turns_before <- batch_chat_turns(llm)
  tool_map <- stats::setNames(
    module$tools,
    vapply(module$tools, function(t) t@name, character(1))
  )

  tool_instructions <- paste(
    c(
      request$full_prompt,
      "",
      "Available tools:",
      adapter_format_react_tools(module$tools),
      "",
      "On each step, respond using:",
      "Thought: <your reasoning>",
      "Action: <tool_name or finish>",
      "Action Input: <JSON object of tool arguments, or {}>"
    ),
    collapse = "\n"
  )

  trajectory <- list()
  initial_prompt <- adapter_build_payload(tool_instructions, inputs)
  current_prompt <- initial_prompt
  iterations <- 0L

  for (step in seq_len(module$max_iterations + 1L)) {
    reply <- adapter_chat_text(llm, current_prompt)
    parsed <- adapter_parse_react_action(reply)
    action_name <- trimws(parsed$action %||% "finish")

    if (
      identical(tolower(action_name), "finish") ||
        !nzchar(action_name) ||
        length(tool_map) == 0L
    ) {
      trajectory <- append(
        trajectory,
        list(list(
          iteration = step,
          thought = parsed$thought,
          action = "finish",
          observation = NULL
        ))
      )
      break
    }

    iterations <- iterations + 1L
    if (iterations > module$max_iterations) {
      cli::cli_abort(
        "ReAct exceeded max_iterations ({module$max_iterations})",
        class = "dsprrr_react_iteration_limit"
      )
    }

    observation <- adapter_execute_react_text_tool(
      tool_map,
      action_name,
      parsed$action_input,
      iteration = iterations,
      request_index = step
    )

    trajectory <- append(
      trajectory,
      list(list(
        iteration = step,
        thought = parsed$thought,
        action = action_name,
        action_input = parsed$action_input,
        observation = observation
      ))
    )

    current_prompt <- paste0(
      "Observation: ",
      observation,
      "\nContinue with Thought / Action / Action Input (use Action: finish when ready)."
    )
  }

  # Finalize through the active adapter
  final_res <- adapter_call_llm(
    adapter = adapter,
    module = module,
    llm = llm,
    inputs = inputs,
    request = build_prompt_request(
      prompt = "Based on the trajectory above, provide the final structured answer.",
      instructions = module$signature@instructions %||% "",
      inputs = inputs
    ),
    use_template = FALSE,
    output_type = module$signature@output_type,
    .cache = FALSE
  )

  end_time <- Sys.time()
  latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
    1000
  usage <- chat_usage_metadata(llm, turns_before = turns_before)
  model <- tryCatch(llm$get_model(), error = function(e) NA_character_)
  conversation_history <- if (!is.null(.history)) {
    react_history_finish(llm, .history)
  } else {
    NULL
  }

  metadata <- list(
    timestamp = end_time,
    model = model,
    prompt = request$prompt,
    instructions = module$signature@instructions,
    iterations = iterations,
    trajectory = trajectory,
    native_function_calling = FALSE,
    adapter = final_res$adapter,
    adapter_fallback = isTRUE(final_res$fallback),
    input_tokens = usage$input_tokens,
    output_tokens = usage$output_tokens,
    cached_input_tokens = usage$cached_input_tokens,
    total_tokens = usage$total_tokens,
    cost = usage$cost,
    latency_ms = latency_ms
  )
  if (!is.null(.history)) {
    metadata$conversation_history <- conversation_history
  }
  metadata <- trace_context_annotate_metadata(metadata)

  if (trace) {
    trace_entry <- trace_context_annotate_event(list(
      timestamp = end_time,
      inputs = inputs,
      output = final_res$output,
      prompt = request$full_prompt,
      instructions = module$signature@instructions,
      iterations = iterations,
      trajectory = trajectory,
      adapter = final_res$adapter,
      latency_ms = latency_ms,
      tokens = usage,
      cost = usage$cost,
      model = model
    ))
    module$state$traces <- append(module$state$traces, list(trace_entry))
    add_to_global_history(trace_entry, source = "ReactModule")
  }

  if (is.environment(collector)) {
    graph_record_predictor_trace(
      collector,
      module,
      inputs,
      final_res$output,
      system_prompt = system_prompt,
      adapter_exchanges = final_res$exchanges,
      react_prompt = initial_prompt,
      trajectory = if (isTRUE(collector$full_trajectory)) {
        trajectory
      } else {
        react_normalize_trajectory(trajectory)
      }
    )
  }

  tibble::tibble(
    output = list(final_res$output),
    chat = list(llm),
    metadata = list(metadata)
  )
}

#' Execute ReactModule asynchronously using text-based tool calling
#' @noRd
react_run_async_text_tools <- function(
  module,
  inputs,
  llm = NULL,
  adapter,
  return_format = c("simple", "structured"),
  trace_fields = list(),
  control = NULL,
  history = NULL
) {
  return_format <- match.arg(return_format)
  assert_react_text_tools_finalization(module)
  validate_react_tools(module$tools)
  request <- build_module_request(module, inputs)
  reserved_llm <- resolve_module_llm(module, .llm = llm)
  chat_async_fn <- tryCatch(reserved_llm[["chat_async"]], error = function(e) {
    NULL
  })
  if (!is.function(chat_async_fn)) {
    cli::cli_abort(
      "Async text-based ReAct execution requires {.code chat_async()} on the Chat",
      class = "dsprrr_async_chat_method_unsupported"
    )
  }

  reservation <- reserve_async_chat(
    reserved_llm,
    operation = "run_async (ReAct)"
  )
  cleaned <- new.env(parent = emptyenv())
  cleaned$done <- FALSE
  restore_tools <- function() invisible(NULL)
  cleanup <- function() {
    if (isTRUE(cleaned$done)) {
      return(invisible(NULL))
    }
    cleaned$done <- TRUE
    tryCatch(restore_tools(), error = function(e) NULL)
    tryCatch(
      release_async_chat(reserved_llm, reservation),
      error = function(e) NULL
    )
    if (!is.null(control)) {
      tryCatch(control$.settle(), error = function(e) NULL)
    }
    invisible(NULL)
  }

  llm <- tryCatch(
    {
      prepared_llm <- reserved_llm
      if (!is.null(history)) {
        prepared_llm <- react_history_prepare(prepared_llm, history)
      }
      prepared_llm <- prepare_chat_for_request(prepared_llm, request)
      restore_tools <- adapter_suspend_native_tools(prepared_llm)
      prepared_llm
    },
    error = function(error) {
      cleanup()
      rlang::cnd_signal(error)
    }
  )

  start_time <- Sys.time()
  turns_before <- batch_chat_turns(llm)
  tool_map <- stats::setNames(
    module$tools,
    vapply(module$tools, function(t) t@name, character(1))
  )

  tool_instructions <- paste(
    c(
      request$full_prompt,
      "",
      "Available tools:",
      adapter_format_react_tools(module$tools),
      "",
      "On each step, respond using:",
      "Thought: <your reasoning>",
      "Action: <tool_name or finish>",
      "Action Input: <JSON object of tool arguments, or {}>"
    ),
    collapse = "\n"
  )

  state <- new.env(parent = emptyenv())
  state$trajectory <- list()
  state$iterations <- 0L
  state$request_index <- 0L
  state$phase <- "provider"
  settled <- new.env(parent = emptyenv())
  settled$done <- FALSE
  trace_recorded <- new.env(parent = emptyenv())
  trace_recorded$done <- FALSE
  lifecycle <- react_async_start_lifecycle(
    module,
    inputs,
    return_format,
    trace_fields
  )
  invocation_context <- lifecycle$context
  module_span <- lifecycle$span
  with_context <- function(code) {
    with_dsprrr_context_sync(invocation_context, code())
  }

  record_failure <- function(error, stage) {
    with_context(function() {
      lifecycle_error_span(
        module_span,
        error = error,
        attributes = list(error_stage = stage)
      )
    })
    if (isTRUE(trace_recorded$done)) {
      return(invisible(NULL))
    }
    trace_recorded$done <- TRUE
    with_context(function() {
      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(
        end_time,
        start_time,
        units = "secs"
      )) *
        1000
      usage <- tryCatch(
        chat_usage_metadata(llm, turns_before = turns_before),
        error = function(e) {
          list(
            input_tokens = NA_integer_,
            output_tokens = NA_integer_,
            cached_input_tokens = NA_integer_,
            total_tokens = NA_integer_,
            cost = NA_real_
          )
        }
      )
      turns <- tryCatch(
        verified_chat_turn_delta(llm, turns_before) %||% list(),
        error = function(e) list()
      )
      model <- tryCatch(llm$get_model(), error = function(e) NA_character_)
      trace_entry <- trace_context_annotate_event(
        list(
          timestamp = end_time,
          inputs = inputs,
          output = NA,
          prompt = request$full_prompt,
          instructions = module$signature@instructions,
          iterations = state$iterations,
          trajectory = state$trajectory,
          turns = turns,
          adapter = class(adapter)[1L],
          latency_ms = latency_ms,
          tokens = usage,
          cost = usage$cost,
          model = model,
          error = conditionMessage(error),
          metadata = list(
            error = conditionMessage(error),
            error_stage = stage,
            error_message = conditionMessage(error),
            termination_reason = NA_character_,
            native_function_calling = FALSE,
            iterations = state$iterations,
            trajectory = state$trajectory,
            history = turns
          )
        ),
        fields = trace_fields
      )
      module$state$traces <- append(module$state$traces, list(trace_entry))
      add_to_global_history(trace_entry, source = "ReactModule")
    })
    invisible(NULL)
  }

  error_stage <- function(error) {
    if (inherits(error, "dsprrr_react_async_cancelled")) {
      "cancelled"
    } else if (inherits(error, "dsprrr_react_iteration_limit")) {
      "tool_loop"
    } else {
      state$phase %||% "provider"
    }
  }

  emit <- function(type, fields = list(), cancel_stage = NULL) {
    if (is.null(control)) {
      return(invisible(NULL))
    }
    event <- c(
      list(
        type = type,
        trace_context = trace_fields$trace_context,
        program_artifact_id = trace_fields$program_artifact_id
      ),
      fields
    )
    control$.emit(event)
    if (!is.null(cancel_stage)) {
      react_async_check_cancelled(control, cancel_stage, trace_fields)
    }
    invisible(NULL)
  }

  call_chat_async <- function(payload) {
    fn <- tryCatch(llm[["chat_async"]], error = function(e) NULL)
    if (!is.function(fn)) {
      cli::cli_abort(
        "Async text-based ReAct execution requires {.code chat_async()} on the Chat",
        class = "dsprrr_async_chat_method_unsupported"
      )
    }
    with_async_provider_span(
      llm,
      "chat_async",
      payload,
      do.call(fn, prompt_parts(payload))
    )
  }

  finalize_async <- function() {
    if (isTRUE(settled$done)) {
      return(promises::promise_resolve(NULL))
    }
    state$phase <- "finalization"
    if (!is.null(control)) {
      react_async_check_cancelled(control, "finalization", trace_fields)
    }
    emit("finalization_start", list(finalization = "adapter"), "finalization")
    state$request_index <- state$request_index + 1L
    req_idx <- state$request_index
    emit(
      "provider_request_start",
      list(request_index = req_idx, phase = "finalization"),
      "finalization"
    )
    final_request <- build_prompt_request(
      prompt = "Based on the trajectory above, provide the final structured answer.",
      instructions = module$signature@instructions %||% "",
      inputs = inputs
    )
    promises::then(
      adapter_call_llm_async(
        adapter = adapter,
        module = module,
        llm = llm,
        inputs = inputs,
        request = final_request,
        output_type = module$signature@output_type,
        .cache = FALSE,
        use_template = FALSE,
        is_cancelled = function() {
          isTRUE(settled$done) ||
            (!is.null(control) && isTRUE(control$is_cancelled()))
        }
      ),
      function(final_res) {
        if (isTRUE(settled$done)) {
          return(invisible(NULL))
        }
        with_context(function() {
          state$phase <- "completion"
          emit(
            "provider_request_end",
            list(
              request_index = req_idx,
              phase = "finalization",
              tool_request_count = 0L
            ),
            "completion"
          )
          end_time <- Sys.time()
          latency_ms <- as.numeric(difftime(
            end_time,
            start_time,
            units = "secs"
          )) *
            1000
          usage <- chat_usage_metadata(llm, turns_before = turns_before)
          turns <- tryCatch(
            verified_chat_turn_delta(llm, turns_before) %||% list(),
            error = function(e) list()
          )
          model <- tryCatch(llm$get_model(), error = function(e) NA_character_)
          conversation_history <- if (!is.null(history)) {
            react_history_finish(llm, history)
          } else {
            NULL
          }

          metadata <- list(
            timestamp = end_time,
            model = model,
            prompt = request$prompt,
            instructions = module$signature@instructions,
            iterations = state$iterations,
            trajectory = state$trajectory,
            history = turns,
            native_function_calling = FALSE,
            adapter = final_res$adapter,
            adapter_fallback = isTRUE(final_res$fallback),
            input_tokens = usage$input_tokens,
            output_tokens = usage$output_tokens,
            cached_input_tokens = usage$cached_input_tokens,
            total_tokens = usage$total_tokens,
            cost = usage$cost,
            latency_ms = latency_ms
          )
          if (!is.null(history)) {
            metadata$conversation_history <- conversation_history
          }
          metadata <- trace_context_annotate_metadata(
            metadata,
            fields = trace_fields
          )

          trace_entry <- trace_context_annotate_event(
            list(
              timestamp = end_time,
              inputs = inputs,
              output = final_res$output,
              prompt = request$full_prompt,
              instructions = module$signature@instructions,
              iterations = state$iterations,
              trajectory = state$trajectory,
              turns = turns,
              adapter = final_res$adapter,
              latency_ms = latency_ms,
              tokens = usage,
              cost = usage$cost,
              model = model
            ),
            fields = trace_fields
          )
          emit("complete", list(termination_reason = "adapter"), "completion")
          trace_recorded$done <- TRUE
          module$state$traces <- append(module$state$traces, list(trace_entry))
          add_to_global_history(trace_entry, source = "ReactModule")
          lifecycle_end_span(
            module_span,
            usage = lifecycle_build_usage(metadata = usage, chat = llm),
            attributes = list(termination_reason = "adapter"),
            payload = list(output = final_res$output)
          )

          if (identical(return_format, "structured")) {
            structure(
              list(output = final_res$output, chat = llm, metadata = metadata),
              class = "dsprrr_result"
            )
          } else {
            final_res$output
          }
        })
      }
    )
  }

  run_step <- function(step, current_prompt) {
    if (isTRUE(settled$done)) {
      return(promises::promise_resolve(NULL))
    }
    state$phase <- "provider"
    if (!is.null(control)) {
      react_async_check_cancelled(control, "provider request", trace_fields)
    }
    state$request_index <- state$request_index + 1L
    req_idx <- state$request_index
    emit(
      "provider_request_start",
      list(request_index = req_idx, phase = "tool_loop"),
      "provider request"
    )
    promises::then(
      call_chat_async(current_prompt),
      function(reply) {
        if (isTRUE(settled$done)) {
          return(invisible(NULL))
        }
        with_context(function() {
          parsed <- adapter_parse_react_action(reply)
          action_name <- trimws(parsed$action %||% "finish")
          is_finish <- identical(tolower(action_name), "finish") ||
            !nzchar(action_name) ||
            length(tool_map) == 0L
          emit(
            "provider_request_end",
            list(
              request_index = req_idx,
              phase = "tool_loop",
              tool_request_count = if (is_finish) 0L else 1L
            ),
            "provider response"
          )

          if (is_finish) {
            state$trajectory <- append(
              state$trajectory,
              list(list(
                iteration = step,
                thought = parsed$thought,
                action = "finish",
                observation = NULL
              ))
            )
            return(finalize_async())
          }

          state$iterations <- state$iterations + 1L
          if (state$iterations > module$max_iterations) {
            cli::cli_abort(
              "ReAct exceeded max_iterations ({module$max_iterations})",
              class = "dsprrr_react_iteration_limit"
            )
          }

          state$phase <- "tool"
          if (!is.null(control)) {
            react_async_check_cancelled(control, "tool execution", trace_fields)
          }
          emit(
            "tool_start",
            list(iteration = state$iterations, tool_name = action_name),
            "tool execution"
          )

          observation <- adapter_execute_react_text_tool(
            tool_map,
            action_name,
            parsed$action_input,
            iteration = state$iterations,
            request_index = req_idx
          )

          state$trajectory <- append(
            state$trajectory,
            list(list(
              iteration = step,
              thought = parsed$thought,
              action = action_name,
              action_input = parsed$action_input,
              observation = observation
            ))
          )

          emit(
            "tool_end",
            list(iteration = state$iterations, tool_name = action_name),
            "tool result"
          )

          if (step >= module$max_iterations + 1L) {
            return(finalize_async())
          }

          next_prompt <- paste0(
            "Observation: ",
            observation,
            "\nContinue with Thought / Action / Action Input (use Action: finish when ready)."
          )
          run_step(step + 1L, next_prompt)
        })
      }
    )
  }

  flow <- tryCatch(
    with_dsprrr_context(invocation_context, {
      initial_payload <- adapter_build_payload(tool_instructions, inputs)
      if (!is.null(control)) {
        react_async_check_cancelled(control, "provider request", trace_fields)
      }
      emit("run_start", list(module = "ReactModule"), "provider request")
      run_step(1L, initial_payload)
    }),
    error = function(e) promises::promise_reject(e)
  )
  result <- promises::promise(function(resolve, reject) {
    settle_resolve <- function(value) {
      if (isTRUE(settled$done)) {
        return(invisible(NULL))
      }
      settled$done <- TRUE
      resolve(value)
    }
    settle_reject <- function(error) {
      if (isTRUE(settled$done)) {
        return(invisible(NULL))
      }
      settled$done <- TRUE
      reject(error)
    }

    if (!is.null(control) && is.function(control$.set_hard_abort_trigger)) {
      control$.set_hard_abort_trigger(function(reason) {
        if (isTRUE(settled$done)) {
          return(invisible(NULL))
        }
        abort_stage <- state$phase %||% "provider"
        tryCatch(
          control$.emit(list(
            type = "cancelled",
            stage = abort_stage,
            reason = reason,
            hard = TRUE,
            trace_context = trace_fields$trace_context,
            program_artifact_id = trace_fields$program_artifact_id
          )),
          error = function(e) NULL
        )
        cancel_fn <- tryCatch(llm$cancel, error = function(e) NULL)
        cancel_confirmed <- FALSE
        if (is.function(cancel_fn)) {
          cancel_res <- tryCatch(cancel_fn(reason), error = function(e) e)
          if (!inherits(cancel_res, "condition") && !isFALSE(cancel_res)) {
            cancel_confirmed <- TRUE
          }
        }
        abort_err <- rlang::error_cnd(
          class = c(
            "dsprrr_react_async_aborted",
            "dsprrr_react_async_cancelled"
          ),
          message = sprintf(
            "Async ReAct execution aborted during %s: %s",
            abort_stage,
            reason
          ),
          cancellation_reason = reason,
          stage = abort_stage,
          hard = TRUE
        )
        tryCatch(
          record_failure(abort_err, "cancelled"),
          error = function(e) NULL
        )
        if (isTRUE(cancel_confirmed)) {
          tryCatch(cleanup(), error = function(e) NULL)
        }
        settle_reject(abort_err)
      })
    }

    promises::then(
      flow,
      onFulfilled = function(value) {
        if (isTRUE(settled$done)) {
          tryCatch(cleanup(), error = function(e) NULL)
          return(invisible(NULL))
        }
        cleanup()
        settle_resolve(value)
      },
      onRejected = function(error) {
        if (isTRUE(settled$done)) {
          tryCatch(cleanup(), error = function(e) NULL)
          return(invisible(NULL))
        }
        tryCatch(
          record_failure(error, error_stage(error)),
          error = function(e) NULL
        )
        cleanup()
        settle_reject(error)
      }
    )
  })
  attr(result, "dsprrr_trace_context") <- trace_fields
  result
}
