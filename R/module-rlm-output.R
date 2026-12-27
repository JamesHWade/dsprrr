# Output validation and type coercion helpers for RLMModule

#' Coerce an RLM final answer payload into named signature fields
#' @noRd
rlm_normalize_final_answer <- function(
  answer,
  output_specs,
  required_fields,
  source = c("submit", "fallback")
) {
  source <- match.arg(source)
  output_fields <- names(output_specs)

  label <- if (identical(source, "submit")) "SUBMIT" else "Fallback"
  normalized <- NULL
  if (
    is.list(answer) && length(answer) == 0L && length(required_fields) == 0L
  ) {
    normalized <- list()
  } else if (
    is.list(answer) && !is.null(names(answer)) && all(nzchar(names(answer)))
  ) {
    answer_names <- names(answer)
    if (
      length(output_fields) == 1L &&
        !output_fields[[1L]] %in% answer_names &&
        identical(answer_names, "answer")
    ) {
      normalized <- stats::setNames(list(answer[["answer"]]), output_fields)
    } else {
      missing <- setdiff(required_fields, answer_names)
      extra <- setdiff(answer_names, output_fields)
      if (length(missing) > 0L || length(extra) > 0L) {
        cli::cli_abort(
          c(
            "{label} output does not match the signature",
            "x" = "Expected fields: {.val {output_fields}}",
            "x" = "Received fields: {.val {answer_names}}"
          ),
          class = "dsprrr_rlm_output_validation_error"
        )
      }
      normalized <- answer[intersect(output_fields, answer_names)]
    }
  } else if (is.list(answer) && length(answer) == length(output_fields)) {
    normalized <- stats::setNames(answer, output_fields)
  } else if (is.atomic(answer) && length(answer) == length(output_fields)) {
    normalized <- stats::setNames(as.list(answer), output_fields)
  } else if (length(output_fields) == 1L) {
    normalized <- stats::setNames(list(answer), output_fields)
  } else {
    cli::cli_abort(
      c(
        "{label} output could not be aligned to the signature",
        "x" = "Expected fields: {.val {output_fields}}"
      ),
      class = "dsprrr_rlm_output_validation_error"
    )
  }

  for (field in names(normalized)) {
    normalized[[field]] <- rlm_coerce_value_to_type(
      normalized[[field]],
      output_specs[[field]],
      path = field
    )
  }

  normalized
}

#' Coerce a value to an ellmer type when practical
#' @noRd
rlm_coerce_value_to_type <- function(value, type_spec, path = "value") {
  if (is.null(type_spec)) {
    return(value)
  }

  required <- tryCatch(isTRUE(type_spec@required), error = function(e) TRUE)
  if (is.null(value)) {
    if (!required) {
      return(NULL)
    }
    rlm_abort_output_type(path, "a non-null value", value)
  }

  if (inherits(type_spec, "ellmer::TypeBasic")) {
    type_name <- type_spec@type
    if (identical(type_name, "string")) {
      if (!is.atomic(value) || length(value) != 1L || is.na(value)) {
        rlm_abort_output_type(path, "one string", value)
      }
      return(as.character(value))
    }
    if (identical(type_name, "number")) {
      if (!is.atomic(value) || is.logical(value) || length(value) != 1L) {
        rlm_abort_output_type(path, "one finite number", value)
      }
      candidate <- suppressWarnings(as.numeric(value))
      if (
        length(candidate) != 1L || is.na(candidate) || !is.finite(candidate)
      ) {
        rlm_abort_output_type(path, "one finite number", value)
      }
      return(candidate)
    }
    if (identical(type_name, "integer")) {
      if (!is.atomic(value) || is.logical(value) || length(value) != 1L) {
        rlm_abort_output_type(path, "one integer", value)
      }
      candidate <- suppressWarnings(as.numeric(value))
      valid <- length(candidate) == 1L &&
        !is.na(candidate) &&
        is.finite(candidate) &&
        candidate == floor(candidate) &&
        abs(candidate) <= .Machine$integer.max
      if (!valid) {
        rlm_abort_output_type(path, "one integer", value)
      }
      return(as.integer(candidate))
    }
    if (identical(type_name, "boolean")) {
      if (is.logical(value) && length(value) == 1L && !is.na(value)) {
        return(value)
      }
      if (is.character(value) && length(value) == 1L && !is.na(value)) {
        candidate <- tolower(value)
        if (candidate %in% c("true", "false")) {
          return(identical(candidate, "true"))
        }
      }
      rlm_abort_output_type(path, "TRUE or FALSE", value)
    }
    return(value)
  }

  if (inherits(type_spec, "ellmer::TypeEnum")) {
    allowed <- as.character(type_spec@values)
    if (!is.atomic(value) || length(value) != 1L || is.na(value)) {
      rlm_abort_output_type(path, "one allowed enum value", value)
    }
    candidate <- as.character(value)
    if (candidate %in% allowed) {
      return(candidate)
    }
    case_match <- match(tolower(candidate), tolower(allowed))
    if (!is.na(case_match)) {
      return(allowed[[case_match]])
    }
    rlm_abort_output_type(
      path,
      paste0("one of ", paste(allowed, collapse = ", ")),
      value
    )
  } else if (inherits(type_spec, "ellmer::TypeArray")) {
    items <- if (is.list(value)) value else as.list(value)
    if (length(items) == 0L) {
      return(items)
    }
    coerced <- lapply(
      seq_along(items),
      function(index) {
        rlm_coerce_value_to_type(
          items[[index]],
          type_spec@items,
          path = paste0(path, "[[", index, "]]")
        )
      }
    )

    if (
      all(vapply(
        coerced,
        function(x) is.atomic(x) && length(x) == 1,
        logical(1)
      ))
    ) {
      return(unlist(coerced, use.names = FALSE))
    }
    coerced
  } else if (inherits(type_spec, "ellmer::TypeObject")) {
    if (
      !is.list(value) ||
        (length(value) > 0L &&
          (is.null(names(value)) || !all(nzchar(names(value)))))
    ) {
      rlm_abort_output_type(path, "a named object", value)
    }
    properties <- type_spec@properties
    properties <- properties[
      !vapply(
        properties,
        inherits,
        logical(1),
        what = "ellmer::TypeIgnore"
      )
    ]
    required_fields <- names(properties)[vapply(
      properties,
      function(spec) isTRUE(spec@required),
      logical(1)
    )]
    missing <- setdiff(required_fields, names(value))
    extra <- setdiff(names(value), names(properties))
    if (length(missing) > 0L) {
      rlm_abort_output_type(
        path,
        paste0("an object containing ", paste(missing, collapse = ", ")),
        value
      )
    }
    if (length(extra) > 0L && !isTRUE(type_spec@additional_properties)) {
      rlm_abort_output_type(
        path,
        paste0(
          "an object without extra fields: ",
          paste(extra, collapse = ", ")
        ),
        value
      )
    }
    normalized <- value
    for (name in intersect(names(properties), names(value))) {
      field <- rlm_coerce_value_to_type(
        value[[name]],
        properties[[name]],
        path = paste0(path, "$", name)
      )
      normalized[name] <- list(field)
    }
    normalized
  } else {
    value
  }
}

#' Raise one consistent recoverable RLM output-contract error
#' @noRd
rlm_abort_output_type <- function(path, expected, value) {
  observed <- if (is.null(value)) {
    "NULL"
  } else {
    paste0(class(value)[[1L]], " of length ", length(value))
  }
  cli::cli_abort(
    c(
      "RLM output field {.field {path}} has the wrong type",
      "x" = "Expected {expected}; received {observed}."
    ),
    class = "dsprrr_rlm_output_validation_error"
  )
}
