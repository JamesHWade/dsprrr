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

rlm_coerce_value_to_type <- function(value, type_spec, path = "value") {
  coerce_ellmer_value(value, type_spec, path, abort = rlm_abort_output_type)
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
