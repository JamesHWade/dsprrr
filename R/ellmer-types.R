# Shared ellmer::Type schema introspection and runtime value validation

rlm_type_contains_json_schema <- function(type) {
  if (inherits(type, "ellmer::TypeJsonSchema")) {
    return(TRUE)
  }
  if (inherits(type, "ellmer::TypeArray")) {
    return(rlm_type_contains_json_schema(type@items))
  }
  if (inherits(type, "ellmer::TypeObject")) {
    return(any(vapply(
      type@properties,
      rlm_type_contains_json_schema,
      logical(1)
    )))
  }
  FALSE
}


flex_strip_ignored_runtime_values <- function(
  value,
  type,
  context,
  class,
  kind = "output"
) {
  if (is.null(value) || inherits(type, "ellmer::TypeIgnore")) {
    return(value)
  }
  if (inherits(type, "ellmer::TypeArray")) {
    if (is.data.frame(value) && inherits(type@items, "ellmer::TypeObject")) {
      return(flex_strip_ignored_runtime_values(
        value,
        type@items,
        context,
        class,
        kind
      ))
    }
    if (is.list(value) && is.null(names(value))) {
      return(lapply(seq_along(value), function(index) {
        flex_strip_ignored_runtime_values(
          value[[index]],
          type@items,
          paste0(context, "[[", index, "]]"),
          class,
          kind
        )
      }))
    }
    return(value)
  }
  if (!inherits(type, "ellmer::TypeObject")) {
    return(value)
  }

  properties <- as.list(type@properties)
  ignored <- names(properties)[vapply(
    properties,
    inherits,
    logical(1),
    "ellmer::TypeIgnore"
  )]
  if (is.data.frame(value)) {
    for (field in intersect(ignored, names(value))) {
      column <- value[[field]]
      non_null <- if (is.list(column)) {
        vapply(column, Negate(is.null), logical(1))
      } else {
        rep(TRUE, length(column))
      }
      if (any(non_null)) {
        flex_runtime_validation_abort(
          "{context}${field} is ignored and must be NULL",
          class,
          kind,
          context,
          field = field
        )
      }
    }
    value <- value[setdiff(names(value), ignored)]
    for (field in intersect(names(properties), names(value))) {
      property <- properties[[field]]
      column <- value[[field]]
      if (inherits(property, "ellmer::TypeObject") && is.data.frame(column)) {
        value[[field]] <- flex_strip_ignored_runtime_values(
          column,
          property,
          paste0(context, "$", field),
          class,
          kind
        )
      } else if (inherits(property, "ellmer::TypeArray") && is.list(column)) {
        value[[field]] <- lapply(seq_along(column), function(index) {
          flex_strip_ignored_runtime_values(
            column[[index]],
            property,
            paste0(context, "$", field, "[[", index, "]]"),
            class,
            kind
          )
        })
      }
    }
    return(value)
  }
  if (!is.list(value) || (length(value) > 0L && is.null(names(value)))) {
    return(value)
  }
  for (field in intersect(ignored, names(value))) {
    if (!is.null(value[[field]])) {
      flex_runtime_validation_abort(
        "{context}${field} is ignored and must be NULL",
        class,
        kind,
        context,
        field = field
      )
    }
  }
  value <- value[setdiff(names(value), ignored)]
  for (field in intersect(names(properties), names(value))) {
    value[field] <- list(flex_strip_ignored_runtime_values(
      value[[field]],
      properties[[field]],
      paste0(context, "$", field),
      class,
      kind
    ))
  }
  if (length(value) == 0L) {
    names(value) <- character()
  }
  value
}

flex_data_frame_object_row <- function(
  value,
  index,
  type,
  context,
  class,
  kind
) {
  properties <- as.list(type@properties)
  ignored <- names(properties)[vapply(
    properties,
    inherits,
    logical(1),
    "ellmer::TypeIgnore"
  )]
  visible <- properties[setdiff(names(properties), ignored)]
  required <- names(visible)[vapply(
    visible,
    function(property) isTRUE(property@required),
    logical(1)
  )]
  missing <- setdiff(required, names(value))
  extra <- setdiff(names(value), names(properties))
  if (length(missing) > 0L) {
    flex_runtime_validation_abort(
      "{context} omitted required fields: {.field {missing}}",
      class,
      kind,
      context,
      missing = missing
    )
  }
  if (length(extra) > 0L && !isTRUE(type@additional_properties)) {
    flex_runtime_validation_abort(
      "{context} included unknown fields: {.field {extra}}",
      class,
      kind,
      context,
      extra = extra
    )
  }
  for (field in intersect(names(visible), names(value))) {
    property <- visible[[field]]
    column <- value[[field]]
    if (inherits(property, "ellmer::TypeObject") && is.data.frame(column)) {
      if (
        !isTRUE(property@required) &&
          isTRUE(ellmer_parallel_object_row_missing(column, index, property))
      ) {
        next
      }
      flex_data_frame_object_row(
        column,
        index,
        property,
        paste0(context, "$", field),
        class,
        kind
      )
      next
    }
    if (index > length(column)) {
      flex_runtime_validation_abort(
        "{context}${field} ended before row {index}",
        class,
        kind,
        context,
        field = field,
        index = index
      )
    }
    cell <- column[[index]]
    if (
      !isTRUE(property@required) &&
        length(cell) == 1L &&
        is.atomic(cell) &&
        is.na(cell)
    ) {
      cell <- NULL
    }
    flex_validate_runtime_value(
      cell,
      property,
      paste0(context, "$", field),
      class,
      kind = kind
    )
  }
  visible_type <- type
  visible_type@properties <- visible
  tryCatch(
    ellmer_parallel_response_row(value, index, visible_type),
    error = function(error) {
      flex_runtime_validation_abort(
        "Could not reconstruct {context}",
        class,
        kind,
        context,
        parent = error
      )
    }
  )
}

flex_validate_runtime_value <- function(
  value,
  type,
  context,
  class,
  kind = c("output", "input")
) {
  kind <- match.arg(kind)
  abort_value <- function(message, ...) {
    caller_env <- parent.frame()
    flex_runtime_validation_abort(
      message,
      class = class,
      kind = kind,
      context = context,
      ...,
      .envir = caller_env
    )
  }
  if (inherits(type, "ellmer::TypeIgnore")) {
    return(invisible(NULL))
  }
  required <- tryCatch(isTRUE(type@required), error = function(error) TRUE)
  if (is.null(value)) {
    if (required) {
      abort_value("{context} is required and cannot be NULL")
    }
    return(invisible(NULL))
  }

  if (inherits(type, "ellmer::TypeBasic")) {
    type_name <- type@type
    valid <- switch(
      type_name,
      string = is.character(value) && length(value) == 1L && !is.na(value),
      number = is.numeric(value) &&
        length(value) == 1L &&
        !is.na(value) &&
        is.finite(value),
      integer = is.numeric(value) &&
        length(value) == 1L &&
        !is.na(value) &&
        is.finite(value) &&
        value == floor(value),
      boolean = is.logical(value) && length(value) == 1L && !is.na(value),
      FALSE
    )
    if (!valid) {
      abort_value(
        "{context} must be one non-missing {.val {type_name}} value",
        type_name = type_name
      )
    }
    return(invisible(NULL))
  }
  if (inherits(type, "ellmer::TypeEnum")) {
    if (
      !is.character(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !value %in% type@values
    ) {
      allowed <- type@values
      abort_value(
        "{context} must be one of {.val {allowed}}",
        allowed = allowed
      )
    }
    return(invisible(NULL))
  }
  if (inherits(type, "ellmer::TypeArray")) {
    if (is.data.frame(value)) {
      if (!inherits(type@items, "ellmer::TypeObject")) {
        abort_value("{context} must be an array, not a data frame")
      }
      for (index in seq_len(nrow(value))) {
        record <- flex_data_frame_object_row(
          value,
          index,
          type@items,
          paste0(context, "[[", index, "]]"),
          class,
          kind
        )
        flex_validate_runtime_value(
          record,
          type@items,
          paste0(context, "[[", index, "]]"),
          class,
          kind = kind
        )
      }
      return(invisible(NULL))
    }
    if (
      !(is.atomic(value) || is.list(value)) ||
        (!is.null(names(value)) && any(nzchar(names(value))))
    ) {
      abort_value("{context} must be an unnamed array")
    }
    for (index in seq_along(value)) {
      flex_validate_runtime_value(
        value[[index]],
        type@items,
        paste0(context, "[[", index, "]]"),
        class,
        kind = kind
      )
    }
    return(invisible(NULL))
  }
  if (inherits(type, "ellmer::TypeObject")) {
    if (!is.list(value) || is.data.frame(value) || is.null(names(value))) {
      abort_value("{context} must be a named object")
    }
    fields <- names(value)
    if (!all(nzchar(fields)) || anyDuplicated(fields)) {
      abort_value("{context} must have unique, non-empty field names")
    }
    schema <- ellmer_object_fields(type, fields)
    properties <- schema$properties
    missing <- schema$missing
    if (length(missing) > 0L) {
      abort_value(
        "{context} omitted required fields: {.field {missing}}",
        missing = missing
      )
    }
    extra <- schema$extra
    if (length(extra) > 0L && !isTRUE(type@additional_properties)) {
      abort_value(
        "{context} included unknown fields: {.field {extra}}",
        extra = extra
      )
    }
    for (field in intersect(names(properties), fields)) {
      flex_validate_runtime_value(
        value[[field]],
        properties[[field]],
        paste0(context, "$", field),
        class,
        kind = kind
      )
    }
    return(invisible(NULL))
  }

  abort_value("{context} uses an unsupported runtime type")
}

flex_validate_output_record <- function(
  value,
  output_types,
  context,
  class,
  scalar = TRUE
) {
  fields <- names(output_types)
  if (scalar && length(fields) == 1L) {
    value <- stats::setNames(list(value), fields)
  } else if (
    scalar &&
      length(fields) == 0L &&
      (is.null(value) || (is.list(value) && length(value) == 0L))
  ) {
    value <- stats::setNames(list(), character())
  }
  if (!is.list(value) || is.null(names(value))) {
    flex_output_abort(
      "{context} must be a named output record",
      class = class
    )
  }
  actual <- names(value)
  if (!all(nzchar(actual)) || anyDuplicated(actual)) {
    flex_output_abort(
      "{context} must have unique, non-empty output names",
      class = class
    )
  }
  required_fields <- fields[vapply(
    output_types,
    function(type) isTRUE(type@required),
    logical(1)
  )]
  missing <- setdiff(required_fields, actual)
  extra <- setdiff(actual, fields)
  if (length(missing) > 0L || length(extra) > 0L) {
    messages <- c("{context} does not match its declared output fields")
    if (length(missing) > 0L) {
      messages <- c(messages, "x" = "Missing required: {.field {missing}}.")
    }
    if (length(extra) > 0L) {
      messages <- c(messages, "x" = "Unknown: {.field {extra}}.")
    }
    flex_output_abort(messages, class = class)
  }
  present <- intersect(fields, actual)
  value <- value[present]
  for (field in present) {
    flex_validate_runtime_value(
      value[[field]],
      output_types[[field]],
      paste0(context, "$", field),
      class
    )
  }
  value
}

flex_output_record <- function(value, output_types, step_name, output_type) {
  context <- paste0("Flex step ", step_name, " output")
  value <- flex_strip_ignored_runtime_values(
    value,
    output_type,
    context,
    class = "dsprrr_flex_step_output_error"
  )
  flex_validate_output_record(
    value,
    output_types,
    context = context,
    class = "dsprrr_flex_step_output_error",
    scalar = !inherits(output_type, "ellmer::TypeObject")
  )
}


ellmer_object_fields <- function(type, fields) {
  props <- type@properties
  props <- props[!vapply(props, inherits, logical(1), "ellmer::TypeIgnore")]
  required <- names(props)[vapply(
    props,
    function(spec) isTRUE(spec@required),
    logical(1)
  )]
  list(
    properties = props,
    missing = setdiff(required, fields),
    present = intersect(names(props), fields),
    extra = setdiff(fields, names(props))
  )
}

#' Coerce a value to an ellmer type when practical
#' @noRd
coerce_ellmer_value <- function(value, type_spec, path, abort) {
  if (is.null(type_spec)) {
    return(value)
  }

  required <- tryCatch(isTRUE(type_spec@required), error = function(e) TRUE)
  if (is.null(value)) {
    if (!required) {
      return(NULL)
    }
    abort(path, "a non-null value", value)
  }

  if (inherits(type_spec, "ellmer::TypeBasic")) {
    type_name <- type_spec@type
    if (identical(type_name, "string")) {
      if (!is.atomic(value) || length(value) != 1L || is.na(value)) {
        abort(path, "one string", value)
      }
      return(as.character(value))
    }
    if (identical(type_name, "number")) {
      if (!is.atomic(value) || is.logical(value) || length(value) != 1L) {
        abort(path, "one finite number", value)
      }
      candidate <- suppressWarnings(as.numeric(value))
      if (
        length(candidate) != 1L || is.na(candidate) || !is.finite(candidate)
      ) {
        abort(path, "one finite number", value)
      }
      return(candidate)
    }
    if (identical(type_name, "integer")) {
      if (!is.atomic(value) || is.logical(value) || length(value) != 1L) {
        abort(path, "one integer", value)
      }
      candidate <- suppressWarnings(as.numeric(value))
      valid <- length(candidate) == 1L &&
        !is.na(candidate) &&
        is.finite(candidate) &&
        candidate == floor(candidate) &&
        abs(candidate) <= .Machine$integer.max
      if (!valid) {
        abort(path, "one integer", value)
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
      abort(path, "TRUE or FALSE", value)
    }
    return(value)
  }

  if (inherits(type_spec, "ellmer::TypeEnum")) {
    allowed <- as.character(type_spec@values)
    if (!is.atomic(value) || length(value) != 1L || is.na(value)) {
      abort(path, "one allowed enum value", value)
    }
    candidate <- as.character(value)
    if (candidate %in% allowed) {
      return(candidate)
    }
    case_match <- match(tolower(candidate), tolower(allowed))
    if (!is.na(case_match)) {
      return(allowed[[case_match]])
    }
    abort(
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
        coerce_ellmer_value(
          items[[index]],
          type_spec@items,
          path = paste0(path, "[[", index, "]]"),
          abort = abort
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
      abort(path, "a named object", value)
    }
    fields <- ellmer_object_fields(type_spec, names(value))
    properties <- fields$properties
    missing <- fields$missing
    extra <- fields$extra
    if (length(missing) > 0L) {
      abort(
        path,
        paste0("an object containing ", paste(missing, collapse = ", ")),
        value
      )
    }
    if (length(extra) > 0L && !isTRUE(type_spec@additional_properties)) {
      abort(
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
      field <- coerce_ellmer_value(
        value[[name]],
        properties[[name]],
        path = paste0(path, "$", name),
        abort = abort
      )
      normalized[name] <- list(field)
    }
    normalized
  } else {
    value
  }
}
