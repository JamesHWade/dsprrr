#' Edit, add or delete fields in a signature
#'
#' `with_updated_fields()` edits existing fields. The other functions insert
#' a field at the start or end of the inputs or outputs, or remove one field.
#' All return a new signature and leave the original unchanged.
#'
#' @param .signature,x A signature from [signature()] or a signature string.
#' @param ... One named list of changes per field. Supply a `description`
#'   (a string or `NULL`), a `type` (an ellmer type or a label accepted by
#'   [input()]), or a logical `required` flag. For inputs you can also change
#'   existing extra metadata by name.
#' @param field An [input()] specification.
#' @param name A field name. Inputs and outputs share one namespace.
#' @param type An ellmer type for a new output.
#'
#' @details
#' Replacing a type keeps its existing required flag unless you also supply
#' `required`. A replacement without a description inherits the old one.
#' For inputs, `description` sets the prompt label. Setting the input type
#' explicitly enables type checking.
#'
#' A bare output can be edited as `answer`. Adding a second output wraps
#' the original type in an object under that name. You must keep at least
#' one output, and at least one input unless you provide instructions.
#'
#' @return A new signature.
#' @family signatures
#' @export
#' @examples
#' sig <- signature("text -> title")
#' with_updated_fields(sig, title = list(description = "A short title"))
#' sig |>
#'   prepend_input(input("language")) |>
#'   append_output("confidence", ellmer::type_number()) |>
#'   delete_field("language")
with_updated_fields <- function(.signature, ...) {
  sig <- signature_transform_input(.signature, ".signature")
  updates <- rlang::list2(...)
  if (!length(updates)) {
    return(sig)
  }
  if (!rlang::is_named(updates) || anyDuplicated(names(updates))) {
    signature_field_error("Name each field to update exactly once.")
  }

  inputs <- sig@inputs
  output <- sig@output_type
  input_names <- get_input_names(sig)
  output_names <- signature_output_field_names(output)
  for (name in names(updates)) {
    update <- updates[[name]]
    if (
      !is.list(update) ||
        !rlang::is_named(update) ||
        anyDuplicated(names(update))
    ) {
      signature_field_error(
        "Supply a named list of changes for {.field {name}}."
      )
    }
    index <- match(name, input_names)
    if (!is.na(index)) {
      inputs[[index]] <- update_signature_input(inputs[[index]], update)
    } else if (!name %in% output_names) {
      signature_field_error("Unknown signature field {.field {name}}.")
    } else if (length(output_field_names(output))) {
      properties <- output@properties
      properties[[name]] <- update_signature_type(properties[[name]], update)
      output@properties <- properties
    } else {
      output <- update_signature_type(output, update)
    }
  }

  Signature(
    inputs = inputs,
    output_type = output,
    instructions = sig@instructions
  )
}

#' @rdname with_updated_fields
#' @export
append_input <- function(x, field) {
  insert_signature_input(x, field, prepend = FALSE)
}

#' @rdname with_updated_fields
#' @export
prepend_input <- function(x, field) {
  insert_signature_input(x, field, prepend = TRUE)
}

#' @rdname with_updated_fields
#' @export
append_output <- function(x, name, type) {
  insert_signature_output(x, name, type, prepend = FALSE)
}

#' @rdname with_updated_fields
#' @export
prepend_output <- function(x, name, type) {
  insert_signature_output(x, name, type, prepend = TRUE)
}

#' @rdname with_updated_fields
#' @export
delete_field <- function(x, name) {
  sig <- signature_transform_input(x)
  check_signature_field_name(name)
  index <- match(name, get_input_names(sig))
  if (!is.na(index)) {
    if (length(sig@inputs) == 1L && !nzchar(sig@instructions)) {
      signature_field_error("Keep an input or supply signature instructions.")
    }
    sig@inputs <- sig@inputs[-index]
    return(sig)
  }

  output <- sig@output_type
  fields <- signature_output_field_names(output)
  if (!name %in% fields) {
    signature_field_error("Unknown signature field {.field {name}}.")
  }
  if (length(fields) == 1L) {
    signature_field_error("Cannot delete the last output field.")
  }
  properties <- output@properties
  properties[[name]] <- NULL
  output@properties <- properties
  sig@output_type <- output
  sig
}

signature_field_error <- function(message) {
  cli::cli_abort(
    message,
    class = c(
      "dsprrr_signature_field_error",
      "dsprrr_signature_transform_error"
    ),
    .envir = rlang::caller_env()
  )
}

check_signature_field_name <- function(name, sig = NULL) {
  if (!valid_signature_field_name(name)) {
    signature_field_error("Supply a valid R field name.")
  }
  if (
    !is.null(sig) &&
      name %in%
        c(get_input_names(sig), signature_output_field_names(sig@output_type))
  ) {
    signature_field_error("Field {.field {name}} already exists.")
  }
}

update_signature_type <- function(type, update) {
  unknown <- setdiff(names(update), c("type", "description", "required"))
  if (length(unknown)) {
    signature_field_error("Unknown field metadata {.val {unknown}}.")
  }
  if ("type" %in% names(update)) {
    old <- type
    if (
      !is_ellmer_type(update$type) &&
        !(rlang::is_string(update$type) &&
          update$type %in% canonical_input_types())
    ) {
      signature_field_error(
        "Use an ellmer type or a type label accepted by {.fn input}."
      )
    }
    type <- normalize_input_type(update$type, old@description)
    type@required <- old@required
    if (is.null(type@description)) {
      type@description <- old@description
    }
  }
  if ("description" %in% names(update)) {
    if (!is.null(update$description) && !rlang::is_string(update$description)) {
      signature_field_error(
        "Supply a single description string or {.code NULL}."
      )
    }
    type@description <- update$description
  }
  if ("required" %in% names(update)) {
    if (!rlang::is_bool(update$required)) {
      signature_field_error(
        "Supply {.code TRUE} or {.code FALSE} for {.arg required}."
      )
    }
    type@required <- update$required
  }
  type
}

update_signature_input <- function(field, update) {
  extra <- setdiff(
    names(field),
    c("name", "type", "description", "required", ".type_explicit")
  )
  metadata <- intersect(names(update), extra)
  field[metadata] <- update[metadata]
  update[metadata] <- NULL

  type <- update_signature_type(field$type, update)
  if ("description" %in% names(update)) {
    field["description"] <- update["description"]
    # An explicitly supplied type can carry its own schema description.
    if (isTRUE(field$.type_explicit) && !"type" %in% names(update)) {
      type@description <- field$type@description
    }
  }
  if ("type" %in% names(update)) {
    field$.type_explicit <- TRUE
  }
  field$type <- type
  field
}

insert_signature_input <- function(x, field, prepend) {
  sig <- signature_transform_input(x)
  if (!is_dsprrr_input(field) || !is_ellmer_type(field$type)) {
    signature_field_error("Create the input field with {.fn input}.")
  }
  check_signature_field_name(field$name, sig)
  sig@inputs <- append(
    sig@inputs,
    list(field),
    after = if (prepend) 0L else length(sig@inputs)
  )
  sig
}

insert_signature_output <- function(x, name, type, prepend) {
  sig <- signature_transform_input(x)
  check_signature_field_name(name, sig)
  if (!is_ellmer_type(type)) {
    signature_field_error("Supply an ellmer type for the new output.")
  }
  output <- sig@output_type
  if (!length(output_field_names(output))) {
    output <- ellmer::type_object(answer = output)
  }
  fields <- output@properties
  output@properties <- append(
    fields,
    rlang::set_names(list(type), name),
    after = if (prepend) 0L else length(fields)
  )
  sig@output_type <- output
  sig
}
