test_that("with_updated_fields edits existing fields without rebuilding the schema", {
  nested <- ellmer::type_object(
    inner = ellmer::type_integer("Nested value"),
    .description = "Nested schema"
  )
  output <- ellmer::type_object(
    title = ellmer::type_string("Original title", required = FALSE),
    payload = nested,
    .description = "Output envelope",
    .required = FALSE
  )
  output@additional_properties <- TRUE
  sig <- Signature(
    inputs = list(
      input(
        "question",
        type = ellmer::type_enum(c("short", "long")),
        description = "Question"
      )
    ),
    output_type = output,
    instructions = "Use the schema."
  )

  edited <- with_updated_fields(
    sig,
    question = list(description = "Question to answer"),
    title = list(description = "New title")
  )

  expect_identical(edited@instructions, sig@instructions)
  expect_identical(
    vapply(edited@inputs, `[[`, character(1), "name"),
    "question"
  )
  expect_identical(edited@inputs[[1]]$.type_explicit, TRUE)
  expect_identical(edited@inputs[[1]]$description, "Question to answer")
  expect_identical(edited@inputs[[1]]$type@values, c("short", "long"))
  expect_identical(
    edited@output_type@properties$title@description,
    "New title"
  )
  expect_identical(edited@output_type@properties$title@required, FALSE)
  expect_identical(edited@output_type@properties$payload, nested)
  expect_identical(edited@output_type@description, "Output envelope")
  expect_identical(edited@output_type@required, FALSE)
  expect_identical(edited@output_type@additional_properties, TRUE)
  expect_identical(
    sig@output_type@properties$title@description,
    "Original title"
  )
  expect_identical(sig@inputs[[1]]$description, "Question")
})

test_that("scalar output updates remain scalar", {
  sig <- Signature(
    inputs = list(input("question")),
    output_type = ellmer::type_number("Original score", required = FALSE),
    instructions = "Return a score."
  )

  edited <- with_updated_fields(
    sig,
    answer = list(description = "Updated score")
  )

  expect_s3_class(edited@output_type, "ellmer::TypeBasic")
  expect_identical(edited@output_type@type, "number")
  expect_identical(edited@output_type@description, "Updated score")
  expect_identical(edited@output_type@required, FALSE)

  changed_type <- with_updated_fields(
    sig,
    answer = list(type = "string")
  )
  expect_identical(changed_type@output_type@type, "string")
  expect_identical(changed_type@output_type@description, "Original score")
  expect_identical(changed_type@output_type@required, FALSE)
})

test_that("input and output fields can be inserted in either position", {
  sig <- signature("first, second -> first_result, second_result")
  inputs_at_end <- append_input(sig, input("third", type = "integer"))
  inputs_at_start <- prepend_input(sig, input("zero"))
  outputs_at_end <- append_output(
    sig,
    "third_result",
    ellmer::type_boolean()
  )
  outputs_at_start <- prepend_output(
    sig,
    "zero_result",
    ellmer::type_string()
  )

  expect_identical(
    vapply(inputs_at_end@inputs, `[[`, character(1), "name"),
    c("first", "second", "third")
  )
  expect_identical(
    vapply(inputs_at_start@inputs, `[[`, character(1), "name"),
    c("zero", "first", "second")
  )
  expect_identical(
    names(outputs_at_end@output_type@properties),
    c("first_result", "second_result", "third_result")
  )
  expect_identical(
    names(outputs_at_start@output_type@properties),
    c("zero_result", "first_result", "second_result")
  )
})

test_that("adding an output to a scalar preserves the answer convention", {
  sig <- Signature(
    inputs = list(input("question")),
    output_type = ellmer::type_string("Original answer", required = FALSE),
    instructions = "Return an answer."
  )

  appended <- append_output(sig, "confidence", ellmer::type_number())
  prepended <- prepend_output(sig, "reason", ellmer::type_string())

  expect_identical(
    names(appended@output_type@properties),
    c("answer", "confidence")
  )
  expect_identical(
    appended@output_type@properties$answer@description,
    "Original answer"
  )
  expect_identical(appended@output_type@properties$answer@required, FALSE)
  expect_identical(
    names(prepended@output_type@properties),
    c("reason", "answer")
  )
  expect_identical(
    prepended@output_type@properties$answer@description,
    "Original answer"
  )
})

test_that("field edits reject duplicates, typos, and renames", {
  sig <- signature("question -> answer")

  expect_error(
    with_updated_fields(sig, typo = list(description = "ignored")),
    class = "dsprrr_signature_transform_error"
  )
  expect_error(
    with_updated_fields(sig, answer = list(name = "renamed")),
    class = "dsprrr_signature_transform_error"
  )
  expect_error(
    append_input(sig, input("question")),
    class = "dsprrr_signature_transform_error"
  )
  expect_error(
    append_output(sig, "answer", ellmer::type_string()),
    class = "dsprrr_signature_transform_error"
  )
})

test_that("delete_field preserves order and never removes the last output", {
  sig <- signature("first, second -> first_result, second_result")

  edited <- delete_field(delete_field(sig, "first"), "second_result")
  expect_identical(
    vapply(edited@inputs, `[[`, character(1), "name"),
    "second"
  )
  expect_identical(names(edited@output_type@properties), "first_result")
  expect_error(
    delete_field(edited, "first_result"),
    class = "dsprrr_signature_transform_error"
  )
  expect_error(
    delete_field(edited, "missing"),
    class = "dsprrr_signature_transform_error"
  )

  one_input <- Signature(
    inputs = list(input("question")),
    output_type = ellmer::type_string(),
    instructions = ""
  )
  expect_error(
    delete_field(one_input, "question"),
    class = "dsprrr_signature_transform_error"
  )

  described <- with_instructions(one_input, "Answer the question.")
  expect_length(delete_field(described, "question")@inputs, 0L)
})

test_that("updates preserve named input metadata and explicit validation", {
  sig <- signature(
    inputs = list(input("x", tag = "primary", source = "form")),
    output_type = ellmer::type_object(y = ellmer::type_integer())
  )
  changed <- with_updated_fields(
    sig,
    x = list(type = "number", tag = "edited", description = "Value"),
    y = list(required = FALSE)
  )
  field <- changed@inputs[[1]]
  expect_identical(field$tag, "edited")
  expect_identical(field$source, "form")
  expect_identical(field$type@type, "number")
  expect_true(field$.type_explicit)
  expect_false(changed@output_type@properties$y@required)
  expect_identical(sig@inputs[[1]]$tag, "primary")
  expect_false(sig@inputs[[1]]$.type_explicit)

  cleared <- with_updated_fields(changed, x = list(description = NULL))
  expect_true("description" %in% names(cleared@inputs[[1]]))
  expect_null(cleared@inputs[[1]]$description)
  expect_true(signature_equal(
    sig,
    delete_field(append_input(sig, input("z")), "z")
  ))
})

test_that("invalid field changes fail before constructing an edited signature", {
  sig <- signature("x -> y")
  for (bad in list(
    list(descriptin = "typo"),
    list(type = "unknown"),
    list(required = NA),
    list(description = c("a", "b")),
    list(.type_explicit = FALSE),
    rlang::set_names(list("string", "array"), c("type", "type")),
    "not a list"
  )) {
    expect_error(
      with_updated_fields(sig, x = bad),
      class = "dsprrr_signature_field_error"
    )
  }
  expect_error(
    append_input(sig, input("y")),
    class = "dsprrr_signature_field_error"
  )
  expect_error(
    prepend_output(sig, "x", ellmer::type_number()),
    class = "dsprrr_signature_field_error"
  )
  expect_error(
    append_input(sig, input("bad name")),
    class = "dsprrr_signature_field_error"
  )
  repeated <- rlang::set_names(
    list(list(required = FALSE), list(type = "string")),
    c("y", "y")
  )
  expect_error(
    with_updated_fields(sig, !!!repeated),
    class = "dsprrr_signature_field_error"
  )
})
