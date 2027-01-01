# The parsed type of the only output field
parsed_output <- function(type) {
  sig <- parse_signature(paste("q -> field:", type))
  expect_named(sig@output_type@properties, "field")
  sig@output_type@properties$field
}

test_that("parse_signature handles simple input -> output", {
  sig <- parse_signature("text -> sentiment")

  expect_s7_class(sig, Signature)
  expect_length(sig@inputs, 1)
  expect_equal(sig@inputs[[1]]$name, "text")
  expect_identical(
    sig@output_type,
    ellmer::type_object(sentiment = ellmer::type_string())
  )
})

test_that("parse_signature handles multiple inputs", {
  sig <- parse_signature("context, question -> answer")

  expect_length(sig@inputs, 2)
  expect_equal(sig@inputs[[1]]$name, "context")
  expect_equal(sig@inputs[[2]]$name, "question")
})

test_that("parse_signature marks only annotated input types explicit", {
  sig <- parse_signature("context, age: integer -> answer")

  expect_false(sig@inputs[[1]]$.type_explicit)
  expect_true(sig@inputs[[2]]$.type_explicit)
})

test_that("parse_signature handles output type annotations", {
  expect_identical(parsed_output("float"), ellmer::type_number())
  expect_identical(
    parsed_output("enum('positive', 'negative', 'neutral')"),
    ellmer::type_enum(c("positive", "negative", "neutral"))
  )
  # Length bounds are accepted but not part of the type
  expect_identical(parsed_output("string[50, 200]"), ellmer::type_string())
})

test_that("parse_signature handles Literal notation", {
  expect_identical(
    parsed_output("Literal['a', 'b', 'c']"),
    ellmer::type_enum(c("a", "b", "c"))
  )
})

test_that("parse_signature handles array types", {
  strings <- ellmer::type_array(ellmer::type_string())
  expect_identical(parsed_output("array(string)"), strings)
  expect_identical(parsed_output("list[string]"), strings)
  expect_identical(parsed_output("string[]"), strings)
  expect_identical(
    parsed_output("list[int]"),
    ellmer::type_array(ellmer::type_integer())
  )
})

test_that("parse_signature handles numeric bounds", {
  # Bounds are accepted but not part of the type
  expect_identical(parsed_output("number[0, 100]"), ellmer::type_number())
  expect_identical(parsed_output("float(0, 1)"), ellmer::type_number())
})

test_that("parse_signature accepts instructions", {
  sig <- parse_signature(
    "text -> summary",
    instructions = "Summarize the key points"
  )

  expect_equal(sig@instructions, "Summarize the key points")
})


test_that("signature() constructor handles string notation", {
  sig <- signature("text -> sentiment: enum('positive', 'negative')")

  expect_s7_class(sig, Signature)
  expect_length(sig@inputs, 1)
  expect_identical(
    sig@output_type@properties$sentiment,
    ellmer::type_enum(c("positive", "negative"))
  )
})

test_that("signature() constructor still handles explicit notation", {
  sig <- signature(
    inputs = list(
      input("text", "string", "Text to analyze")
    ),
    output_type = ellmer::type_string(),
    instructions = "Analyze the text"
  )

  expect_s7_class(sig, Signature)
  expect_length(sig@inputs, 1)
  expect_equal(sig@inputs[[1]]$name, "text")
})

test_that("parse_signature accepts a signature without inputs", {
  sig <- parse_signature(" -> output", instructions = "Generate output")

  expect_length(sig@inputs, 0)
  expect_named(sig@output_type@properties, "output")
})

test_that("parse_enum_values handles various formats", {
  # Single quotes
  values1 <- parse_enum_values("'a', 'b', 'c'")
  expect_equal(values1, c("a", "b", "c"))

  # Double quotes
  values2 <- parse_enum_values('"x", "y", "z"')
  expect_equal(values2, c("x", "y", "z"))

  # No quotes
  values3 <- parse_enum_values("positive, negative, neutral")
  expect_equal(values3, c("positive", "negative", "neutral"))

  # Mixed spacing
  values4 <- parse_enum_values("  'a' ,  'b',   'c'  ")
  expect_equal(values4, c("a", "b", "c"))
})

test_that("parse_enum_values preserves quoted values", {
  values <- parse_enum_values("'Red, BLUE', \"O'Reilly\", '[x, Y]'")

  expect_identical(values, c("Red, BLUE", "O'Reilly", "[x, Y]"))

  sig <- parse_signature(
    "text -> label: enum('Red, BLUE', \"O'Reilly\", '[x, Y]')"
  )
  expect_identical(
    sig@output_type@properties$label@values,
    values
  )
})


test_that("multiple output fields parse correctly", {
  # Simple multiple outputs
  sig1 <- parse_signature("question -> answer, confidence")
  expect_named(sig1@output_type@properties, c("answer", "confidence"))

  # Multiple outputs with types
  sig2 <- parse_signature("text -> sentiment: string, confidence: float")
  expect_identical(
    sig2@output_type,
    ellmer::type_object(
      sentiment = ellmer::type_string(),
      confidence = ellmer::type_number()
    )
  )

  dotted <- parse_signature(
    "question -> first: string, second.field: number"
  )
  expect_identical(
    names(dotted@output_type@properties),
    c("first", "second.field")
  )

  colon_values <- parse_signature(
    "question -> link: enum('http://a', '12:30'), note: string"
  )
  expect_identical(
    colon_values@output_type@properties$link@values,
    c("http://a", "12:30")
  )

  # Multiple outputs with complex types
  sig3 <- parse_signature(
    "question, choices: list[string] -> reasoning: string, selection: int"
  )
  expect_length(sig3@inputs, 2)
  expect_identical(
    sig3@inputs[[2]]$type,
    ellmer::type_array(ellmer::type_string())
  )
  expect_identical(
    sig3@output_type,
    ellmer::type_object(
      reasoning = ellmer::type_string(),
      selection = ellmer::type_integer()
    )
  )
})

test_that("Optional and Union types parse correctly", {
  expect_identical(
    parsed_output("Optional[string]"),
    ellmer::type_string(required = FALSE)
  )

  # Unions are simplified to their first type
  expect_warning(
    union <- parsed_output("Union[int, string]"),
    "Union types not fully supported"
  )
  expect_identical(union, ellmer::type_integer())
})

test_that("dict types parse correctly", {
  open_object <- ellmer::TypeObject(additional_properties = TRUE)
  expect_identical(parsed_output("dict[string, string]"), open_object)
  expect_identical(parsed_output("dictionary[str, list[str]]"), open_object)
})

test_that("complex nested types parse correctly", {
  open_object <- ellmer::TypeObject(additional_properties = TRUE)
  expect_identical(
    parsed_output("list[dict[str, str]]"),
    ellmer::type_array(open_object)
  )

  # Nested structures in multiple outputs
  sig <- parse_signature(
    "doc -> title: string, sections: list[string], metadata: dict[str, str]"
  )
  expect_identical(
    sig@output_type,
    ellmer::type_object(
      title = ellmer::type_string(),
      sections = ellmer::type_array(ellmer::type_string()),
      metadata = open_object
    )
  )
})

# ============================================================================
# Error Handling Tests
# ============================================================================

test_that("parse_signature errors on non-string input", {
  expect_error(
    parse_signature(123),
    "must be a single character string"
  )

  expect_error(
    parse_signature(c("a -> b", "c -> d")),
    "must be a single character string"
  )
  expect_error(
    parse_signature(NA_character_),
    "must be a single character string"
  )
})

test_that("parse_signature validates instructions before generating defaults", {
  for (instructions in list(NA_character_, character(), c("one", "two"))) {
    expect_error(
      parse_signature("question -> answer", instructions = instructions),
      class = "dsprrr_signature_instruction_error"
    )
  }
})

test_that("parse_signature errors on empty string", {
  expect_error(
    parse_signature(""),
    "cannot be empty"
  )

  expect_error(
    parse_signature("   "),
    "cannot be empty"
  )
})

test_that("parse_signature detects wrong arrow types", {
  # Fat arrow
  expect_error(
    parse_signature("text => sentiment"),
    "Use.*->.*not.*=>"
  )

  # Double dash arrow
  expect_error(
    parse_signature("text --> sentiment"),
    "Use.*->.*not.*-->"
  )

  # Left arrow
  expect_error(
    parse_signature("text <- sentiment"),
    "Use.*->.*not.*<-"
  )
})

test_that("parse_signature suggests fix for missing arrow", {
  expect_error(parse_signature("text sentiment"), "Missing.*->.*separator")

  # Two words without arrow
  expect_error(
    parse_signature("question answer"),
    "Did you mean.*question -> answer"
  )

  # Multiple words without arrow
  expect_error(
    parse_signature("context question answer"),
    "Did you mean"
  )
})

test_that("parse_signature errors on multiple arrows", {
  expect_error(
    parse_signature("a -> b -> c"),
    "Multiple.*separators"
  )
})

# ============================================================================
# Helper Function Tests
# ============================================================================

test_that("detect_arrow_mistake identifies common mistakes", {
  # Fat arrow
  result <- dsprrr:::detect_arrow_mistake("text => output")
  expect_false(is.null(result))
  expect_equal(result$corrected, "text -> output")

  # Double dash
  result <- dsprrr:::detect_arrow_mistake("text --> output")
  expect_false(is.null(result))
  expect_equal(result$corrected, "text -> output")

  # Correct arrow returns NULL
  result <- dsprrr:::detect_arrow_mistake("text -> output")
  expect_null(result)
})

test_that("suggest_signature_fix provides helpful suggestions", {
  # Two words
  result <- dsprrr:::suggest_signature_fix("question answer")
  expect_match(result, "question -> answer")

  # Single word
  result <- dsprrr:::suggest_signature_fix("question")
  expect_match(result, "->")
})

test_that("unknown / misspelled types raise an error instead of silently becoming strings (dsprrr-47p)", {
  # Regression: validate_type_string() existed but was never called, so typo'd
  # types silently fell through to the type_string() default.
  expect_error(parse_signature("question -> answer: interger"), "Unknown type")
  expect_error(
    parse_signature("question -> answer: frobnicate"),
    "Unknown type"
  )
  expect_error(parse_signature("question -> answer: numbr"), "Unknown type")

  # The error suggests the closest valid type.
  expect_error(parse_signature("q -> a: integ"), "Did you mean")
})

test_that("valid types still parse after type validation is wired in", {
  expect_identical(parsed_output("string"), ellmer::type_string())
  expect_identical(parsed_output("integer"), ellmer::type_integer())
  expect_identical(parsed_output("number"), ellmer::type_number())
  expect_identical(parsed_output("boolean"), ellmer::type_boolean())
  # Python-style aliases remain valid.
  expect_identical(parsed_output("str"), ellmer::type_string())
  expect_identical(parsed_output("int"), ellmer::type_integer())
})
