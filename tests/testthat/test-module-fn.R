test_that("module_fn creates callable modules that run and evaluate", {
  mod <- module_fn(
    "text -> answer",
    function(text, ...) {
      list(answer = paste("Echo:", text))
    },
    name = "echoer"
  )

  expect_s3_class(mod, "FnModule")
  expect_equal(mod$config$name, "echoer")
  expect_equal(run(mod, text = "hello")$answer, "Echo: hello")

  eval <- evaluate(
    mod,
    data = data.frame(text = c("a", "b"), answer = c("Echo: a", "Echo: b")),
    metric = function(prediction, expected_row) {
      identical(prediction$answer, expected_row$answer[[1]])
    }
  )

  expect_s3_class(eval, "dsprrr_evaluation")
  expect_equal(eval$mean_score, 1)
})

test_that("module_fn accepts scalar returns for single-field signatures", {
  mod <- module_fn("text -> answer", function(text) paste("Echo:", text))

  expect_equal(run(mod, text = "hi"), list(answer = "Echo: hi"))
})

test_that("module_fn captures metadata from .metadata", {
  mod <- module_fn(
    "text -> answer",
    function(text, ...) {
      list(answer = text, .metadata = list(source = "test"))
    }
  )

  result <- run(mod, text = "hi", .return_format = "structured")

  expect_equal(result$output$answer, "hi")
  expect_equal(result$metadata$source, "test")
  expect_true(is.numeric(result$metadata$latency_ms))
})

test_that("module_fn validates missing and extra output fields", {
  missing <- module_fn("text -> answer, confidence: number", function(text) {
    list(answer = text)
  })
  expect_error(
    run(missing, text = "hi"),
    "missing required output fields"
  )

  extra <- module_fn("text -> answer", function(text) {
    list(answer = text, extra = TRUE)
  })
  expect_error(
    run(extra, text = "hi"),
    "unknown output fields"
  )
})

test_that("module_fn validates basic output types", {
  mod <- module_fn("text -> confidence: number", function(text) {
    list(confidence = "high")
  })

  expect_error(
    run(mod, text = "hi"),
    "wrong type"
  )
})

test_that("module_fn objects do not support optimization", {
  mod <- module_fn("text -> answer", function(text) list(answer = text))

  expect_error(
    compile(
      mod,
      LabeledFewShot(),
      data.frame(text = "hi", answer = "hi")
    ),
    "do not support optimization"
  )
})

test_that("module_fn validates its arguments", {
  expect_error(
    module_fn(123, function(text) list(answer = text)),
    "must be a Signature"
  )
  expect_error(
    module_fn("text -> answer", "not a function"),
    "must be a function"
  )
  expect_error(
    module_fn(
      "text -> answer",
      function(text) list(answer = text),
      config = "bad"
    ),
    "must be a list"
  )
})

test_that("FnModule$forward rejects multi-row data frames", {
  mod <- module_fn("text -> answer", function(text) list(answer = text))

  expect_error(
    mod$forward(data.frame(text = c("a", "b"))),
    "single row"
  )
})

test_that("module_fn validates scalar return for multi-field signature", {
  mod <- module_fn(
    "text -> answer, confidence: number",
    function(text) "just a string"
  )

  expect_error(
    run(mod, text = "hi"),
    "scalar for a multi-field signature"
  )
})

test_that("module_fn validates .metadata is a list", {
  mod <- module_fn(
    "text -> answer",
    function(text) list(answer = text, .metadata = "not a list")
  )

  expect_error(
    run(mod, text = "hi"),
    "must be a list when supplied"
  )
})

test_that("module_fn validates enum, array, and object output types", {
  enum_mod <- module_fn(
    "text -> label: enum('yes', 'no')",
    function(text) list(label = "maybe")
  )
  expect_error(run(enum_mod, text = "hi"), "outside the enum")

  array_mod <- module_fn(
    "text -> tags: array(string)",
    function(text) list(tags = list(1L, 2L))
  )
  expect_error(run(array_mod, text = "hi"), "wrong type")

  object_mod <- module_fn(
    "text -> answer",
    function(text) list(answer = list(complex = "structure"))
  )
  expect_error(run(object_mod, text = "hi"), "wrong type")
})

test_that("module_fn allows optional output fields to be omitted", {
  sig <- Signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      answer = ellmer::type_string(),
      rationale = ellmer::type_string(required = FALSE)
    )
  )

  # Omitting the optional field is allowed.
  mod <- module_fn(sig, function(text) list(answer = "hi"))
  result <- run(mod, text = "anything")
  expect_equal(result$answer, "hi")
  expect_false("rationale" %in% names(result))

  # Supplying the optional field still validates and preserves it.
  mod2 <- module_fn(
    sig,
    function(text) list(answer = "hi", rationale = "because")
  )
  result2 <- run(mod2, text = "anything")
  expect_equal(result2$rationale, "because")

  # A missing *required* field still aborts.
  mod3 <- module_fn(sig, function(text) list(rationale = "only optional"))
  expect_error(run(mod3, text = "anything"), "missing required output fields")
})

test_that("FnModule supports deepcopy and eval_program without mutating original traces", {
  add_one <- module_fn(
    "x -> answer",
    function(x) list(answer = as.character(as.numeric(x) + 1))
  )
  dataset <- data.frame(x = c("1", "2"), answer = c("2", "3"))

  eval_res <- eval_program(
    add_one,
    dataset,
    metric = metric_exact_match(field = "answer")
  )

  expect_equal(eval_res@mean_score, 1)
  expect_identical(eval_res@n_evaluated, 2L)
  expect_identical(eval_res@provider_calls, 0L)
  expect_false(eval_res@provider_usage_unknown)
  expect_identical(length(add_one$state$traces), 0L)
})

test_that("provider-free function steps preserve pipeline call counts", {
  prepare <- module_fn("text -> word", function(text) {
    list(word = text, .metadata = list(source = "rule"))
  })
  result <- run(prepare, text = "a", .return_format = "structured")
  expect_null(result$metadata$model)
  expect_identical(result$metadata$provider_calls, 0L)
  expect_identical(prepare$state$traces[[1L]]$model, NA_character_)

  lookup <- module_fn("word -> answer", function(word) {
    list(answer = word, .metadata = list(model = "test", provider_calls = 1L))
  })
  evaluated <- eval_program(
    pipeline(prepare, lookup),
    data.frame(text = c("a", "b"), answer = c("a", "b")),
    metric_exact_match(field = "answer"),
    .cache = FALSE
  )
  expect_identical(evaluated@provider_calls, 2L)
  expect_false(evaluated@provider_usage_unknown)
})

test_that("function modules need both token counts to infer a total", {
  with_prompt_history({
    mod <- module_fn("text -> answer", function(text) {
      list(answer = text, .metadata = list(tokens = list(input_tokens = 100L)))
    })
    result <- run(
      mod,
      text = "a",
      .return_format = "structured",
      .cache = FALSE
    )
    expect_identical(result$metadata$input_tokens, 100L)
    expect_identical(result$metadata$output_tokens, NA_integer_)
    expect_identical(result$metadata$total_tokens, NA_integer_)
    expect_identical(mod$state$traces[[1L]]$tokens$total_tokens, NA_integer_)
    usage <- optimizer_metadata_usage(mod, result$metadata)
    expect_identical(usage$total_tokens, NA_integer_)

    total <- function(...) {
      telemetry <- fn_module_extract_telemetry(list(tokens = list(...)))
      telemetry$tokens$total_tokens
    }
    expect_identical(total(output_tokens = 8L), NA_integer_)
    expect_identical(total(input_tokens = 100L, total_tokens = 105L), 105L)
    expect_identical(total(input_tokens = 100L, output_tokens = 0L), 100L)
    expect_identical(total(prompt_tokens = 100L, completion_tokens = 5L), 105L)
  })
})

test_that("function modules keep uncertain and explicit provider usage", {
  chat_step <- module_fn("text -> answer", function(text, .llm) .llm$chat(text))
  result <- run(
    chat_step,
    text = "a",
    .llm = new_test_chat(),
    .cache = FALSE,
    .return_format = "structured"
  )
  expect_identical(result$metadata$model, "test-model")
  expect_identical(
    optimizer_metadata_provider_calls(chat_step, result$metadata),
    NA_integer_
  )

  for (metadata in list(
    list(model = "external"),
    list(tokens = list(output_tokens = 3L)),
    list(cost = 0.01),
    list(provider_calls = NA_integer_)
  )) {
    mod <- module_fn("text -> answer", function(text) {
      list(answer = text, .metadata = metadata)
    })
    res <- run(mod, text = "a", .return_format = "structured")
    expect_identical(
      optimizer_metadata_provider_calls(mod, res$metadata),
      NA_integer_
    )
  }
})

test_that("callable modules validate nested required fields and preserve native types", {
  schema <- ellmer::type_object(
    rows = ellmer::type_array(
      items = ellmer::type_object(
        ok = ellmer::type_boolean(),
        note = ellmer::type_string(required = FALSE)
      )
    )
  )
  s <- signature(inputs = list(input("q")), output_type = schema)
  m <- module_fn(s, function(q) {
    row <- switch(
      q,
      missing = list(bad = 42),
      wrong = list(ok = "true"),
      list(ok = TRUE, note = NULL)
    )
    list(rows = list(row))
  })
  expect_error(run(m, q = "missing"), "missing required")
  expect_error(run(m, q = "wrong"), "wrong type")
  expect_identical(run(m, q = "ok")$rows, list(list(ok = TRUE, note = NULL)))
})
