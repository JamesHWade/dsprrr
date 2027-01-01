# --- as_vitals_solver tests ---

test_that("as_vitals_solver returns vitals-compatible results", {
  sig <- Signature(
    inputs = list(input(name = "text", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Repeat"
  )
  mod <- module(signature = sig, template = "{text}")

  # Create a more complete mock LLM that supports the methods needed by run_dataset
  mock_llm <- new_test_chat(
    chat_structured = function(prompt, ...) {
      # Extract last non-empty line as the "text" value
      lines <- strsplit(prompt, "\n")[[1]]
      lines <- lines[nzchar(trimws(lines))]
      tail(lines, 1L)
    }
  )

  solver <- as_vitals_solver(mod, .llm = mock_llm)

  # as_vitals_solver expects nested inputs (list of tibbles/data.frames)
  # like what as_vitals_task creates

  inputs <- list(
    tibble::tibble(text = "foo"),
    tibble::tibble(text = "bar")
  )
  result <- solver(inputs)

  # Result should be character vector
  expect_type(result$result, "character")
  expect_equal(length(result$result), 2)

  # solver_chat should be list of Chat objects
  expect_equal(length(result$solver_chat), 2)
  expect_true(all(vapply(
    result$solver_chat,
    inherits,
    logical(1),
    what = "Chat"
  )))
})

test_that("as_vitals_solver rejects non-module input", {
  expect_error(
    as_vitals_solver("not a module"),
    "requires an R6 Module object"
  )

  expect_error(
    as_vitals_solver(list(a = 1)),
    "requires an R6 Module object"
  )

  expect_error(
    as_vitals_solver(NULL),
    "requires an R6 Module object"
  )
})

test_that("as_vitals_solver handles single-row inputs", {
  sig <- Signature(
    inputs = list(input(name = "text", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig, template = "{text}")

  mock_llm <- new_test_chat(
    chat_structured = function(prompt, ...) "echoed"
  )

  solver <- as_vitals_solver(mod, .llm = mock_llm)
  # Single nested input
  result <- solver(list(tibble::tibble(text = "single")))

  expect_equal(length(result$result), 1)
  expect_equal(result$result[[1]], "echoed")
})

test_that("as_vitals_solver returns NA for empty outputs in a batch", {
  sig <- Signature(
    inputs = list(input(name = "text", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig, template = "{text}")
  calls <- 0L
  mock_llm <- new_test_chat(
    chat_structured = function(...) {
      calls <<- calls + 1L
      if (calls == 1L) {
        NULL
      } else if (calls == 2L) {
        character()
      } else if (calls == 3L) {
        list(answer = NULL)
      } else {
        "echoed"
      }
    }
  )

  solver <- as_vitals_solver(mod, .llm = mock_llm)
  result <- solver(
    list(
      tibble::tibble(text = "null"),
      tibble::tibble(text = "empty"),
      tibble::tibble(text = "wrapped"),
      tibble::tibble(text = "present")
    ),
    .cache = FALSE
  )

  expect_identical(
    result$result,
    c(NA_character_, NA_character_, NA_character_, "echoed")
  )
})

test_that("as_vitals_solver requires a current Chat for solver overrides", {
  mod <- module(signature("text -> answer"))
  solver <- as_vitals_solver(mod, .llm = new_test_chat())
  inputs <- list(tibble::tibble(text = "hello"))

  expect_error(
    solver(inputs, solver_chat = function() new_test_chat()),
    class = "dsprrr_chat_type_error"
  )
  expect_error(
    solver(inputs, solver_chat = structure(list(), class = "Chat")),
    class = "dsprrr_chat_type_error"
  )
})

test_that("as_vitals_solver resets an override Chat clone without mutation", {
  mod <- module(signature("text -> answer"))
  base_chat <- new_test_chat()
  override <- new_test_chat(
    turns = list("prior turn"),
    chat_structured = function(...) list(answer = "fresh")
  )
  solver <- as_vitals_solver(mod, .llm = base_chat)

  result <- solver(
    list(tibble::tibble(text = "hello")),
    solver_chat = override
  )

  expect_identical(result$result, "fresh")
  expect_identical(override$get_turns(), list("prior turn"))
})

test_that("as_vitals_solver handles multi-input modules", {
  sig <- Signature(
    inputs = list(
      input(name = "context", type = "string"),
      input(name = "question", type = "string")
    ),
    output_type = ellmer::type_string(),
    instructions = "Answer based on context"
  )
  mod <- module(signature = sig)

  mock_llm <- new_test_chat(
    chat_structured = function(prompt, ...) "answer"
  )

  solver <- as_vitals_solver(mod, .llm = mock_llm)

  # Multi-input: each element is a tibble with both columns
  inputs <- list(
    tibble::tibble(
      context = "Paris is in France",
      question = "Where is Paris?"
    ),
    tibble::tibble(context = "Tokyo is in Japan", question = "Where is Tokyo?")
  )
  result <- solver(inputs)

  expect_equal(length(result$result), 2)
  expect_true(all(result$result == "answer"))
})

test_that("as_vitals_solver returns plain strings for enum outputs", {
  sig <- Signature(
    inputs = list(input(name = "text", type = "string")),
    output_type = ellmer::type_enum(
      values = c("positive", "negative", "neutral")
    ),
    instructions = "Classify sentiment"
  )
  mod <- module(signature = sig)

  mock_llm <- new_test_chat(
    chat_structured = function(prompt, ...) "positive"
  )

  solver <- as_vitals_solver(mod, .llm = mock_llm)
  result <- solver(list(tibble::tibble(text = "I love this!")))

  # Enum values should be returned as plain strings, not JSON-encoded

  # (i.e., "positive" not "\"positive\"")
  expect_equal(result$result[[1]], "positive")
  expect_equal(nchar(result$result[[1]]), nchar("positive"))
})

test_that("as_vitals_solver unwraps single-field enum object outputs for vitals", {
  sig <- signature(
    "text -> sentiment: enum('positive', 'negative', 'neutral')"
  )
  mod <- module(signature = sig)

  mock_llm <- new_test_chat(
    chat_structured = function(prompt, ...) {
      list(sentiment = "positive")
    }
  )

  solver <- as_vitals_solver(mod, .llm = mock_llm)
  result <- solver(list(tibble::tibble(text = "I love this!")))

  # Must be unwrapped for detect_match() compatibility
  expect_equal(result$result[[1]], "positive")
  expect_false(grepl("^\\{", result$result[[1]]))
})

# --- as_dsprrr_metric tests ---

test_that("as_dsprrr_metric wraps vitals scorers", {
  vitals_scorer <- function(samples) {
    tibble::tibble(
      score = ifelse(
        vapply(samples$result, `[[`, character(1), 1) ==
          vapply(samples$target, `[[`, character(1), 1),
        "C",
        "I"
      )
    )
  }

  metric <- as_dsprrr_metric(vitals_scorer)

  expected <- data.frame(target = "answer", stringsAsFactors = FALSE)
  expect_equal(metric("answer", expected), 1)
  expect_equal(metric("wrong", expected), 0)

  # Numeric scorer
  numeric_scorer <- function(samples) tibble::tibble(score = 0.4)
  metric_num <- as_dsprrr_metric(numeric_scorer)
  expect_equal(metric_num("any", expected), 0.4)
})

test_that("as_dsprrr_metric rejects non-function input", {
  expect_error(
    as_dsprrr_metric("not a function"),
    "vitals_scorer must be a function"
  )

  expect_error(
    as_dsprrr_metric(list(score = 1)),
    "vitals_scorer must be a function"
  )
})

test_that("as_dsprrr_metric handles logical scores", {
  logical_scorer <- function(samples) {
    tibble::tibble(score = TRUE)
  }

  metric <- as_dsprrr_metric(logical_scorer)
  result <- metric("prediction", data.frame(target = "target"))

  expect_equal(result, 1)

  # FALSE case
  false_scorer <- function(samples) tibble::tibble(score = FALSE)
  metric_false <- as_dsprrr_metric(false_scorer)
  expect_equal(metric_false("prediction", data.frame(target = "target")), 0)
})

test_that("as_dsprrr_metric handles numeric string scores", {
  string_numeric_scorer <- function(samples) {
    tibble::tibble(score = "0.75")
  }

  metric <- as_dsprrr_metric(string_numeric_scorer)
  result <- metric("prediction", data.frame(target = "target"))

  expect_equal(result, 0.75)
})

test_that("as_dsprrr_metric handles various correct/incorrect labels", {
  # Test "correct"
  correct_scorer <- function(samples) tibble::tibble(score = "correct")
  metric <- as_dsprrr_metric(correct_scorer)
  expect_equal(metric("p", data.frame()), 1)

  # Test "CORRECT" (case insensitive)
  upper_correct <- function(samples) tibble::tibble(score = "CORRECT")
  metric2 <- as_dsprrr_metric(upper_correct)
  expect_equal(metric2("p", data.frame()), 1)

  # Test "pass"
  pass_scorer <- function(samples) tibble::tibble(score = "pass")
  metric3 <- as_dsprrr_metric(pass_scorer)
  expect_equal(metric3("p", data.frame()), 1)

  # Test "incorrect"
  incorrect_scorer <- function(samples) tibble::tibble(score = "incorrect")
  metric4 <- as_dsprrr_metric(incorrect_scorer)
  expect_equal(metric4("p", data.frame()), 0)

  # Test "fail"
  fail_scorer <- function(samples) tibble::tibble(score = "fail")
  metric5 <- as_dsprrr_metric(fail_scorer)
  expect_equal(metric5("p", data.frame()), 0)

  # Test "I" (shorthand for incorrect)
  i_scorer <- function(samples) tibble::tibble(score = "I")
  metric6 <- as_dsprrr_metric(i_scorer)
  expect_equal(metric6("p", data.frame()), 0)
})

test_that("as_dsprrr_metric warns on unrecognized score values", {
  weird_scorer <- function(samples) {
    tibble::tibble(score = "unknown_value")
  }

  metric <- as_dsprrr_metric(weird_scorer)

  expect_warning(
    result <- metric("prediction", data.frame(target = "target")),
    "Unrecognised vitals score value"
  )

  expect_true(is.na(result))
})

test_that("as_dsprrr_metric warns on empty scorer results", {
  empty_scorer <- function(samples) {
    tibble::tibble(score = character(0))
  }

  metric <- as_dsprrr_metric(empty_scorer)

  expect_warning(
    result <- metric("prediction", data.frame(target = "target")),
    "vitals scorer returned no results"
  )

  expect_true(is.na(result))
})

test_that("as_dsprrr_metric handles custom column names", {
  custom_scorer <- function(samples) {
    # Check that custom column names are used
    expect_true("my_input" %in% names(samples))
    expect_true("my_target" %in% names(samples))
    expect_true("my_result" %in% names(samples))
    tibble::tibble(score = 0.9)
  }

  metric <- as_dsprrr_metric(
    custom_scorer,
    input_column = "my_input",
    target_column = "my_target",
    result_column = "my_result"
  )

  expected <- data.frame(my_input = "input", my_target = "target")
  result <- metric("prediction", expected)

  expect_equal(result, 0.9)
})

test_that("as_dsprrr_metric uses NA for missing columns in expected_row", {
  column_check_scorer <- function(samples) {
    # input_column should be NA when not in expected_row
    expect_true(is.na(samples$input[[1]]))
    # target should be present
    expect_equal(samples$target[[1]], "expected")
    tibble::tibble(score = 1)
  }

  metric <- as_dsprrr_metric(column_check_scorer)

  # expected_row without 'input' column
  expected <- data.frame(target = "expected", other = "value")
  result <- metric("prediction", expected)

  expect_equal(result, 1)
})

test_that("as_dsprrr_metric handles NULL scorer return", {
  null_scorer <- function(samples) NULL

  metric <- as_dsprrr_metric(null_scorer)

  expect_warning(
    result <- metric("prediction", data.frame(target = "t")),
    "vitals scorer returned no results"
  )

  expect_true(is.na(result))
})

test_that("as_dsprrr_metric handles vitals-style list return", {
  # vitals scorers return lists with $score element
  list_scorer <- function(samples) list(score = 1)

  metric <- as_dsprrr_metric(list_scorer)
  result <- metric("prediction", data.frame(target = "t"))

  expect_equal(result, 1)
})

test_that("as_dsprrr_metric handles factor scores", {
  # vitals uses ordered factors with levels I < P < C
  correct_factor <- function(samples) {
    list(score = factor("C", levels = c("I", "P", "C"), ordered = TRUE))
  }
  metric_c <- as_dsprrr_metric(correct_factor)
  expect_equal(metric_c("p", data.frame()), 1)

  incorrect_factor <- function(samples) {
    list(score = factor("I", levels = c("I", "P", "C"), ordered = TRUE))
  }
  metric_i <- as_dsprrr_metric(incorrect_factor)
  expect_equal(metric_i("p", data.frame()), 0)

  partial_factor <- function(samples) {
    list(score = factor("P", levels = c("I", "P", "C"), ordered = TRUE))
  }
  metric_p <- as_dsprrr_metric(partial_factor)
  expect_equal(metric_p("p", data.frame()), 0.5)
})

test_that("as_dsprrr_metric handles partial credit scores", {
  # Test "P" shorthand
  p_scorer <- function(samples) tibble::tibble(score = "P")
  metric_p <- as_dsprrr_metric(p_scorer)
  expect_equal(metric_p("p", data.frame()), 0.5)

  # Test "partial" full word
  partial_scorer <- function(samples) tibble::tibble(score = "partial")
  metric_partial <- as_dsprrr_metric(partial_scorer)
  expect_equal(metric_partial("p", data.frame()), 0.5)

  # Test case insensitive
  upper_partial <- function(samples) tibble::tibble(score = "PARTIAL")
  metric_upper <- as_dsprrr_metric(upper_partial)
  expect_equal(metric_upper("p", data.frame()), 0.5)
})

test_that("as_dsprrr_metric warns on list return without score element", {
  no_score_scorer <- function(samples) list(explanation = "good answer")
  metric <- as_dsprrr_metric(no_score_scorer)

  expect_warning(
    result <- metric("prediction", data.frame(target = "t")),
    "vitals scorer returned no score"
  )
  expect_true(is.na(result))
})

test_that("as_dsprrr_metric preserves numeric precision", {
  precision_scorer <- function(samples) {
    tibble::tibble(score = 0.123456789)
  }

  metric <- as_dsprrr_metric(precision_scorer)
  result <- metric("prediction", data.frame(target = "t"))

  expect_equal(result, 0.123456789)
})

test_that("as_dsprrr_metric works with complex predictions", {
  # Test with list prediction
  list_scorer <- function(samples) {
    pred <- samples$result[[1]]
    score <- if (is.list(pred) && pred$correct) 1 else 0
    tibble::tibble(score = score)
  }

  metric <- as_dsprrr_metric(list_scorer)

  # List prediction
  result <- metric(
    list(correct = TRUE, value = "test"),
    data.frame(target = "t")
  )
  expect_equal(result, 1)

  result2 <- metric(
    list(correct = FALSE, value = "test"),
    data.frame(target = "t")
  )
  expect_equal(result2, 0)
})

# --- Pre-built vitals metrics tests ---

test_that("metric_model_graded_qa scores with the grader's reply", {
  skip_if_not_installed("vitals")
  prompts <- character()
  grade <- "C"
  testthat::local_mocked_bindings(
    parallel_chat = function(chat, prompts_in, ...) {
      prompts <<- c(prompts, unlist(prompts_in))
      lapply(prompts_in, function(prompt) {
        new_test_chat(
          last_turn = function(...) {
            ellmer::AssistantTurn(paste("GRADE:", grade))
          }
        )
      })
    },
    .package = "ellmer"
  )

  metric <- metric_model_graded_qa(
    scorer_chat = new_test_chat(),
    partial_credit = TRUE
  )
  row <- data.frame(input = "Capital of France?", target = "Paris")

  expect_equal(metric("It is Paris", row), 1)
  grade <- "I"
  expect_equal(metric("It is Lyon", row), 0)
  grade <- "P"
  expect_equal(metric("Somewhere in France", row), 0.5)

  expect_length(prompts, 3L)
  expect_match(prompts, "Capital of France?", fixed = TRUE)
  expect_match(prompts[[2]], "It is Lyon", fixed = TRUE)
  # partial_credit offers the grader a "P"
  expect_match(prompts, "partially correct", fixed = TRUE)
})

test_that("metric_model_graded_fact scores with the grader's reply", {
  skip_if_not_installed("vitals")
  prompts <- character()
  grade <- "C"
  testthat::local_mocked_bindings(
    parallel_chat = function(chat, prompts_in, ...) {
      prompts <<- c(prompts, unlist(prompts_in))
      lapply(prompts_in, function(prompt) {
        new_test_chat(
          last_turn = function(...) {
            ellmer::AssistantTurn(paste("GRADE:", grade))
          }
        )
      })
    },
    .package = "ellmer"
  )

  metric <- metric_model_graded_fact(
    scorer_chat = new_test_chat(),
    partial_credit = TRUE
  )
  row <- data.frame(input = "Capital of France?", target = "Paris")

  expect_equal(metric("It is Paris", row), 1)
  grade <- "I"
  expect_equal(metric("It is Lyon", row), 0)
  grade <- "P"
  expect_equal(metric("Somewhere in France", row), 0.5)

  expect_length(prompts, 3L)
  expect_match(prompts, "Capital of France?", fixed = TRUE)
  expect_match(prompts[[2]], "It is Lyon", fixed = TRUE)
  # partial_credit offers the grader a "P"
  expect_match(prompts, "partially correct", fixed = TRUE)
})

test_that("metric_detect_match validates location", {
  skip_if_not_installed("vitals")

  expect_error(
    metric_detect_match(location = "invalid"),
    "should be one of"
  )
})

test_that("string metrics read custom data columns", {
  skip_if_not_installed("vitals")
  columns <- list(
    input_column = "question",
    target_column = "answer",
    result_column = "prediction"
  )
  metrics <- list(
    do.call(metric_detect_match, columns),
    do.call(metric_detect_includes, columns),
    do.call(metric_detect_pattern, c(list(pattern = "(\\w+)"), columns))
  )
  row <- data.frame(question = "Capital?", answer = "Paris")

  for (metric in metrics) {
    expect_equal(metric("Paris", row), 1)
    expect_equal(metric("Lyon", row), 0)
  }
})

test_that("graded metrics read custom data columns", {
  skip_if_not_installed("vitals")
  prompts <- character()
  testthat::local_mocked_bindings(
    parallel_chat = function(chat, prompts_in, ...) {
      prompts <<- c(prompts, unlist(prompts_in))
      lapply(prompts_in, function(prompt) {
        new_test_chat(
          last_turn = function(...) ellmer::AssistantTurn("GRADE: C")
        )
      })
    },
    .package = "ellmer"
  )
  row <- data.frame(question = "Capital of France?", answer = "Paris")

  for (metric in list(metric_model_graded_qa, metric_model_graded_fact)) {
    graded <- metric(
      scorer_chat = new_test_chat(),
      input_column = "question",
      target_column = "answer",
      result_column = "prediction"
    )
    expect_equal(graded("It is Lyon", row), 1)
  }

  expect_length(prompts, 2L)
  expect_match(prompts, "Capital of France?", fixed = TRUE)
  expect_match(prompts, "Paris", fixed = TRUE)
  expect_match(prompts, "It is Lyon", fixed = TRUE)
})

test_that("graded metrics require a scorer_chat", {
  skip_if_not_installed("vitals")

  expect_error(metric_model_graded_qa(), "scorer_chat.*required")
  expect_error(metric_model_graded_fact(), "scorer_chat.*required")
})

test_that("metric_detect_match scores correctly", {
  skip_if_not_installed("vitals")

  results <- c("Paris is big", "In Paris now", "Paris", "I like Paris")
  score <- function(...) {
    metric <- metric_detect_match(...)
    vapply(results, metric, numeric(1), data.frame(target = "Paris")) |>
      unname()
  }

  expect_equal(score(), c(0, 0, 1, 1))
  expect_equal(score(location = "end"), c(0, 0, 1, 1))
  expect_equal(score(location = "begin"), c(1, 0, 1, 0))
  expect_equal(score(location = "any"), c(1, 1, 1, 1))
  expect_equal(score(location = "exact"), c(0, 0, 1, 0))

  lower <- data.frame(target = "paris")
  expect_equal(metric_detect_match()("Paris", lower), 1)
  expect_equal(metric_detect_match(case_sensitive = TRUE)("Paris", lower), 0)
})

test_that("metric_detect_includes scores correctly", {
  skip_if_not_installed("vitals")

  metric <- metric_detect_includes()

  # Should score 1 when target is included anywhere
  score <- metric("Paris is the capital", data.frame(target = "Paris"))
  expect_equal(score, 1)

  # Should score 0 when target not included
  score2 <- metric("London is the capital", data.frame(target = "Paris"))
  expect_equal(score2, 0)

  lower <- data.frame(target = "paris")
  expect_equal(metric("Paris is the capital", lower), 1)
  strict <- metric_detect_includes(case_sensitive = TRUE)
  expect_equal(strict("Paris is the capital", lower), 0)
})

test_that("metric_detect_pattern scores correctly", {
  skip_if_not_installed("vitals")

  # detect_pattern requires capture groups - extracts them and checks against target
  metric <- metric_detect_pattern(pattern = "([0-9]+)")

  # Should score 1 when captured group matches target
  score <- metric("The answer is 42", data.frame(target = "42"))
  expect_equal(score, 1)

  # Should score 0 when captured group doesn't match target
  score2 <- metric("The answer is 42", data.frame(target = "99"))
  expect_equal(score2, 0)

  upper <- data.frame(target = "PARIS")
  relaxed <- metric_detect_pattern(pattern = "city ([a-z]+)")
  strict <- metric_detect_pattern("city ([a-z]+)", case_sensitive = TRUE)
  expect_equal(relaxed("CITY PARIS", upper), 1)
  expect_equal(strict("CITY PARIS", upper), 0)
})

# --- as_vitals_task tests ---

test_that("as_vitals_task rejects non-module input", {
  skip_if_not_installed("vitals")

  dataset <- tibble::tibble(input = "test", target = "test")

  expect_error(
    as_vitals_task(module = "not a module", dataset = dataset),
    "requires a dsprrr Module"
  )

  expect_error(
    as_vitals_task(module = list(a = 1), dataset = dataset),
    "requires a dsprrr Module"
  )
})

test_that("as_vitals_task rejects non-dataframe dataset", {
  skip_if_not_installed("vitals")

  sig <- Signature(
    inputs = list(input(name = "input", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig)

  expect_error(
    as_vitals_task(module = mod, dataset = "not a dataframe"),
    "dataset must be a data frame"
  )

  expect_error(
    as_vitals_task(module = mod, dataset = list(input = "a", target = "b")),
    "dataset must be a data frame"
  )
})

test_that("as_vitals_task requires signature inputs and target columns", {
  skip_if_not_installed("vitals")

  sig <- Signature(
    inputs = list(input(name = "input", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig)

  # Missing target
  expect_error(
    as_vitals_task(
      module = mod,
      dataset = data.frame(input = "test")
    ),
    "Missing.*target"
  )

  # Missing signature input column
  expect_error(
    as_vitals_task(
      module = mod,
      dataset = data.frame(target = "test")
    ),
    "Missing.*input"
  )

  # Missing both
  expect_error(
    as_vitals_task(
      module = mod,
      dataset = data.frame(other = "test")
    ),
    "Missing"
  )
})

test_that("as_vitals_task works with non-standard input column names", {
  skip_if_not_installed("vitals")

  # Module with "question" input instead of "input"
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  # Should work with question + target columns
  dataset <- tibble::tibble(
    question = c("What is 2+2?", "What is the capital of France?"),
    target = c("4", "Paris")
  )

  mock_llm <- new_test_chat(
    chat_structured = function(...) list(answer = "4")
  )

  task <- as_vitals_task(
    module = mod,
    dataset = dataset,
    scorer = vitals::detect_includes(),
    .llm = mock_llm
  )

  expect_s3_class(task, "Task")
  samples <- task$get_samples()
  expect_equal(nrow(samples), 2)

  # Should error if using wrong column name
  expect_error(
    as_vitals_task(
      module = mod,
      dataset = data.frame(input = "test", target = "test"),
      .llm = mock_llm
    ),
    "Missing.*question"
  )
})

test_that("as_vitals_task accepts custom parameters", {
  skip_if_not_installed("vitals")

  sig <- Signature(
    inputs = list(input(name = "input", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig)

  dataset <- tibble::tibble(
    input = c("hello", "world"),
    target = c("hello", "world")
  )

  mock_llm <- new_test_chat(
    chat_structured = function(...) list(output = "hello")
  )

  # Create task with custom epochs and name
  task <- as_vitals_task(
    module = mod,
    dataset = dataset,
    scorer = vitals::detect_includes(),
    name = "custom_name",
    epochs = 3L,
    .llm = mock_llm
  )

  expect_s3_class(task, "Task")

  # Verify Task configuration was passed through correctly
  # Access private fields to verify configuration
  task_private <- task$.__enclos_env__$private
  expect_equal(task_private$epochs, 3L)
  expect_equal(task_private$dataset_name, "custom-name")

  # Verify dataset was passed through
  samples <- task$get_samples()
  expect_equal(nrow(samples), 2)
})

test_that("as_vitals_task uses default scorer when not provided", {
  skip_if_not_installed("vitals")

  sig <- Signature(
    inputs = list(input(name = "input", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig)

  dataset <- tibble::tibble(
    input = c("hello"),
    target = c("hello")
  )

  mock_llm <- new_test_chat(
    chat_structured = function(...) list(output = "hello")
  )

  testthat::local_mocked_bindings(
    model_graded_qa = function(...) function(...) "graded by default",
    .package = "vitals"
  )
  task <- as_vitals_task(
    module = mod,
    dataset = dataset,
    .llm = mock_llm
  )

  expect_s3_class(task, "Task")
  scorer <- task$.__enclos_env__$private$scorer
  expect_identical(scorer()$value, "graded by default")
})

test_that("as_vitals_task nests multi-input columns correctly", {
  skip_if_not_installed("vitals")

  # Module with multiple inputs
  sig <- Signature(
    inputs = list(
      input(name = "context", type = "string"),
      input(name = "question", type = "string")
    ),
    output_type = ellmer::type_string(),
    instructions = "Answer based on context"
  )
  mod <- module(signature = sig)

  # Flat dataset with multiple input columns
  dataset <- tibble::tibble(
    context = c("Paris is in France", "Tokyo is in Japan"),
    question = c("Where is Paris?", "Where is Tokyo?"),
    target = c("France", "Japan")
  )

  mock_llm <- new_test_chat(
    chat_structured = function(...) list(answer = "France")
  )

  task <- as_vitals_task(
    module = mod,
    dataset = dataset,
    scorer = vitals::detect_includes(),
    .llm = mock_llm
  )

  expect_s3_class(task, "Task")

  # Verify inputs are nested correctly
  samples <- task$get_samples()
  expect_equal(nrow(samples), 2)

  # Each input should be a tibble with context and question columns
  expect_true(is.data.frame(samples$input[[1]]))
  expect_true("context" %in% names(samples$input[[1]]))
  expect_true("question" %in% names(samples$input[[1]]))
  expect_equal(samples$input[[1]]$context, "Paris is in France")
  expect_equal(samples$input[[1]]$question, "Where is Paris?")
})

test_that("as_vitals_task preserves extra columns", {
  skip_if_not_installed("vitals")

  sig <- Signature(
    inputs = list(input(name = "text", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Echo"
  )
  mod <- module(signature = sig)

  # Dataset with extra columns beyond signature inputs and target
  dataset <- tibble::tibble(
    text = c("hello", "world"),
    target = c("hello", "world"),
    metadata_col = c("extra1", "extra2"),
    id_col = c(1L, 2L)
  )

  mock_llm <- new_test_chat(
    chat_structured = function(...) list(output = "hello")
  )

  task <- as_vitals_task(
    module = mod,
    dataset = dataset,
    scorer = vitals::detect_includes(),
    .llm = mock_llm
  )

  samples <- task$get_samples()

  # Extra columns should be preserved

  expect_true("metadata_col" %in% names(samples))
  expect_true("id_col" %in% names(samples))
  expect_equal(samples$metadata_col, c("extra1", "extra2"))
})

# --- as_vitals_cost tests ---

test_that("as_vitals_cost converts session_cost to vitals format", {
  # Create a mock session cost object
  mock_session_cost <- structure(
    list(
      n_calls = 5L,
      tokens_in = 1000L,
      tokens_out = 500L,
      total_tokens = 1500L,
      cost = 0.05,
      by_model = tibble::tibble(
        model = c("gpt-4o-mini", "claude-3-5-sonnet-latest"),
        n_calls = c(3L, 2L),
        tokens_in = c(600L, 400L),
        tokens_out = c(300L, 200L),
        cost = c(0.02, 0.03)
      )
    ),
    class = "dsprrr_session_cost"
  )

  result <- as_vitals_cost(mock_session_cost)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 2)
  expect_equal(
    names(result),
    c("source", "provider", "model", "input", "output", "price")
  )

  # Check providers are inferred correctly
  expect_equal(
    unname(result$provider[result$model == "gpt-4o-mini"]),
    "OpenAI"
  )
  expect_equal(
    unname(result$provider[result$model == "claude-3-5-sonnet-latest"]),
    "Anthropic"
  )

  # Check price formatting
  expect_equal(result$price[1], "$0.02")
  expect_equal(result$price[2], "$0.03")

  # Check default source
  expect_equal(unique(result$source), "solver")
})

test_that("as_vitals_cost keeps unknown trace token counts unknown", {
  result <- as_vitals_cost(data.frame(
    model = c("gpt-6-luna", "gpt-6-luna", NA),
    input_tokens = c(8L, NA, 5L),
    output_tokens = c(2L, 3L, 1L),
    cost = c(0.01, 0.01, 0)
  ))
  expect_identical(unname(result$input), c(NA, 5L))
  expect_identical(unname(result$output), c(5L, 1L))
})

test_that("as_vitals_cost respects source parameter", {
  mock_session_cost <- structure(
    list(
      n_calls = 1L,
      tokens_in = 100L,
      tokens_out = 50L,
      total_tokens = 150L,
      cost = 0.01,
      by_model = tibble::tibble(
        model = "gpt-4o-mini",
        n_calls = 1L,
        tokens_in = 100L,
        tokens_out = 50L,
        cost = 0.01
      )
    ),
    class = "dsprrr_session_cost"
  )

  result <- as_vitals_cost(mock_session_cost, source = "scorer")

  expect_equal(result$source, "scorer")
})

test_that("as_vitals_cost handles empty session_cost", {
  empty_session_cost <- structure(
    list(
      n_calls = 0L,
      tokens_in = 0L,
      tokens_out = 0L,
      total_tokens = 0L,
      cost = 0,
      by_model = tibble::tibble(
        model = character(0),
        n_calls = integer(0),
        tokens_in = integer(0),
        tokens_out = integer(0),
        cost = numeric(0)
      )
    ),
    class = "dsprrr_session_cost"
  )

  result <- as_vitals_cost(empty_session_cost)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
  expect_equal(
    names(result),
    c("source", "provider", "model", "input", "output", "price")
  )
})

test_that("as_vitals_cost converts cost_summary to vitals format", {
  mock_cost_summary <- structure(
    list(
      costs = tibble::tibble(
        index = 1:3,
        cost = c(0.01, 0.02, 0.03)
      ),
      total = 0.06,
      n_missing = 0L
    ),
    class = "dsprrr_cost_summary"
  )

  result <- as_vitals_cost(mock_cost_summary)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 1) # Aggregated to single row
  expect_equal(result$price, "$0.06")
  expect_equal(result$model, "unknown") # No model info in cost_summary
})

test_that("as_vitals_cost handles empty cost_summary", {
  empty_cost_summary <- structure(
    list(
      costs = tibble::tibble(
        index = integer(0),
        cost = numeric(0)
      ),
      total = 0,
      n_missing = 0L
    ),
    class = "dsprrr_cost_summary"
  )

  result <- as_vitals_cost(empty_cost_summary)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
})

test_that("as_vitals_cost converts traces data.frame to vitals format", {
  mock_traces <- tibble::tibble(
    timestamp = Sys.time() - c(0, 1, 2),
    latency_ms = c(100, 150, 200),
    model = c("gpt-4o-mini", "gpt-4o-mini", "claude-3-5-sonnet-latest"),
    input_tokens = c(100L, 200L, 150L),
    output_tokens = c(50L, 100L, 75L),
    cost = c(0.01, 0.02, 0.03)
  )

  result <- as_vitals_cost(mock_traces)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 2) # Aggregated by model
  expect_equal(
    names(result),
    c("source", "provider", "model", "input", "output", "price")
  )

  # Check aggregation
  openai_row <- result[result$model == "gpt-4o-mini", ]
  expect_equal(unname(openai_row$input), 300L) # 100 + 200
  expect_equal(unname(openai_row$output), 150L) # 50 + 100
  expect_equal(unname(openai_row$price), "$0.03") # 0.01 + 0.02
})

test_that("as_vitals_cost errors on data.frame without required columns", {
  bad_df <- tibble::tibble(
    timestamp = Sys.time(),
    latency_ms = 100
  )

  expect_error(
    as_vitals_cost(bad_df),
    "Data frame must have trace columns"
  )
})

test_that("as_vitals_cost handles empty data.frame", {
  empty_traces <- tibble::tibble(
    model = character(0),
    input_tokens = integer(0),
    output_tokens = integer(0),
    cost = numeric(0)
  )

  result <- as_vitals_cost(empty_traces)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
})

test_that("as_vitals_cost errors on unsupported types", {
  expect_error(
    as_vitals_cost("not a cost object"),
    "Cannot convert"
  )

  expect_error(
    as_vitals_cost(123),
    "Cannot convert"
  )

  expect_error(
    as_vitals_cost(list(a = 1)),
    "Cannot convert"
  )
})

test_that("infer_provider_from_model identifies OpenAI models", {
  expect_equal(dsprrr:::infer_provider_from_model("gpt-4o"), "OpenAI")
  expect_equal(dsprrr:::infer_provider_from_model("gpt-4o-mini"), "OpenAI")
  expect_equal(dsprrr:::infer_provider_from_model("gpt-3.5-turbo"), "OpenAI")
  expect_equal(dsprrr:::infer_provider_from_model("o1-preview"), "OpenAI")
  expect_equal(dsprrr:::infer_provider_from_model("o3-mini"), "OpenAI")
  expect_equal(dsprrr:::infer_provider_from_model("text-davinci-003"), "OpenAI")
})

test_that("infer_provider_from_model identifies Anthropic models", {
  expect_equal(
    dsprrr:::infer_provider_from_model("claude-3-5-sonnet-latest"),
    "Anthropic"
  )
  expect_equal(dsprrr:::infer_provider_from_model("claude-3-opus"), "Anthropic")
  expect_equal(dsprrr:::infer_provider_from_model("claude-2"), "Anthropic")
})

test_that("infer_provider_from_model identifies Google models", {
  expect_equal(dsprrr:::infer_provider_from_model("gemini-pro"), "Google")
  expect_equal(dsprrr:::infer_provider_from_model("gemini-1.5-flash"), "Google")
  expect_equal(dsprrr:::infer_provider_from_model("palm-2"), "Google")
})

test_that("infer_provider_from_model handles unknown models", {
  expect_equal(dsprrr:::infer_provider_from_model("unknown-model"), "unknown")
  expect_equal(
    dsprrr:::infer_provider_from_model("some-custom-model"),
    "unknown"
  )
  expect_equal(dsprrr:::infer_provider_from_model("unknown"), "unknown")
  expect_equal(dsprrr:::infer_provider_from_model(NA), "unknown")
})

test_that("format_price formats correctly", {
  expect_equal(dsprrr:::format_price(0.01), "$0.01")
  expect_equal(dsprrr:::format_price(1.5), "$1.50")
  expect_equal(dsprrr:::format_price(0), "$0.00")
  expect_equal(dsprrr:::format_price(NA), "$0.00")
  expect_equal(dsprrr:::format_price(0.1234), "$0.12") # Rounds to 2 decimals
})
# --- as_vitals_samples tests ---

test_that("as_vitals_samples converts traces to vitals format", {
  mock_traces <- tibble::tibble(
    timestamp = Sys.time() - c(0, 1, 2),
    latency_ms = c(100, 150, 200),
    model = c("gpt-4o-mini", "gpt-4o-mini", "claude-3-5-sonnet"),
    input_tokens = c(100L, 200L, 150L),
    output_tokens = c(50L, 100L, 75L),
    total_tokens = c(150L, 300L, 225L),
    cost = c(0.01, 0.02, 0.03),
    prompt_length = c(50L, 100L, 75L),
    prompt = c("Hello world", "How are you?", "What is AI?"),
    output = list("Hi!", "I'm good!", "Artificial intelligence")
  )

  result <- as_vitals_samples(mock_traces)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 3)
  expect_equal(
    names(result),
    c("id", "input", "result", "solver_metadata", "model", "epoch")
  )

  # Check IDs
  expect_equal(result$id, c("trace_0001", "trace_0002", "trace_0003"))

  # Check inputs come from prompt field
  expect_equal(result$input, mock_traces$prompt)

  # Check results are lists
  expect_true(is.list(result$result))
  expect_equal(result$result[[1]], "Hi!")

  # Check solver_metadata contains trace fields
  expect_true(is.list(result$solver_metadata[[1]]))
  expect_equal(result$solver_metadata[[1]]$latency_ms, 100)
  expect_equal(result$solver_metadata[[1]]$input_tokens, 100L)

  # Check epoch is always 1
  expect_equal(unique(result$epoch), 1L)
})

test_that("as_vitals_samples handles empty traces", {
  empty_traces <- tibble::tibble(
    timestamp = as.POSIXct(character(0)),
    latency_ms = numeric(0),
    model = character(0),
    input_tokens = integer(0),
    output_tokens = integer(0),
    cost = numeric(0)
  )

  result <- as_vitals_samples(empty_traces)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
  expect_equal(
    names(result),
    c("id", "input", "result", "solver_metadata", "model", "epoch")
  )
})

test_that("as_vitals_samples respects input_column parameter", {
  mock_traces <- tibble::tibble(
    timestamp = Sys.time(),
    latency_ms = 100,
    model = "gpt-4o-mini",
    input_tokens = 50L,
    output_tokens = 25L,
    cost = 0.01,
    custom_input = "My custom input"
  )

  result <- as_vitals_samples(mock_traces, input_column = "custom_input")

  expect_equal(result$input, "My custom input")
})

test_that("as_vitals_samples includes chat objects when requested", {
  mock_chat <- new_test_chat()

  mock_traces <- tibble::tibble(
    timestamp = Sys.time(),
    latency_ms = 100,
    model = "gpt-4o-mini",
    input_tokens = 50L,
    output_tokens = 25L,
    cost = 0.01,
    solver_chat = list(mock_chat)
  )

  result_no_chats <- as_vitals_samples(mock_traces, include_chats = FALSE)
  expect_false("solver_chat" %in% names(result_no_chats))

  result_with_chats <- as_vitals_samples(mock_traces, include_chats = TRUE)
  expect_true("solver_chat" %in% names(result_with_chats))
})

test_that("as_vitals_samples errors on non-dataframe input", {
  expect_error(
    as_vitals_samples("not a data frame"),
    "traces must be a data frame"
  )

  expect_error(
    as_vitals_samples(list(a = 1)),
    "traces must be a data frame"
  )
})

# --- as_dsprrr_traces tests ---

test_that("as_dsprrr_traces converts vitals samples to traces format", {
  mock_samples <- tibble::tibble(
    id = c("sample_1", "sample_2"),
    input = c("Hello", "World"),
    result = list("Hi there!", "Hello World!"),
    solver_metadata = list(
      list(
        latency_ms = 100,
        input_tokens = 50L,
        output_tokens = 25L,
        cost = 0.01
      ),
      list(
        latency_ms = 150,
        input_tokens = 75L,
        output_tokens = 40L,
        cost = 0.02
      )
    ),
    model = c("gpt-4o-mini", "claude-3-5-sonnet")
  )

  result <- as_dsprrr_traces(mock_samples)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 2)

  # Check expected columns
  expect_true("timestamp" %in% names(result))
  expect_true("latency_ms" %in% names(result))
  expect_true("input_tokens" %in% names(result))
  expect_true("output_tokens" %in% names(result))
  expect_true("total_tokens" %in% names(result))
  expect_true("cost" %in% names(result))
  expect_true("model" %in% names(result))
  expect_true("prompt" %in% names(result))
  expect_true("output" %in% names(result))

  # Check values extracted from metadata
  expect_equal(result$latency_ms, c(100, 150))
  expect_equal(result$input_tokens, c(50L, 75L))
  expect_equal(result$output_tokens, c(25L, 40L))
  expect_equal(result$cost, c(0.01, 0.02))

  # Check total_tokens calculated
  expect_equal(result$total_tokens, c(75L, 115L))

  # Check prompt comes from input
  expect_equal(result$prompt, c("Hello", "World"))
})

test_that("as_dsprrr_traces handles empty samples", {
  empty_samples <- tibble::tibble(
    id = character(0),
    input = character(0),
    result = list(),
    solver_metadata = list()
  )

  result <- as_dsprrr_traces(empty_samples)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0)
  expect_true("timestamp" %in% names(result))
  expect_true("latency_ms" %in% names(result))
})

test_that("as_dsprrr_traces respects include_prompts and include_outputs", {
  mock_samples <- tibble::tibble(
    id = "sample_1",
    input = "Hello",
    result = list("Hi!"),
    solver_metadata = list(list(latency_ms = 100))
  )

  result_no_prompts <- as_dsprrr_traces(mock_samples, include_prompts = FALSE)
  expect_false("prompt" %in% names(result_no_prompts))

  result_no_outputs <- as_dsprrr_traces(mock_samples, include_outputs = FALSE)
  expect_false("output" %in% names(result_no_outputs))

  result_full <- as_dsprrr_traces(mock_samples)
  expect_true("prompt" %in% names(result_full))
  expect_true("output" %in% names(result_full))
})

test_that("as_dsprrr_traces errors on non-dataframe input", {
  expect_error(
    as_dsprrr_traces("not a data frame"),
    "samples must be a data frame"
  )
})

# --- summarize_traces_df tests ---

test_that("summarize_traces_df provides summary statistics", {
  mock_traces <- tibble::tibble(
    timestamp = Sys.time() - c(0, 1, 2),
    latency_ms = c(100, 150, 200),
    model = c("gpt-4o-mini", "gpt-4o-mini", "claude-3-5-sonnet"),
    input_tokens = c(100L, 200L, 150L),
    output_tokens = c(50L, 100L, 75L),
    total_tokens = c(150L, 300L, 225L),
    cost = c(0.01, 0.02, 0.03)
  )

  result <- summarize_traces_df(mock_traces)

  expect_s3_class(result, "dsprrr_trace_summary")
  expect_equal(result$n_traces, 3L)
  expect_equal(result$total_tokens, 675L)
  expect_equal(result$total_input_tokens, 450L)
  expect_equal(result$total_output_tokens, 225L)
  expect_equal(result$total_cost, 0.06)
  expect_equal(result$total_latency_ms, 450)
  expect_equal(result$avg_latency_ms, 150)

  # Check model usage
  expect_equal(nrow(result$model_usage), 2)
})

test_that("summarize_traces_df handles empty traces", {
  empty_traces <- tibble::tibble(
    timestamp = as.POSIXct(character(0)),
    latency_ms = numeric(0),
    input_tokens = integer(0),
    output_tokens = integer(0),
    total_tokens = integer(0),
    cost = numeric(0)
  )

  result <- summarize_traces_df(empty_traces)

  expect_s3_class(result, "dsprrr_trace_summary")
  expect_equal(result$n_traces, 0L)
  expect_equal(result$total_tokens, 0L)
  expect_true(is.na(result$avg_latency_ms))
})

test_that("summarize_traces_df errors on non-dataframe input", {
  expect_error(
    summarize_traces_df("not a data frame"),
    "traces must be a data frame"
  )
})

# --- Round-trip conversion tests ---

test_that("traces survive round-trip conversion", {
  # Create original traces
  original_traces <- tibble::tibble(
    timestamp = Sys.time() - c(0, 1),
    latency_ms = c(100, 150),
    model = c("gpt-4o-mini", "claude-3-5-sonnet"),
    input_tokens = c(100L, 150L),
    output_tokens = c(50L, 75L),
    total_tokens = c(150L, 225L),
    cost = c(0.01, 0.02),
    prompt_length = c(10L, 15L),
    prompt = c("Hello", "World"),
    output = list("Hi!", "Bye!")
  )

  # Convert to vitals samples
  samples <- as_vitals_samples(original_traces)
  expect_equal(nrow(samples), 2)

  # Convert back to traces
  recovered_traces <- as_dsprrr_traces(samples)
  expect_equal(nrow(recovered_traces), 2)

  # Check key fields preserved
  expect_equal(recovered_traces$model, original_traces$model)
  expect_equal(recovered_traces$latency_ms, original_traces$latency_ms)
  expect_equal(recovered_traces$input_tokens, original_traces$input_tokens)
  expect_equal(recovered_traces$output_tokens, original_traces$output_tokens)
  expect_equal(recovered_traces$cost, original_traces$cost)
  expect_equal(recovered_traces$prompt, original_traces$prompt)
})

test_that("summarize_traces_df keeps an unknown cost unknown", {
  traces <- tibble::tibble(
    model = "a",
    input_tokens = 1L,
    output_tokens = 1L,
    total_tokens = 2L,
    latency_ms = 1,
    cost = c(0.1, NA)
  )

  expect_identical(summarize_traces_df(traces)$total_cost, NA_real_)
  expect_identical(summarize_traces_df(traces[1, ])$total_cost, 0.1)
  traces$cost <- NULL
  expect_identical(summarize_traces_df(traces)$total_cost, NA_real_)
})
