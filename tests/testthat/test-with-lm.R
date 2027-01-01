# Tests for with_lm() and local_lm() scoped LM functions

# Helper to ensure clean state before each test
local_clean_scoped_lm <- function(.env = parent.frame()) {
  # Access the package environment
  pkg_env <- asNamespace("dsprrr")$.dsprrr_env
  withr::defer(
    {
      pkg_env$scoped_lm <- NULL
    },
    envir = .env
  )
  pkg_env$scoped_lm <- NULL
}

test_that("with_lm sets scoped LM within block", {
  local_clean_scoped_lm()
  # Create mock Chat object
  mock_llm <- new_test_chat(model = "mock-model")

  # Verify scoped LM is NULL before

  expect_null(dsprrr:::get_scoped_lm())

  # Within block, scoped LM should be set
  result <- with_lm(mock_llm, {
    dsprrr:::get_scoped_lm()
  })

  expect_true(identical(result, mock_llm))

  # After block, scoped LM should be cleared
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("local_lm sets scoped LM until function exits", {
  mock_llm <- new_test_chat(model = "mock-model")

  test_fn <- function() {
    local_lm(mock_llm)
    dsprrr:::get_scoped_lm()
  }

  result <- test_fn()
  expect_true(identical(result, mock_llm))

  # After function exits, scoped LM should be cleared
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("with_lm nested contexts work correctly", {
  outer_llm <- new_test_chat(model = "outer-model")
  inner_llm <- new_test_chat(model = "inner-model")

  results <- with_lm(outer_llm, {
    before <- dsprrr:::get_scoped_lm()

    inner_result <- with_lm(inner_llm, {
      dsprrr:::get_scoped_lm()
    })

    after <- dsprrr:::get_scoped_lm()

    list(before = before, inner = inner_result, after = after)
  })

  # Before inner block: outer LM
  expect_equal(results$before$get_model(), "outer-model")

  # Inside inner block: inner LM
  expect_equal(results$inner$get_model(), "inner-model")

  # After inner block: back to outer LM
  expect_equal(results$after$get_model(), "outer-model")

  # After all blocks: NULL
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("with_lm validates input is Chat object", {
  expect_error(
    with_lm("not a chat", {
      1 + 1
    }),
    "must be an ellmer Chat R6 object"
  )

  expect_error(
    with_lm(list(foo = "bar"), {
      1 + 1
    }),
    "must be an ellmer Chat R6 object"
  )

  expect_error(
    with_lm(42, {
      1 + 1
    }),
    "must be an ellmer Chat R6 object"
  )
})

test_that("local_lm validates input", {
  expect_error(
    local_lm("not a chat"),
    "must be an ellmer Chat R6 object"
  )

  expect_error(
    local_lm(list(foo = "bar")),
    "must be an ellmer Chat R6 object"
  )
})

test_that("local_lm allows NULL to clear scoped LM", {
  mock_llm <- new_test_chat(model = "mock-model")

  result <- with_lm(mock_llm, {
    # Clear the scoped LM explicitly
    local_lm(NULL)
    dsprrr:::get_scoped_lm()
  })

  expect_null(result)
})

test_that("local_lm returns previous scoped LM invisibly", {
  outer_llm <- new_test_chat(model = "outer")
  inner_llm <- new_test_chat(model = "inner")

  with_lm(outer_llm, {
    old <- local_lm(inner_llm)
    expect_equal(old$get_model(), "outer")
  })
})

test_that("scoped LM is used by get_default_chat", {
  # Clear any existing state
  withr::local_envvar(
    OPENAI_API_KEY = "",
    ANTHROPIC_API_KEY = "",
    GOOGLE_API_KEY = ""
  )
  withr::local_options(dsprrr.default_chat = NULL)

  # Clear cached chat
  clear_default_chat()

  mock_llm <- new_test_chat(model = "scoped-model")

  result <- with_lm(mock_llm, {
    get_default_chat(create = FALSE)
  })

  expect_true(identical(result, mock_llm))
})

test_that("scoped LM takes priority over the default chat option", {
  mock_scoped <- new_test_chat(model = "scoped")
  mock_option <- new_test_chat(model = "option")

  withr::local_options(dsprrr.default_chat = mock_option)

  result <- with_lm(mock_scoped, get_default_chat())

  expect_equal(result$get_model(), "scoped")
  expect_equal(get_default_chat()$get_model(), "option")
})

test_that("with_lm cleans up on error", {
  local_clean_scoped_lm()

  expect_error(
    with_lm(new_test_chat(model = "mock"), stop("intentional error")),
    "intentional error"
  )
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("local_lm cleans up on error", {
  local_clean_scoped_lm()
  test_fn <- function() {
    local_lm(new_test_chat(model = "mock"))
    stop("intentional error")
  }

  expect_error(test_fn(), "intentional error")
  expect_null(dsprrr:::get_scoped_lm())
})

test_that("with_lm returns value from code block", {
  mock_llm <- new_test_chat(model = "mock")

  result <- with_lm(mock_llm, {
    x <- 1 + 2
    y <- x * 3
    y
  })

  expect_equal(result, 9)
})
