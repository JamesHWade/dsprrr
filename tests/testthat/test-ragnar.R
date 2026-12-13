test_that("format_search_results() numbers documents and keeps sources", {
  results <- data.frame(
    text = c("First document.", "Second document."),
    source = c("a.md", "b.md")
  )

  formatted <- format_search_results(results)

  expect_match(formatted, "[Result 1] (a.md)\nFirst document.", fixed = TRUE)
  expect_match(formatted, "[Result 2] (b.md)\nSecond document.", fixed = TRUE)
  expect_equal(format_search_results(results[0, ]), "No results found.")
  expect_equal(format_search_results(c("a", "b")), "a\n\nb")
})

test_that("ragnar_tool() returns an ellmer tool that react() accepts", {
  local_mocked_bindings(
    check_installed = function(...) invisible(TRUE),
    .package = "rlang"
  )

  tool <- ragnar_tool(store = NULL, k = 3L, name = "search_docs")

  expect_true(S7::S7_inherits(tool, ellmer::ToolDef))
  expect_equal(tool@name, "search_docs")
  expect_named(tool@arguments@properties, "query")
  expect_no_error(react(signature("question -> answer"), tools = list(tool)))
})

test_that("ragnar_tool() executes searches and reports errors as text", {
  skip_if_not_installed("ragnar")
  calls <- list()
  testthat::local_mocked_bindings(
    ragnar_retrieve = function(store, text, top_k = 3L, ...) {
      calls <<- append(calls, list(list(text = text, top_k = top_k)))
      if (identical(text, "broken")) {
        stop("store unavailable")
      }
      if (identical(text, "empty")) {
        return(data.frame(text = character(), source = character()))
      }
      data.frame(
        text = c("First passage.", "Second passage."),
        source = c("a.md", "b.md")
      )
    },
    .package = "ragnar"
  )

  tool <- ragnar_tool(store = NULL, k = 2L, name = "search_docs")
  first_result <- tool("capital")
  second_result <- tool("capital")
  empty_result <- tool("empty")
  broken_result <- tool("broken")

  expect_match(first_result, "[Result 1] (a.md)\nFirst passage.", fixed = TRUE)
  expect_match(
    second_result,
    "[Result 2] (b.md)\nSecond passage.",
    fixed = TRUE
  )
  expect_equal(empty_result, "No results found.")
  expect_equal(broken_result, "Search error: store unavailable")
  expect_equal(tool(""), "Error: Please provide a search query.")
  expect_equal(tool(NULL), "Error: Please provide a search query.")
  expect_identical(
    vapply(calls, `[[`, "", "text"),
    c("capital", "capital", "empty", "broken")
  )
  expect_identical(vapply(calls, `[[`, 0L, "top_k"), rep(2L, 4L))
})

test_that("create_search_tool() builds and executes an offline store", {
  skip_if_not_installed("ragnar")
  embedding_fn <- function(x) {
    matrix(seq_along(x), ncol = 1L)
  }

  tool <- create_search_tool(
    data.frame(content = c("Alpha passage.", "Beta passage.")),
    embedding_fn = embedding_fn,
    k = 1L,
    name = "search_local"
  )

  expect_true(S7::S7_inherits(tool, ellmer::ToolDef))
  result <- tool("alpha")
  expect_match(result, "[Result 1]", fixed = TRUE)
  expect_match(result, "passage.", fixed = TRUE)
})

test_that("create_search_tool() validates documents and wraps store errors", {
  skip_if_not_installed("ragnar")
  embedding_fn <- function(x) {
    matrix(seq_along(x), ncol = 1L)
  }

  expect_error(
    create_search_tool(
      data.frame(id = 1L),
      embedding_fn = embedding_fn
    ),
    "needs a text or content column"
  )

  expect_error(
    create_search_tool(
      "A document",
      embedding_fn = function(x) stop("embedding unavailable")
    ),
    "Failed to create ragnar store"
  )
})
