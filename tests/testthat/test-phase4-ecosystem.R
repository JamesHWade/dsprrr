test_that("teleprompter print methods exist for LabeledFewShot, GridSearchTeleprompter, KNNFewShot, and ReAnchor", {
  labeled <- LabeledFewShot(k = 3L, sample = FALSE, seed = 42L)
  out_labeled <- capture.output(print(labeled), type = "message")
  expect_true(any(grepl("LabeledFewShot", out_labeled, fixed = TRUE)))
  expect_true(any(grepl("k: 3", out_labeled, fixed = TRUE)))

  grid <- GridSearchTeleprompter(k = 2L)
  out_grid <- capture.output(print(grid), type = "message")
  expect_true(any(grepl("GridSearchTeleprompter", out_grid, fixed = TRUE)))
  expect_true(any(grepl("1 row", out_grid, fixed = TRUE)))

  knn <- KNNFewShot(k = 2L, vectorizer = function(x) matrix(1, length(x), 1))
  out_knn <- capture.output(print(knn), type = "message")
  expect_true(any(grepl("KNNFewShot", out_knn, fixed = TRUE)))
  expect_true(any(grepl("k: 2", out_knn, fixed = TRUE)))

  reanchor <- ReAnchor(metric = metric_exact_match(), folds = 3L)
  out_reanchor <- capture.output(print(reanchor), type = "message")
  expect_true(any(grepl("ReAnchor", out_reanchor, fixed = TRUE)))
  expect_true(any(grepl("folds: 3", out_reanchor, fixed = TRUE)))
})

test_that("cost and trace summary print methods avoid $NA when cost is unknown", {
  cost_summary <- structure(
    list(
      costs = tibble::tibble(index = 1L, cost = NA_real_),
      total = NA_real_,
      n_missing = 1L
    ),
    class = "dsprrr_cost_summary"
  )
  out_cost <- capture.output(print(cost_summary), type = "message")
  expect_false(any(grepl("$NA", out_cost, fixed = TRUE)))
  expect_true(any(grepl("unknown", out_cost, fixed = TRUE)))

  trace_summary <- structure(
    list(
      n_traces = 1L,
      total_tokens = 10L,
      total_cost = NA_real_,
      total_latency_ms = 50,
      avg_latency_ms = 50,
      avg_tokens_per_request = 10,
      token_breakdown = list(input = 6L, output = 4L, ratio = 0.67),
      model_usage = tibble::tibble(model = "m", n_requests = 1L)
    ),
    class = "dsprrr_trace_summary"
  )
  out_trace <- capture.output(print(trace_summary), type = "message")
  expect_false(any(grepl("$NA", out_trace, fixed = TRUE)))
  expect_true(any(grepl("Total cost: unknown", out_trace, fixed = TRUE)))
})

test_that("module_parameters reuses temperature, top_p, and reasoning_effort dials constructors", {
  skip_if_not_installed("dials")

  mod <- module(signature("text -> label"))
  params <- module_parameters(mod, include = c("temperature", "top_p"))
  expect_identical(params$object[[1]]$label, c(temperature = "Temperature"))
  expect_identical(params$object[[2]]$label, c(top_p = "Top P"))

  params_r <- module_parameters(
    mod,
    include = "reasoning_effort",
    model = "o4-mini"
  )
  expect_identical(
    params_r$object[[1]]$label,
    c(reasoning_effort = "Reasoning Effort")
  )
})

test_that("infer_provider_from_model handles o4, deepseek, and grok and summarize_traces_df returns tibble", {
  expect_identical(dsprrr:::infer_provider_from_model("o4-mini"), "OpenAI")
  expect_identical(
    dsprrr:::infer_provider_from_model("deepseek-r1"),
    "DeepSeek"
  )
  expect_identical(dsprrr:::infer_provider_from_model("grok-3"), "xAI")

  traces <- tibble::tibble(
    model = c("gpt-4o", "gpt-4o"),
    input_tokens = c(10L, 20L),
    output_tokens = c(5L, 5L),
    total_tokens = c(15L, 25L),
    latency_ms = c(100, 200),
    cost = c(0.01, 0.02)
  )
  summary <- summarize_traces_df(traces)
  expect_equal(
    summary$model_usage,
    tibble::tibble(model = "gpt-4o", n_requests = 2L)
  )
  expect_equal(summary$total_tokens, 40L)
  expect_equal(summary$total_cost, 0.03)
  expect_equal(summary$total_latency_ms, 300)

  empty_summary <- summarize_traces_df(traces[0, ])
  expect_equal(
    empty_summary$model_usage,
    tibble::tibble(model = character(), n_requests = integer())
  )
})

test_that("signature() and with_reasoning() reject unknown arguments in dots", {
  expect_error(
    signature("text -> sentiment", instrucions = "typo"),
    "must be empty"
  )
  expect_error(
    with_reasoning("text -> sentiment", extra_arg = TRUE),
    "must be empty"
  )
})

test_that("best_demos(as_tibble = TRUE) flattens nested multi-input demos into one row per demo", {
  mod <- module(signature("context, question -> answer"))
  trainset <- tibble::tibble(
    context = c("France is in Europe.", "Japan is in Asia."),
    question = c("Capital of France?", "Capital of Japan?"),
    answer = c("Paris", "Tokyo")
  )
  compiled <- compile(mod, LabeledFewShot(k = 2L, sample = FALSE), trainset)

  tbl <- best_demos(compiled, as_tibble = TRUE)
  expect_s3_class(tbl, "tbl_df")
  expect_identical(nrow(tbl), 2L)
  expect_true(all(
    c("inputs.context", "inputs.question", "output") %in% names(tbl)
  ))
  expect_identical(
    tbl$inputs.context,
    c("France is in Europe.", "Japan is in Asia.")
  )
  expect_identical(tbl$output, c("Paris", "Tokyo"))
})
