test_that("llm_predict exposes only current engine parameters", {
  skip_if_not_installed("parsnip")

  expect_named(
    formals(llm_predict),
    c("mode", "signature", "temperature", "top_p")
  )
  expect_error(llm_predict(model = "gpt-4o-mini"), "unused argument")
  expect_error(llm_predict(provider = "openai"), "unused argument")
})

test_that("fit_llm_predict stores only runtime parameters", {
  fitted <- fit_llm_predict(
    x = data.frame(text = "example"),
    y = factor("positive"),
    signature = "text -> sentiment: enum('positive')",
    temperature = 0.2,
    top_p = 0.9
  )

  expect_s3_class(fitted, "Module")
  expect_equal(fitted$config$params$temperature, 0.2)
  expect_equal(fitted$config$params$top_p, 0.9)
  expect_false(any(c("model", "provider") %in% names(fitted$config)))
  expect_error(
    fit_llm_predict(
      x = data.frame(text = "example"),
      y = factor("positive"),
      model = "gpt-4o-mini"
    ),
    "unused argument"
  )
})

test_that("llm_predict fits and predicts via parsnip::fit() and fit_xy()", {
  skip_if_not_installed("parsnip")

  register_dsprrr_engine()

  train <- tibble::tibble(
    text = c("Great value", "Arrived broken", "Works fine"),
    sentiment = factor(
      c("positive", "negative", "neutral"),
      levels = c("positive", "negative", "neutral")
    )
  )

  spec <- llm_predict(
    mode = "classification",
    signature = "text -> sentiment: enum('positive', 'negative', 'neutral')"
  ) |>
    parsnip::set_engine("dsprrr")

  fitted <- parsnip::fit(spec, sentiment ~ text, data = train)
  expect_s3_class(fitted, "model_fit")
  expect_s3_class(fitted$fit, "Module")

  fitted_xy <- parsnip::fit_xy(spec, x = train["text"], y = train$sentiment)
  expect_s3_class(fitted_xy, "model_fit")

  mock_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      list(sentiment = if (grepl("broken", prompt)) "negative" else "positive")
    }
  )
  local_lm(mock_chat)

  preds <- stats::predict(
    fitted_xy,
    new_data = tibble::tibble(text = c("Love it", "Arrived broken"))
  )
  expect_s3_class(preds, "tbl_df")
  expect_named(preds, ".pred_class")
  expect_equal(as.character(preds$.pred_class), c("positive", "negative"))
  expect_equal(levels(preds$.pred_class), levels(train$sentiment))
})

test_that("llm_predict exposes tunable parameters to tune and dials", {
  skip_if_not_installed("parsnip")
  skip_if_not_installed("dials")
  skip_if_not_installed("tune")

  register_dsprrr_engine()
  spec <- llm_predict(
    signature = "text -> sentiment",
    temperature = parsnip::tune(),
    top_p = parsnip::tune()
  ) |>
    parsnip::set_engine("dsprrr")

  tunable <- tune::tunable(spec)
  expect_setequal(
    intersect(tunable$name, c("temperature", "top_p")),
    c("temperature", "top_p")
  )

  parameters <- parsnip::extract_parameter_set_dials(spec)
  expect_s3_class(parameters, "parameters")
  expect_setequal(parameters$id, c("temperature", "top_p"))
  expect_true(all(vapply(
    parameters$object,
    inherits,
    logical(1),
    "quant_param"
  )))

  updated <- stats::update(spec, temperature = 0.25)
  expect_equal(rlang::quo_get_expr(updated$args$temperature), 0.25)
  expect_identical(
    rlang::quo_get_expr(updated$args$top_p),
    rlang::quo_get_expr(spec$args$top_p)
  )

  updated_from_parameters <- stats::update(
    spec,
    parameters = list(temperature = 0.5)
  )
  expect_equal(updated_from_parameters$args$temperature, 0.5)
  report <- cli::cli_fmt(print(updated_from_parameters))
  expect_match(report, "Tuned: top_p", all = FALSE)
  expect_false(any(grepl("temperature", report, fixed = TRUE)))

  finalized <- stats::update(
    updated_from_parameters,
    parameters = list(top_p = 0.9)
  )
  report <- cli::cli_fmt(print(finalized))
  expect_false(any(grepl("Tuned:", report, fixed = TRUE)))

  fresh <- stats::update(spec, temperature = 0.25, fresh = TRUE)
  expect_null(rlang::quo_get_expr(fresh$args$signature))
  expect_equal(rlang::quo_get_expr(fresh$args$temperature), 0.25)
  expect_null(rlang::quo_get_expr(fresh$args$top_p))
})

test_that("sampling and reasoning helpers create dials parameters", {
  skip_if_not_installed("dials")

  temp <- temperature(range = c(0.1, 0.7))
  expect_s3_class(temp, "quant_param")
  expect_equal(unname(unlist(dials::range_get(temp))), c(0.1, 0.7))
  expect_equal(
    dials::grid_regular(temp, levels = 3)$temperature,
    c(0.1, 0.4, 0.7)
  )

  top <- top_p(range = c(0.5, 1))
  expect_s3_class(top, "quant_param")
  expect_equal(unname(unlist(dials::range_get(top))), c(0.5, 1))
  expect_equal(
    dials::grid_regular(top, levels = 3)$top_p,
    c(0.5, 0.75, 1)
  )

  effort <- reasoning_effort()
  expect_s3_class(effort, "qual_param")
  expect_identical(effort$values, c("low", "medium", "high"))
  expect_identical(
    dials::grid_regular(effort)$reasoning_effort,
    effort$values
  )
})

test_that("regression mode coerces numeric predictions and warns on failures", {
  skip_if_not_installed("parsnip")

  train <- tibble::tibble(
    text = c("clear", "bad output"),
    score = c(1, 2)
  )
  mock_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      list(output = if (grepl("bad output", prompt)) "not numeric" else "1.5")
    }
  )
  local_lm(mock_chat)

  spec <- llm_predict(mode = "regression") |>
    parsnip::set_engine("dsprrr")
  fitted <- parsnip::fit_xy(spec, x = train["text"], y = train$score)
  expect_s3_class(fitted, "model_fit")

  expect_warning(
    predictions <- stats::predict(
      fitted,
      new_data = tibble::tibble(text = c("clear", "bad output"))
    ),
    regexp = "Could not convert LLM output to numeric"
  )
  expect_equal(predictions$.pred, c(1.5, NA_real_))
})

test_that("llm_predict tunes in an offline workflow", {
  skip_if_not_installed("parsnip")
  skip_if_not_installed("dials")
  skip_if_not_installed("tune")
  skip_if_not_installed("workflows")
  skip_if_not_installed("rsample")
  skip_if_not_installed("yardstick")

  train <- tibble::tibble(
    text = c("good one", "bad one", "good two", "bad two"),
    sentiment = factor(
      c("positive", "negative", "positive", "negative"),
      levels = c("positive", "negative")
    )
  )
  mock_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      list(sentiment = if (grepl("good", prompt)) "positive" else "negative")
    }
  )
  local_lm(mock_chat)

  spec <- llm_predict(
    signature = "text -> sentiment: enum('positive', 'negative')",
    temperature = parsnip::tune()
  ) |>
    parsnip::set_engine("dsprrr")
  workflow <- workflows::workflow() |>
    workflows::add_model(spec) |>
    workflows::add_variables(outcomes = sentiment, predictors = text)
  expect_setequal(
    workflows::extract_parameter_set_dials(workflow)$id,
    "temperature"
  )

  withr::local_seed(203)
  results <- tune::tune_grid(
    workflow,
    resamples = rsample::vfold_cv(train, v = 2, strata = sentiment),
    grid = tibble::tibble(temperature = c(0, 0.5)),
    metrics = yardstick::metric_set(yardstick::accuracy),
    control = tune::control_grid(save_pred = TRUE, allow_par = FALSE)
  )
  metrics <- tune::collect_metrics(results)
  expect_equal(nrow(metrics), 2L)
  expect_setequal(metrics$.metric, "accuracy")
  expect_equal(metrics$mean, c(1, 1))

  predictions <- tune::collect_predictions(results)
  expect_equal(nrow(predictions), nrow(train) * 2L)
  expect_setequal(
    as.character(predictions$.pred_class),
    c("positive", "negative")
  )
})

test_that("llm_predict works with tune_bayes and module_parameters", {
  skip_if_not_installed("dials")
  skip_if_not_installed("parsnip")
  skip_if_not_installed("rsample")
  skip_if_not_installed("tune")
  skip_if_not_installed("workflows")
  skip_if_not_installed("yardstick")

  local_reset_cache()
  old_cache <- configure_cache(enable = FALSE)
  withr::defer(do.call(configure_cache, old_cache))

  train <- tibble::tibble(
    text = c("a", "b", "c", "d", "e", "f"),
    target = rep(0.45, 6)
  )
  temperatures <- numeric()
  mock_chat <- new_test_chat()
  testthat::local_mocked_bindings(
    chat_structured_parts = function(llm, prompt, output_type) {
      temperature <- llm$get_model_object()@params$temperature
      temperatures <<- c(temperatures, temperature)
      list(output = temperature)
    },
    .package = "dsprrr"
  )
  local_lm(mock_chat)

  spec <- llm_predict(
    mode = "regression",
    signature = "text -> output: number",
    temperature = parsnip::tune()
  ) |>
    parsnip::set_engine("dsprrr")
  workflow <- workflows::workflow() |>
    workflows::add_model(spec) |>
    workflows::add_variables(outcomes = target, predictors = text)
  param_info <- module_parameters(
    module(
      signature("text -> output: number"),
      config = list(params = list(temperature = 0.4))
    ),
    include = "temperature"
  )

  withr::local_seed(204)
  results <- tune::tune_bayes(
    workflow,
    resamples = rsample::vfold_cv(train, v = 2),
    param_info = param_info,
    initial = 3,
    iter = 1,
    metrics = yardstick::metric_set(yardstick::rmse),
    control = tune::control_bayes(
      allow_par = FALSE,
      extract = function(wf) workflows::extract_fit_parsnip(wf)$fit,
      seed = 204
    )
  )

  metrics <- tune::collect_metrics(results)
  expect_equal(nrow(metrics), 4L)
  expect_true(any(metrics$.iter == 1L))
  expect_gt(length(unique(metrics$mean)), 1L)

  extracts <- tune::collect_extracts(results)
  extracted_temperatures <- vapply(
    extracts$.extracts,
    function(x) x$config$params$temperature,
    numeric(1)
  )
  expect_equal(extracted_temperatures, extracts$temperature)
  expect_true(any(extracts$.iter == 1L))
  expect_setequal(
    sort(unique(temperatures)),
    sort(unique(extracts$temperature))
  )

  best <- tune::select_best(results, metric = "rmse")
  finalized <- tune::finalize_workflow(workflow, best)
  final_spec <- workflows::extract_spec_parsnip(finalized)
  expect_equal(
    rlang::get_expr(final_spec$args$temperature),
    best$temperature
  )

  fitted <- workflows::fit(finalized, data = train)
  final_module <- workflows::extract_fit_parsnip(fitted)$fit
  expect_equal(final_module$config$params$temperature, best$temperature)
})

test_that("predictions come from the output field that fits the outcome", {
  local_reset_cache()
  fit_and_predict <- function(signature, y, output) {
    x <- data.frame(text = c("x", "y"))
    fitted <- fit_llm_predict(x, y, signature = signature)
    local_lm(new_test_chat(chat_structured = function(...) output))
    predict <- if (is.numeric(y)) predict_llm_numeric else predict_llm_class
    predict(fitted, x)[[1L]]
  }
  labels <- factor(c("a", "b"))

  expect_identical(
    fit_and_predict(
      "text -> reasoning, label: enum('a', 'b')",
      labels,
      list(reasoning = "because", label = "a")
    ),
    factor(c("a", "a"), levels = c("a", "b"))
  )
  expect_identical(
    as.character(fit_and_predict(
      "text -> confidence: enum('low', 'high'), label: enum('a', 'b')",
      labels,
      list(confidence = "low", label = "b")
    )),
    c("b", "b")
  )
  expect_identical(
    fit_and_predict(
      "text -> reasoning, score: number",
      c(1, 2),
      list(reasoning = "because", score = 1.5)
    ),
    c(1.5, 1.5)
  )

  # A field named `output`, then the first field, when types do not settle it
  expect_identical(
    fit_and_predict(
      "text -> score: number, output: number",
      c(1, 2),
      list(score = 9, output = 2)
    ),
    c(2, 2)
  )
  expect_identical(
    as.character(fit_and_predict(
      "text -> label, reasoning",
      labels,
      list(label = "a", reasoning = "because")
    )),
    c("a", "a")
  )
})

test_that("predict_llm_class warns when a prediction is not an outcome level", {
  local_reset_cache()
  x <- data.frame(text = "x")
  fitted <- fit_llm_predict(
    x,
    factor("a", levels = c("a", "b")),
    signature = "text -> reasoning, label"
  )
  local_lm(new_test_chat(
    chat_structured = function(...) list(reasoning = "because", label = "a")
  ))

  expect_warning(
    predictions <- predict_llm_class(fitted, x),
    "not levels of the outcome"
  )
  expect_identical(predictions$.pred_class, factor(NA, levels = c("a", "b")))
})
