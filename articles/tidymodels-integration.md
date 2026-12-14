# Use dsprrr with tidymodels

Use `yardstick` to score predictions and `dials` to build parameter
grids for
[`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md).
For a tidymodels workflow, wrap a zero-shot module in the
[`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md)
model specification and use `tune_bayes()` to search for settings.

``` r

library(dsprrr)
```

## Score predictions with yardstick

Run the module over a data frame with
[`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md),
which keeps every column and adds a `result` list-column. Turn the
predicted field into a factor with the truth’s levels, and any
`yardstick` metric works:

``` r

library(yardstick)

reviews <- tibble::tibble(
  text = c("Arrived broken.", "Works great.", "It's a chair."),
  sentiment = factor(c("negative", "positive", "neutral"))
)
classify <- module(
  signature("text -> sentiment: enum('negative', 'neutral', 'positive')")
)

scored <- run_dataset(
  classify,
  reviews,
  .llm = ellmer::chat_openai(model = "gpt-6-luna")
)
scored$.pred_class <- factor(
  vapply(
    scored$result,
    \(r) if (is.list(r)) r$sentiment else NA_character_,
    character(1)
  ),
  levels = levels(scored$sentiment)
)

accuracy(scored, truth = sentiment, estimate = .pred_class)
conf_mat(scored, truth = sentiment, estimate = .pred_class)
```

A row whose call failed holds `NA` in `result`, hence the
[`is.list()`](https://rdrr.io/r/base/list.html) check. Setting `levels`
matters: `yardstick` refuses a prediction factor whose levels differ
from the truth’s, which happens whenever some class is never predicted.

## Build grids with dials

[`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md),
[`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md), and
[`reasoning_effort()`](https://jameshwade.github.io/dsprrr/reference/reasoning_effort.md)
are `dials` parameter objects
([`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md)
and [`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md)
default to `[0, 1]`):

``` r

temperature()
#> Temperature (quantitative)
#> Range: [0, 1]
reasoning_effort()
#> Reasoning Effort (qualitative)
#> 3 possible values include:
#> 'low', 'medium', and 'high'
dials::grid_regular(temperature(), levels = 3)
#> # A tibble: 3 × 1
#>   temperature
#>         <dbl>
#> 1         0  
#> 2         0.5
#> 3         1
```

[`module_parameters()`](https://jameshwade.github.io/dsprrr/reference/module_parameters.md)
suggests a `dials` parameter set for a module, swapping
`temperature`/`top_p` for `reasoning_effort` when `model` looks like a
reasoning model (pass `include` to pick only the knobs you want):

``` r

classify <- module(
  signature("text -> sentiment: enum('negative', 'neutral', 'positive')")
)
knobs <- c("temperature", "top_p", "reasoning_effort")
module_parameters(classify, model = "claude-sonnet-4-5", include = knobs)
#> Collection of 2 parameters for tuning
#> 
#>   identifier        type    object
#>  temperature temperature nparam[+]
#>        top_p       top_p nparam[+]
#> 
module_parameters(classify, model = "gpt-6-luna", include = knobs)
#> Collection of 1 parameters for tuning
#>        identifier             type    object
#>  reasoning_effort reasoning_effort dparam[+]
#> 
```

[`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md)
accepts a `dials` grid directly, or a
[`dials::parameters()`](https://dials.tidymodels.org/reference/parameters.html)
set to build one from. It evaluates each row and keeps the best settings
on the module:

``` r

optimize_grid(
  classify,
  data = reviews,
  metric = metric_exact_match(field = "sentiment"),
  grid = dials::grid_regular(temperature(), levels = 3),
  # gpt-6-luna accepts temperature only with reasoning turned off
  .llm = ellmer::chat_openai(
    model = "gpt-6-luna",
    params = ellmer::params(reasoning_effort = "none")
  )
)
module_trials(classify)
```

To tune how much a reasoning model thinks instead, sweep a
[`reasoning_effort()`](https://jameshwade.github.io/dsprrr/reference/reasoning_effort.md)
grid; see [Models, providers and
streaming](https://jameshwade.github.io/dsprrr/articles/models-and-providers.md).

## The parsnip model

When `parsnip` is loaded, dsprrr registers a model type,
[`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md),
with the `"dsprrr"` engine for classification and regression:

``` r

library(parsnip)

reviews <- tibble::tibble(
  text = c("Arrived broken.", "Works great.", "It's a chair."),
  sentiment = factor(c("negative", "positive", "neutral"))
)

spec <- llm_predict(
  mode = "classification",
  signature = "text -> sentiment: enum('negative', 'neutral', 'positive')",
  temperature = 0
) |>
  set_engine("dsprrr")

fitted <- fit_xy(spec, x = reviews["text"], y = reviews$sentiment)
fitted
#> parsnip model object
#> ── PredictModule ──
#> 
#> ── Signature
#> 
#> ── Signature ──
#> 
#> ── Inputs
#> • text: "string" - Input: text
#> 
#> ── Output
#> Type: "object(sentiment: enum(negative, neutral, positive))"
#> 
#> ── Instructions
#> Given the fields `text`, produce the fields `sentiment`.
```

Fitting builds a zero-shot module from `signature` (or, without one,
derives it from the predictor names and outcome levels), stores
`temperature` and `top_p` in the module’s config, and makes no model
calls. Use
[`fit_xy()`](https://generics.r-lib.org/reference/fit_xy.html) (or
[`workflows::add_variables()`](https://workflows.tidymodels.org/reference/add_variables.html))
rather than a formula for free-text columns: R’s formula interface
converts character predictors into factors with fixed training levels,
which rejects unseen text at prediction time.

[`predict()`](https://rdrr.io/r/stats/predict.html) runs the module on
`new_data` using the default Chat (set with
[`set_default_chat()`](https://jameshwade.github.io/dsprrr/reference/get_default_chat.md)
or
[`local_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md))
and returns `.pred_class` (preserving the training factor’s levels) or
`.pred`:

``` r

set_default_chat(
  ellmer::chat_openai(
    model = "gpt-6-luna",
    params = ellmer::params(reasoning_effort = "none")
  )
)
predict(fitted, new_data = tibble::tibble(text = c("Best purchase ever!", "Total junk.")))
#> # A tibble: 2 x 1
#>   .pred_class
#>   <fct>
#> 1 positive
#> 2 negative
```

## Tune with Bayesian search

Suppose you want to predict a star rating from a review. Mark
`temperature` with
[`parsnip::tune()`](https://hardhat.tidymodels.org/reference/tune.html)
and pass the ranges from
[`module_parameters()`](https://jameshwade.github.io/dsprrr/reference/module_parameters.md)
to
[`tune::tune_bayes()`](https://tune.tidymodels.org/reference/tune_bayes.html).
The search starts with three temperatures and uses a Gaussian process to
propose up to five more based on the observed errors.

Use a default Chat that accepts a temperature setting. Each candidate
predicts six held-out reviews across two folds, so this small example
can make 48 prediction requests before any retries. Use a larger,
representative set of labeled reviews to choose settings for an
application.

``` r

reviews <- tibble::tibble(
  text = c(
    "Arrived broken.", "Works great.", "It's a chair.",
    "Wobbles a little.", "Excellent quality.", "A useful chair."
  ),
  rating = c(1, 5, 3, 2, 5, 4)
)

task <- "text -> stars_out_of_five: number"
predictor <- module(
  signature(task),
  config = list(params = list(temperature = 0.4))
)

spec <- llm_predict(
  mode = "regression",
  signature = task,
  temperature = parsnip::tune()
) |>
  parsnip::set_engine("dsprrr")

workflow <- workflows::workflow() |>
  workflows::add_model(spec) |>
  workflows::add_variables(outcomes = rating, predictors = text)

set.seed(204)
results <- tune::tune_bayes(
  workflow,
  resamples = rsample::vfold_cv(reviews, v = 2),
  param_info = module_parameters(predictor, include = "temperature"),
  initial = 3,
  iter = 5,
  metrics = yardstick::metric_set(yardstick::rmse),
  control = tune::control_bayes(allow_par = FALSE, seed = 204)
)

best <- tune::select_best(results, metric = "rmse")
final_workflow <- tune::finalize_workflow(workflow, best)
final_fit <- workflows::fit(final_workflow, data = reviews)
```

For evaluation with graded or repeated samples, see [Evaluate with
vitals](https://jameshwade.github.io/dsprrr/articles/vitals-recipes.md).
