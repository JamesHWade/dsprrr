# Per-trial metrics from a grid search

`module_metrics()` returns one row per grid-search trial recorded on a
module by
[`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md)
(or
[`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md)),
summarizing per-example scores and optionally computing yardstick
metrics on each trial's predictions.

## Usage

``` r
module_metrics(module, metrics = NULL, truth = NULL, estimate = NULL, ...)
```

## Arguments

- module:

  A module.

- metrics:

  Optional yardstick metric function, list of yardstick metric
  functions, or
  [`yardstick::metric_set()`](https://yardstick.tidymodels.org/reference/metric_set.html).

- truth, estimate:

  Column names (as strings or bare symbols) for the yardstick metrics.
  Required when `metrics` is supplied. If `estimate` is not a column in
  the evaluation data frame, predictions are extracted from
  `evaluation$predictions` (looking up a matching output field name when
  predictions are named lists).

- ...:

  Passed to the yardstick metrics.

## Value

A tibble with one row per trial and columns `trial_id`, `score`,
`mean_score` (the trial score), `median_score`, `std_dev`,
`n_evaluated`, `n_errors`, `params` (list-column of the trial's
parameters), `scores` and `yardstick`.

## Details

In-session grid-search runs store per-example evaluation results in
`module$state$optimization_history`, allowing `module_metrics()` to
compute `median_score`, `std_dev`, `n_evaluated`, `n_errors`, `scores`,
and `yardstick` metrics for each trial. Programs restored from disk
artifacts do not retain per-example evaluation objects, so those columns
fall back to `NA`, empty numeric vectors, or `NULL`.

## See also

Other grid search:
[`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md),
[`module_parameters()`](https://jameshwade.github.io/dsprrr/reference/module_parameters.md),
[`module_trials()`](https://jameshwade.github.io/dsprrr/reference/module_trials.md),
[`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md)

## Examples

``` r
# Without trials the result is an empty tibble with these columns
module_metrics(module(signature("text -> sentiment")))
#> # A tibble: 0 × 10
#> # ℹ 10 variables: trial_id <int>, score <dbl>, mean_score <dbl>,
#> #   median_score <dbl>, std_dev <dbl>, n_evaluated <int>, n_errors <int>,
#> #   params <list>, scores <list>, yardstick <list>
```
