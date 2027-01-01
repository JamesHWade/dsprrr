# LLM model specification for parsnip

`llm_predict()` creates a parsnip model specification whose "dsprrr"
engine predicts with a dsprrr module, for classification or regression
on text columns. `temperature` and `top_p` can be marked for tuning with
`tune()`. See
[`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md)
and [`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md).
Use [`stats::update()`](https://rdrr.io/r/stats/update.html) to change a
parameter. To compare settings in a workflow, use
[`tune::tune_grid()`](https://tune.tidymodels.org/reference/tune_grid.html)
or
[`tune::tune_bayes()`](https://tune.tidymodels.org/reference/tune_bayes.html).
Pass the result of
[`module_parameters()`](https://jameshwade.github.io/dsprrr/reference/module_parameters.md)
as `param_info` to use ranges inferred from a module's configuration.

## Usage

``` r
llm_predict(
  mode = "classification",
  signature = NULL,
  temperature = NULL,
  top_p = NULL
)
```

## Arguments

- mode:

  `"classification"` (the default) or `"regression"`.

- signature:

  Optional signature string or
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  object for the module. `NULL` derives one from the data when fitting.

- temperature:

  Sampling temperature for the module, or `tune()`.

- top_p:

  Nucleus sampling parameter for the module, or `tune()`.

## Value

A parsnip model specification of class `llm_predict`.

## Details

The engine is registered automatically when parsnip is loaded (see
[`register_dsprrr_engine()`](https://jameshwade.github.io/dsprrr/reference/register_dsprrr_engine.md)).
Fitting builds a Predict module from the predictor columns and the
outcome: an enum output with the outcome's levels for classification, or
a number for regression, unless you give a `signature`. Prediction runs
the module on the new data with the default chat (see
[`dsp_configure()`](https://jameshwade.github.io/dsprrr/reference/dsp_configure.md));
a fitted model makes no model calls until it predicts.

If a `signature` has several output fields, such as
`"text -> reasoning, label: enum('a', 'b')"`, the prediction comes from
the field named `output` if there is one. Otherwise it comes from the
only field whose type fits the outcome: an enum that shares values with
the outcome's levels, or a number for regression. If no field or more
than one fits, the first field is used.

Use
[`parsnip::fit_xy()`](https://generics.r-lib.org/reference/fit_xy.html)
(or
[`workflows::add_variables()`](https://workflows.tidymodels.org/reference/add_variables.html))
rather than a formula when predictors are free-text character columns:
R's formula interface converts character columns to factors with fixed
training levels, which rejects unseen text at prediction time.

## See also

Other integrations:
[`as_dsprrr_metric()`](https://jameshwade.github.io/dsprrr/reference/as_dsprrr_metric.md),
[`as_dsprrr_traces()`](https://jameshwade.github.io/dsprrr/reference/as_dsprrr_traces.md),
[`as_ellmer_tool()`](https://jameshwade.github.io/dsprrr/reference/as_ellmer_tool.md),
[`as_vitals_cost()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_cost.md),
[`as_vitals_samples()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_samples.md),
[`as_vitals_solver()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_solver.md),
[`as_vitals_task()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_task.md),
[`create_search_tool()`](https://jameshwade.github.io/dsprrr/reference/create_search_tool.md),
[`ragnar_tool()`](https://jameshwade.github.io/dsprrr/reference/ragnar_tool.md),
[`reasoning_effort()`](https://jameshwade.github.io/dsprrr/reference/reasoning_effort.md),
[`register_dsprrr_engine()`](https://jameshwade.github.io/dsprrr/reference/register_dsprrr_engine.md),
[`summarize_traces_df()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces_df.md),
[`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md),
[`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md),
[`use_dsprrr_template()`](https://jameshwade.github.io/dsprrr/reference/use_dsprrr_template.md),
[`validate_workflow()`](https://jameshwade.github.io/dsprrr/reference/validate_workflow.md),
[`vitals_metrics`](https://jameshwade.github.io/dsprrr/reference/vitals_metrics.md)

## Examples

``` r
spec <- llm_predict(
  mode = "classification",
  signature = "text -> sentiment: enum('positive', 'negative', 'neutral')"
) |>
  parsnip::set_engine("dsprrr")
spec
#> 
#> ── LLM Predict Model Specification 
#> Mode: classification
#> Engine: dsprrr

# Mark a parameter for tuning
llm_predict(signature = "text -> sentiment", temperature = parsnip::tune())
#> 
#> ── LLM Predict Model Specification 
#> Mode: classification
#> Tuned: temperature
```
