# Pick the ensemble output that scores best against a known answer

`reduce_best_by_metric()` makes a reducer for
[`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md)
that scores every output with `metric` against an expected value and
returns the best one. When used in an ensemble, the expected value is
read from `expected_field` on each input row and is not passed to member
modules. The `attr(reducer, "set_expected")(value)` setter remains
available for direct reducer calls or inputs without that field.

## Usage

``` r
reduce_best_by_metric(metric, maximize = TRUE, expected_field = "expected")
```

## Arguments

- metric:

  A metric called as `metric(output, expected)`, such as
  `metric_f1(field = "answer")`. With a built-in metric and a `field`,
  set the expected value as a list containing that field.

- maximize:

  If `TRUE` (the default), return the highest-scoring output; if
  `FALSE`, the lowest.

- expected_field:

  Name of the input field containing the expected value. Defaults to
  `"expected"`. Choose a name distinct from the member inputs and
  runtime arguments (`module` and names starting with a dot). Set to
  `NULL` to use only the setter fallback.

## Value

A function `function(outputs, weights = NULL, expected = ...)` for the
`reduce_fn` argument of
[`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md),
with `"expected_field"` and `"set_expected"` attributes. The former lets
[`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md)
supply the expected value for each input row. The latter stores a
fallback value for direct calls.

## Details

Use this reducer to study member outputs on labeled data. It selects the
winner using the known answer, so its score overstates how well the
ensemble would predict an unknown answer. In
[`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md),
supply the expected values as a column, using a list column for
structured values. In
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md), a
single set of member inputs always takes one label, even if that label
contains several acceptable answers.

Calling the reducer on more than one output before an expected value is
set is an error. A metric error gives a warning and leaves that output
out. If no output can be scored, the reducer errors.

## See also

Other composition:
[`as_reward_fn()`](https://jameshwade.github.io/dsprrr/reference/as_reward_fn.md),
[`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
[`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md),
[`module-graph`](https://jameshwade.github.io/dsprrr/reference/module-graph.md),
[`parallel()`](https://jameshwade.github.io/dsprrr/reference/parallel.md),
[`pipeline()`](https://jameshwade.github.io/dsprrr/reference/pipeline.md),
[`reduce_first()`](https://jameshwade.github.io/dsprrr/reference/reduce_first.md),
[`reduce_majority()`](https://jameshwade.github.io/dsprrr/reference/reduce_majority.md),
[`reduce_weighted_vote()`](https://jameshwade.github.io/dsprrr/reference/reduce_weighted_vote.md),
[`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md),
[`step()`](https://jameshwade.github.io/dsprrr/reference/step.md),
[`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md)

## Examples

``` r
candidates <- list(
  module_fn("question -> answer", function(question) "Paris"),
  module_fn("question -> answer", function(question) "London")
)
model <- ensemble(candidates, reduce_fn = reduce_best_by_metric(
  metric_exact_match(field = "answer")
))
run(model, question = "Capital of England?", expected = list(answer = "London"))
#> $answer
#> [1] "London"
#> 

pick <- reduce_best_by_metric(metric_f1(field = "answer"))
attr(pick, "set_expected")(list(answer = "the capital is Paris"))
pick(list(
  list(answer = "Paris"),
  list(answer = "the capital of France is Paris")
))
#> $answer
#> [1] "the capital of France is Paris"
#> 
```
