# Run heterogeneous modules in parallel on the same input

`parallel()` combines two or more modules (possibly with different
output signatures or module types) into a single `ParallelModule` that
fans one input out to every branch and collects the results into a named
list (or a custom `.combine` output). Like
[`pipeline()`](https://jameshwade.github.io/dsprrr/reference/pipeline.md)
and
[`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md),
a `ParallelModule` composes with `%>>%`, participates in
[`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md),
saves and reloads with
[`save_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
/
[`load_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md),
and emits nested lifecycle and OpenTelemetry spans.

## Usage

``` r
parallel(
  ...,
  .modules = NULL,
  .combine = NULL,
  .on_error = c("error", "null"),
  .output_type = NULL,
  .config = list(),
  .chat = NULL
)
```

## Arguments

- ...:

  Named or unnamed Module objects to run as branches. Cannot be combined
  with `.modules`.

- .modules:

  Optional list of Module objects as an alternative to `...`.

- .combine:

  Optional function taking the named list of branch outputs and
  returning a combined output. When `NULL` (default), returns the named
  list directly.

- .on_error:

  Behavior when a branch fails: `"error"` (the default) aborts with
  class `dsprrr_parallel_branch_error`; `"null"` warns, stores `NULL`
  for that branch, and returns the remaining branch outputs.

- .output_type:

  Optional ellmer output type overriding the inferred output schema when
  `.combine` is provided.

- .config:

  Optional list of module configuration parameters.

- .chat:

  Optional default ellmer Chat object for branches that do not carry
  their own Chat.

## Value

A `ParallelModule` R6 object.

## Details

### Collection inputs

A collection can represent a single example. For instance, a Flex branch
with an array input receives the entire array, even when it is empty.
Both [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) and
[`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
preserve these inputs.

### Concurrency

- `run(par_mod, ...)`: executes branches sequentially by default, using
  isolated cloned Chats when a shared `.llm` is supplied.

- `run(par_mod, ..., .concurrency = concurrency_control(backend = "mirai"))`:
  dispatches branches concurrently across local `mirai` workers. The
  parent process delivers nested lifecycle events in branch order after
  the workers return. Workers omit payloads unless a listener requests
  them and apply default redaction before returning them to the parent.

- `run_async(par_mod, ...)`: launches all branches concurrently on the
  `promises` event loop via
  [`promises::promise_all()`](https://rstudio.github.io/promises/reference/promise_all.html),
  combining async prediction / ReAct / nested parallel branches with
  synchronous callable branches seamlessly.

### Pipeline composition

With `.combine = NULL` (the default), `parallel()` produces a named list
whose fields match the branch names, so it can fan out and fan back into
a downstream synthesis step with `%>>%`:
`parallel(sentiment = sent_mod, summary = sum_mod) %>>% synthesize_mod`.

## See also

Other composition:
[`as_reward_fn()`](https://jameshwade.github.io/dsprrr/reference/as_reward_fn.md),
[`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
[`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md),
[`module-graph`](https://jameshwade.github.io/dsprrr/reference/module-graph.md),
[`pipeline()`](https://jameshwade.github.io/dsprrr/reference/pipeline.md),
[`reduce_best_by_metric()`](https://jameshwade.github.io/dsprrr/reference/reduce_best_by_metric.md),
[`reduce_first()`](https://jameshwade.github.io/dsprrr/reference/reduce_first.md),
[`reduce_majority()`](https://jameshwade.github.io/dsprrr/reference/reduce_majority.md),
[`reduce_weighted_vote()`](https://jameshwade.github.io/dsprrr/reference/reduce_weighted_vote.md),
[`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md),
[`step()`](https://jameshwade.github.io/dsprrr/reference/step.md),
[`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md)

## Examples

``` r
upper <- module_fn("text -> upper", function(text) list(upper = toupper(text)))
nchars <- module_fn("text -> n: integer", function(text) list(n = nchar(text)))

both <- parallel(upper = upper, length = nchars)
run(both, text = "hello")
#> $upper
#> $upper$upper
#> [1] "HELLO"
#> 
#> 
#> $length
#> $length$n
#> [1] 5
#> 
#> 

# Fan-out into a downstream synthesis step
summarize <- module_fn(
  "upper, length -> report",
  function(upper, length) list(report = paste0(upper$upper, " (", length$n, ")"))
)
run(both %>>% summarize, text = "hello")
#> $report
#> [1] "HELLO (5)"
#> 
```
