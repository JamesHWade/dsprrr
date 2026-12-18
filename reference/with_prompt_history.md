# Scope prompt history to a block of code or function

`with_prompt_history()` evaluates `code` with an isolated task-local
prompt history store so
[`get_last_prompt()`](https://jameshwade.github.io/dsprrr/reference/get_last_prompt.md),
[`inspect_history()`](https://jameshwade.github.io/dsprrr/reference/inspect_history.md),
[`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md),
and
[`clear_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/clear_prompt_history.md)
record and inspect only calls made within that task.
`local_prompt_history()` does the same until the calling function exits.

## Usage

``` r
with_prompt_history(code, max_entries = NULL)

local_prompt_history(.env = parent.frame(), max_entries = NULL)
```

## Arguments

- code:

  Code to evaluate with an isolated prompt history store.

- max_entries:

  Optional positive integer limit for entries retained in this task's
  prompt history. `NULL` (the default) follows
  `options(dsprrr.prompt_history_max = )` (default 100).

- .env:

  The environment whose exit ends the scope: by default, the function
  that calls `local_prompt_history()` (cleanup uses
  [`withr::defer()`](https://withr.r-lib.org/reference/defer.html)).

## Value

`with_prompt_history()` returns the value of `code`.
`local_prompt_history()` returns `NULL` invisibly.

## Details

When the `promises` package is installed, `with_prompt_history()`
installs a promise domain so asynchronous continuations
([`promises::then()`](https://rstudio.github.io/promises/reference/then.html),
[`coro::async()`](https://coro.r-lib.org/reference/async.html),
[`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md))
retain their own history store without cross-talk between concurrent
tasks. Inside Shiny reactive contexts, dsprrr also isolates prompt
history per Shiny session automatically when no explicit scope is
active.

For concurrent async workflows, prefer `with_prompt_history()`, which
suspends and restores the scope across promise callbacks.
`local_prompt_history()` follows its calling frame. While a coroutine is
suspended, other tasks cannot see its local store. A
[`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
call captures the active store for its own completion.

## See also

Other inspection:
[`accessors`](https://jameshwade.github.io/dsprrr/reference/accessors.md),
[`clear_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/clear_prompt_history.md),
[`clear_traces()`](https://jameshwade.github.io/dsprrr/reference/clear_traces.md),
[`export_traces()`](https://jameshwade.github.io/dsprrr/reference/export_traces.md),
[`get_last_prompt()`](https://jameshwade.github.io/dsprrr/reference/get_last_prompt.md),
[`inspect_history()`](https://jameshwade.github.io/dsprrr/reference/inspect_history.md),
[`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md),
[`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md)

## Examples

``` r
with_prompt_history({
  inspect_history()
})
#> No LLM calls recorded yet
#> # A tibble: 0 × 0
```
