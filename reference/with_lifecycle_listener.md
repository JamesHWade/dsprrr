# Scope lifecycle listeners to a block of code or function

`with_lifecycle_listener()` evaluates `code` with one or more
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md)
handlers active in the task-local execution context.
`local_lifecycle_listener()` keeps them active until the calling
function returns.

## Usage

``` r
with_lifecycle_listener(listeners, code)

local_lifecycle_listener(listeners, .env = parent.frame())
```

## Arguments

- listeners:

  A
  [`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
  a function, or a list of them.

- code:

  Code to evaluate with `listeners` active.

- .env:

  The environment whose exit removes the listeners (cleanup uses
  [`withr::defer()`](https://withr.r-lib.org/reference/defer.html)).

## Value

`with_lifecycle_listener()` returns the value of `code`.
`local_lifecycle_listener()` returns `NULL` invisibly.

## Details

Listeners are stored in dsprrr's task-local execution context rather
than global mutable state. When the `promises` package is installed,
`with_lifecycle_listener()` propagates active listeners and parent call
IDs across
[`promises::then()`](https://rstudio.github.io/promises/reference/then.html),
[`coro::async()`](https://coro.r-lib.org/reference/async.html), and
[`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
callbacks without cross-talk between concurrent tasks.

Nested calls compose additively: events are delivered to both outer and
inner listeners. Passing plain functions automatically wraps them with
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md)
defaults (payloads omitted).

## See also

Other observability:
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
[`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md),
[`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md),
[`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)

## Examples

``` r
seen <- character()
mod <- module_fn("x -> y", function(x) list(y = x))
with_lifecycle_listener(
  function(e) {
    seen <<- c(seen, paste0(e$component_kind, ":", e$phase))
  },
  run(mod, x = "hi")
)
#> $y
#> [1] "hi"
#> 
seen
#> [1] "module:start" "module:end"  
```
