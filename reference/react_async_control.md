# Create control for asynchronous ReAct execution

Controls progress reporting, tool execution concurrency (`"sequential"`
or `"concurrent"`), and cancellation (`"cooperative"` or `"hard"`) for
asynchronous
[`react()`](https://jameshwade.github.io/dsprrr/reference/react.md)
execution via
[`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md).

In `"cooperative"` mode (the default), `$cancel()` is checked between
provider requests and tool calls; it waits for any in-flight request or
tool to finish before settling. Calling `$abort()` (or `$cancel()` when
`abort_mode = "hard"`) performs an immediate hard abort: it invokes
registered `$on_abort()` teardown handlers, cleans up Chat hooks and
tools, records the partial trace, and immediately rejects the pending
[`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
promise without waiting for a stalled async provider or tool promise to
settle. Note that R cannot preempt a blocking synchronous C/R
computation on the main thread; register teardown callbacks via
`$on_abort()` to terminate background processes or async handles.

Progress callback errors reject the async call after cleanup. A failed
or cancelled call can leave partial native history; requested tool calls
and actual tool results are recorded separately, without replaying
tools.

## Usage

``` r
react_async_control(
  on_progress = NULL,
  tool_mode = c("sequential", "concurrent"),
  abort_mode = c("cooperative", "hard")
)
```

## Arguments

- on_progress:

  Optional function called with progress event lists. Events include a
  sequence number and trace correlation fields, but never include
  prompts, tool arguments, or reasoning content.

- tool_mode:

  How ellmer executes multiple tool calls requested in a single
  assistant turn: `"sequential"` (the default) or `"concurrent"`.

- abort_mode:

  Default cancellation semantics for `$cancel()`: `"cooperative"` (the
  default, checks between requests/tools) or `"hard"` (immediately
  rejects pending async promises and invokes `$on_abort()` teardown
  handlers). Calling `$abort()` always performs a hard abort.

## Value

A one-invocation control object with methods `$cancel(reason)`,
`$abort(reason)`, `$on_abort(handler)`, `$is_cancelled()`,
`$is_aborted()`, `$cancel_reason()`, `$tool_mode()`, and
`$abort_mode()`.

## Examples

``` r
control <- react_async_control(tool_mode = "concurrent")
control$is_cancelled()
#> [1] FALSE
control$cancel("User requested a stop")
control$is_cancelled()
#> [1] TRUE
control$cancel_reason()
#> [1] "User requested a stop"
```
