# Enable OpenTelemetry tracing for a block of code or function

`with_otel_tracing()` evaluates `code` with an
[`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md)
active in the task-local execution context so dsprrr operations emit
OpenTelemetry parent spans around `ellmer`'s native provider and tool
spans. `local_otel_tracing()` keeps tracing active until the calling
function exits.

## Usage

``` r
with_otel_tracing(
  code,
  tracer_name = "io.github.jameshwade.dsprrr",
  record_events = TRUE,
  include_payloads = FALSE,
  redact = NULL
)

local_otel_tracing(
  .env = parent.frame(),
  tracer_name = "io.github.jameshwade.dsprrr",
  record_events = TRUE,
  include_payloads = FALSE,
  redact = NULL
)
```

## Arguments

- code:

  Code to evaluate with OpenTelemetry tracing active.

- tracer_name:

  Character scalar naming the OpenTelemetry instrumentation scope.
  Defaults to `"io.github.jameshwade.dsprrr"`.

- record_events:

  Logical scalar. When `TRUE` (the default), record cache, evaluation
  example, and stream lifecycle events as span events on the enclosing
  parent span.

- include_payloads:

  Logical scalar. When `FALSE` (the default), prompts, inputs, and
  outputs are omitted. When `TRUE`, redacted payloads are attached as
  JSON attributes. Span status descriptions stay generic even when the
  payload includes redacted error details.

- redact:

  Optional redaction function forwarded to
  [`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md)
  when `include_payloads = TRUE`.

- .env:

  The environment whose exit ends tracing (cleanup uses
  [`withr::defer()`](https://withr.r-lib.org/reference/defer.html)).

## Value

`with_otel_tracing()` returns the value of `code`.
`local_otel_tracing()` returns `NULL` invisibly.

## Details

When the `promises` package is installed, `with_otel_tracing()` and
`local_otel_tracing()` also install `promises`' OpenTelemetry promise
domain so active spans propagate across asynchronous callbacks.

## See also

Other observability:
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
[`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md),
[`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md),
[`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md)

## Examples

``` r
if (rlang::is_installed("otel")) {
  mod <- module_fn("text -> reply", function(text) list(reply = toupper(text)))
  with_otel_tracing(run(mod, text = "hello"))
}
#> $reply
#> [1] "HELLO"
#> 
```
