# Create an OpenTelemetry lifecycle event listener

`otel_lifecycle_listener()` builds a
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md)
consumer that emits OpenTelemetry semantic parent spans for dsprrr
execution structure (modules, pipeline steps, evaluation runs and
epochs, and optimizer compilations and trials) while delegating provider
chat and tool spans to `ellmer`'s native OpenTelemetry instrumentation
so provider spans are never duplicated.

Use
[`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)
or
[`local_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)
for scoped tracing, or attach this listener directly with
[`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md)
or `module$add_listener()`.

## Usage

``` r
otel_lifecycle_listener(
  tracer_name = "io.github.jameshwade.dsprrr",
  record_events = TRUE,
  include_payloads = FALSE,
  redact = NULL
)
```

## Arguments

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

## Value

A `dsprrr_lifecycle_listener` (with subclass `dsprrr_otel_listener`).

## Details

### Span hierarchy and `ellmer` integration

When an OpenTelemetry tracer provider is active (for example via the
`otelsdk` package), this listener creates internal parent spans for:

- `dsprrr.module <class>`: module runs

- `dsprrr.pipeline.step <step>`: pipeline steps

- `dsprrr.evaluate <class>` and `dsprrr.evaluate.epoch <epoch>`:
  evaluations

- `dsprrr.optimize <optimizer>` and `dsprrr.optimize.trial <trial>`:
  optimization compilations and trials

- `dsprrr.rlm.tool <tool>`: host-side RLM tool executions (which do not
  go through `ellmer`'s tool loop)

Standard provider (`chat_structured`, `chat`) and `ellmer`-managed ReAct
tool lifecycle events intentionally do **not** emit separate dsprrr
spans; instead, dsprrr keeps its semantic parent span active so
`ellmer`'s native `chat` and `execute_tool` spans automatically attach
as children under the same trace.

When `record_events = TRUE` (the default), cache lookups/stores,
per-example evaluation outcomes, and stream status updates are attached
as lightweight span events on the active parent span.

When no OpenTelemetry tracer provider is enabled
(`!otel::is_tracing_enabled()`), the listener is a fast no-op.

## See also

Other observability:
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
[`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md),
[`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
[`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)

## Examples

``` r
if (rlang::is_installed("otel")) {
  listener <- otel_lifecycle_listener()
  listener
}
#> <dsprrr_lifecycle_listener: "otel:io.github.jameshwade.dsprrr">
#> • Components: module, pipeline_step, evaluation, evaluation_epoch, optimizer,
#>   optimizer_trial, tool, cache, evaluation_example, stream
#> • Phases: all
#> • Payloads: omitted
```
