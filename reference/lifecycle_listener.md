# Create a lifecycle event listener

`lifecycle_listener()` builds a callback handler for dsprrr's unified
lifecycle event protocol, covering module runs, pipeline steps, provider
calls, tool invocations, cache activity, evaluation
runs/epochs/examples, optimizer compilations/trials, and streaming
status events.

Attach listeners to a block of code with
[`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md)
or
[`local_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
or to a single module instance with `module$add_listener()`.

## Usage

``` r
lifecycle_listener(
  callback,
  components = NULL,
  phases = NULL,
  include_payloads = FALSE,
  redact = NULL,
  name = NULL
)
```

## Arguments

- callback:

  A function taking one argument (a `dsprrr_lifecycle_event`).

- components:

  Optional character vector restricting which `component_kind` values
  trigger `callback`. `NULL` (default) receives all component kinds.

- phases:

  Optional character vector restricting which `phase` values trigger
  `callback` (`"start"`, `"end"`, `"error"`, `"event"`). `NULL`
  (default) receives all phases.

- include_payloads:

  Logical scalar. When `FALSE` (the default), prompts, inputs, and
  outputs are omitted (`event$payload` is `NULL`). Set to `TRUE` to opt
  in to redacted payloads.

- redact:

  Optional function `function(value, field, event)` used to redact
  payloads when `include_payloads = TRUE`. Defaults to dsprrr's built-in
  redactor, which strips credential-like keys and secret token patterns
  and truncates long values.

- name:

  Optional single non-empty character label for diagnostics.

## Value

An object of class `dsprrr_lifecycle_listener`.

## Details

### Event schema

Each event passed to `callback` is a list of class
`dsprrr_lifecycle_event` with stable fields:

- `schema_version`: integer schema version (currently `1L`).

- `event_id`: unique character identifier for this event.

- `call_id`: character identifier shared by the `"start"`, `"event"`,
  and `"end"` / `"error"` events of one operation.

- `parent_id`: `call_id` of the enclosing operation, or `NA_character_`
  at the root. Preserved across synchronous, asynchronous (`promises`),
  and parallel execution.

- `component_kind`: one of `"module"`, `"pipeline_step"`, `"provider"`,
  `"tool"`, `"cache"`, `"evaluation"`, `"evaluation_epoch"`,
  `"evaluation_example"`, `"optimizer"`, `"optimizer_trial"`, or
  `"stream"`.

- `component_name`: human-readable name (module class, step name, tool
  name, optimizer class, etc.).

- `phase`: `"start"`, `"end"`, `"error"`, or `"event"`.

- `timestamp`: `POSIXct` timestamp when the event was recorded.

- `duration_ms`: elapsed milliseconds on `"end"` / `"error"`, or
  `NA_real_` on `"start"` / `"event"`.

- `status`: `"running"`, `"ok"`, `"error"`, `"interrupted"`, or a
  component-specific point status (e.g. `"hit"`, `"miss"`, `"store"`,
  `"bypass"` for cache events).

- `error`: `NULL`, or `list(message, class)` with a generic message and
  the original error classes. The caller still receives the original
  error.

- `usage`: safe usage metadata list (`tokens_in`, `tokens_out`,
  `cached_tokens`, `cost`, `model`, `provider`, `cache_status`,
  `provider_calls`), or `NULL`.

- `attributes`: non-sensitive structured metadata for the event.

- `payload`: `NULL` unless `include_payloads = TRUE`, in which case
  prompts, inputs, tool arguments, outputs, and error details
  (`error_message`) pass through `redact`. The default redactor removes
  credential-like keys and token patterns and truncates long strings.

### Error isolation

Errors raised inside `callback` or `redact` emit a warning of class
`dsprrr_lifecycle_listener_warning` and never alter the execution result
or prevent other listeners from running.

## See also

Other observability:
[`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md),
[`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md),
[`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
[`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)

## Examples

``` r
events <- list()
collector <- lifecycle_listener(
  callback = function(event) {
    events[[length(events) + 1L]] <<- event
  },
  components = c("module", "provider")
)

mod <- module_fn("text -> reply", function(text) list(reply = toupper(text)))
with_lifecycle_listener(collector, run(mod, text = "hello"))
#> $reply
#> [1] "HELLO"
#> 
vapply(events, function(e) paste(e$component_kind, e$phase, sep = ":"), character(1))
#> [1] "module:start" "module:end"  
```
