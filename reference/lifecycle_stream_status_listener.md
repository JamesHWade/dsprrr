# Adapt lifecycle stream events to a run_stream() status callback

`lifecycle_stream_status_listener()` wraps a legacy `on_status(event)`
callback from
[`run_stream()`](https://jameshwade.github.io/dsprrr/reference/run_stream.md)
as a
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md)
subscribed to `"stream"` lifecycle events.

## Usage

``` r
lifecycle_stream_status_listener(on_status)
```

## Arguments

- on_status:

  A function receiving a status list with `type`, `step`, `n_steps`,
  `module`, and (for field events) `field`.

## Value

A `dsprrr_lifecycle_listener` object.

## See also

Other observability:
[`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
[`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md),
[`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
[`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)

## Examples

``` r
status_events <- list()
listener <- lifecycle_stream_status_listener(function(ev) {
  status_events[[length(status_events) + 1L]] <<- ev
})
listener
#> <dsprrr_lifecycle_listener: "stream_status_adapter">
#> • Components: stream
#> • Phases: event
#> • Payloads: omitted
```
