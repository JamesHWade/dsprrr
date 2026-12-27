# Parse model output using an Adapter

Parse model output using an Adapter

## Usage

``` r
adapter_parse(adapter, response, output_type, ...)
```

## Arguments

- adapter:

  An
  [`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md)
  object (such as
  [`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md)
  or
  [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)).

- response:

  Character string (or already-structured value) returned by the model.

- output_type:

  An `ellmer` output type object (such as `signature@output_type`).

- ...:

  Additional arguments passed to adapter methods.

## Value

Parsed and type-coerced R output matching `output_type`.

## See also

Other adapters:
[`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md),
[`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md),
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md),
[`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md),
[`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)
