# Format a prompt using an Adapter

Format a prompt using an Adapter

## Usage

``` r
adapter_format(adapter, signature, inputs, demos = list(), ...)
```

## Arguments

- adapter:

  An
  [`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md)
  object (such as
  [`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md)
  or
  [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)).

- signature:

  A
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  object.

- inputs:

  Named list of input values.

- demos:

  Optional list of demonstration examples.

- ...:

  Additional arguments passed to adapter methods.

## Value

A character string prompt formatted by `adapter`.

## See also

Other adapters:
[`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md),
[`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md),
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md),
[`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md),
[`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)
