# Scope an Adapter to a block of code or function

`with_adapter()` evaluates `code` with a task-local
[`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md)
(such as
[`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md)
or
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)).
`local_adapter()` binds the adapter until the calling function exits.
`get_adapter()` returns the currently scoped adapter, or `NULL` when
none is active.

Modules that specify `config = list(adapter = ...)` take precedence over
the scoped adapter.

## Usage

``` r
with_adapter(adapter, code)

local_adapter(adapter, .env = parent.frame())

get_adapter()
```

## Arguments

- adapter:

  An
  [`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md)
  object, or `NULL` to clear the scoped adapter within the block.

- code:

  Expression to evaluate with the scoped adapter.

- .env:

  Environment whose exit ends the scope for `local_adapter()`.

## Value

`with_adapter()` returns the value of `code`. `local_adapter()` returns
`NULL` invisibly. `get_adapter()` returns the active `Adapter` or
`NULL`.

## See also

Other adapters:
[`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md),
[`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md),
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md),
[`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md),
[`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md)

## Examples

``` r
get_adapter()
#> NULL
with_adapter(ChatAdapter(), {
  get_adapter()
})
#> 
#> ── dsprrr::ChatAdapter 
#> • Native function calling: TRUE
#> • Fallback enabled: TRUE
```
