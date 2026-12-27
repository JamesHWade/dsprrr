# Chat adapter with DSPy `[[ ## field ## ]]` markers and JSON fallback

`ChatAdapter()` renders signature inputs, demonstrations, and output
schemas using DSPy-style `[[ ## field_name ## ]]` markers and parses the
model's plain-text response back into typed fields. When
`fallback = TRUE` (the default), parse failures automatically retry with
`fallback_adapter` (defaulting to
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)).

## Usage

``` r
ChatAdapter(
  use_native_function_calling = TRUE,
  fallback = TRUE,
  fallback_adapter = NULL
)
```

## Arguments

- use_native_function_calling:

  Logical; whether tool-calling modules such as
  [`react()`](https://jameshwade.github.io/dsprrr/reference/react.md)
  should use `ellmer`'s native tool-calling API (`TRUE`, default) or
  fall back to a text-based ReAct tool loop (`FALSE`).

- fallback:

  Logical; whether parse or structured-output failures should
  automatically fall back to a secondary parsing strategy (default
  `TRUE`).

- fallback_adapter:

  Optional `Adapter` used when `ChatAdapter` fails to parse the model
  output and `fallback = TRUE`. Defaults to `NULL`, which uses
  [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md).

## Value

An S7 `ChatAdapter` object.

## See also

Other adapters:
[`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md),
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md),
[`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md),
[`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md),
[`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)

## Examples

``` r
adapter <- ChatAdapter()
sig <- signature("question -> answer: string")
adapter_format(adapter, sig, list(question = "What is 2 + 2?"))
#> [1] "Given the fields `question`, produce the fields `answer`.\n\nYour input fields are:\n- `question`: Input: question\n\nYour output fields are:\n- `answer` (string)\n\nAll interactions will be structured in the following format, with the appropriate values filled in:\n[[ ## answer ## ]]\n{answer}\n[[ ## completed ## ]]\n\n[[ ## question ## ]]\nWhat is 2 + 2?\nRespond with the corresponding output fields, starting with `[[ ## answer ## ]]`, and ending with `[[ ## completed ## ]]`."
adapter_parse(
  adapter,
  "[[ ## answer ## ]]\n4\n\n[[ ## completed ## ]]",
  sig@output_type
)
#> $answer
#> [1] "4"
#> 
```
