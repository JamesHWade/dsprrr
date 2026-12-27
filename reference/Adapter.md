# Base Adapter class for prompt formatting and output parsing

Adapters decouple a
[`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
and
[`module()`](https://jameshwade.github.io/dsprrr/reference/module.md)
from how prompts are rendered for a language model and how responses are
parsed back into typed R values (analogous to DSPy's `Adapter` layer).

Adapter demonstrations show the input and final answer. Intermediate
tool trajectories are included only by the native prompt formatter.

Custom subclasses of Adapter must implement both
[`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md)
and
[`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md).
Formatting returns one prompt string and accepts `template_prompt`
through `...`. When `include_instructions = FALSE` is supplied through
`...`, the instructions are already in the system message. Omit them
from the user prompt. Parsing returns a typed prediction. The base class
alone cannot execute a request.

Built-in adapters:

- [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md):
  prefers `ellmer`'s native structured outputs (`chat_structured()`),
  with automatic fallback to text JSON extraction and repair on failure.

- [`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md):
  formats inputs, demonstrations, and outputs with DSPy-style
  `[[ ## field ## ]]` section markers over plain `chat()`, falling back
  to
  [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)
  if parsing fails.

Activate an adapter on a module via
`config = list(adapter = ChatAdapter())` or scope one across calls with
[`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)
/
[`local_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md).
When no adapter is configured, `dsprrr` uses its direct
`chat_structured()` path unchanged.

## Usage

``` r
Adapter(use_native_function_calling = TRUE, fallback = TRUE)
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

## Value

An S7 `Adapter` object.

## See also

Other adapters:
[`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md),
[`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md),
[`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md),
[`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md),
[`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)

## Examples

``` r
ChatAdapter()
#> 
#> ── dsprrr::ChatAdapter 
#> • Native function calling: TRUE
#> • Fallback enabled: TRUE
JSONAdapter()
#> 
#> ── dsprrr::JSONAdapter 
#> • Native function calling: TRUE
#> • Fallback enabled: TRUE
#> • Native structured output: TRUE
#> • JSON repair: TRUE
```
