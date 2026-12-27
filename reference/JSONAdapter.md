# JSON adapter with native structured outputs and JSON-repair fallback

`JSONAdapter()` uses `ellmer`'s native structured output mode
(`chat_structured()`) when `use_native_structured_output = TRUE`. If the
provider call fails or `use_native_structured_output = FALSE`, it
prompts the model to emit JSON matching the signature's output schema
and parses the response with optional JSON repair (stripping code
fences, extracting the outermost JSON object, and removing trailing
commas).

## Usage

``` r
JSONAdapter(
  use_native_function_calling = TRUE,
  fallback = TRUE,
  use_native_structured_output = TRUE,
  repair_json = TRUE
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

- use_native_structured_output:

  Logical; try `chat_structured()` first before falling back to text
  JSON prompting (default `TRUE`).

- repair_json:

  Logical; attempt lightweight repair on slightly malformed JSON text
  (code fences, prose wrappers, trailing commas) (default `TRUE`).

## Value

An S7 `JSONAdapter` object.

## See also

Other adapters:
[`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md),
[`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md),
[`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md),
[`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md),
[`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)

## Examples

``` r
adapter <- JSONAdapter()
sig <- signature("question -> answer: string, confidence: number")
adapter_format(adapter, sig, list(question = "What is 2 + 2?"))
#> [1] "Given the fields `question`, produce the fields `answer`, `confidence`.\n\nRespond with a valid JSON object containing these fields:\n{\n  \"answer\": <string>,\n  \"confidence\": <number>\n}\n\n# Input: question\nquestion: What is 2 + 2?\n\nReturn ONLY the JSON object."
adapter_parse(adapter, '{"answer": "4", "confidence": 0.99}', sig@output_type)
#> $answer
#> [1] "4"
#> 
#> $confidence
#> [1] 0.99
#> 
```
