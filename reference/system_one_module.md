# Create a System One / Decisions API module

**\[experimental\]**

`system_one_module()` builds a module backed by a non-generative "System
One" decision model (such as TypeSafe Jev on OpenRouter's Decisions API,
TypeSafe's `/v1/systemone` endpoint, or local Ollama `/v1/systemone`).

Signature output fields map directly to System One decision primitives:

- `ellmer::type_enum(...)` -\> `"choice"` (or `"score"` when configured
  with
  [`decision_score()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md)
  in `decisions`)

- [`ellmer::type_boolean()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  -\> `"noul"` (binary predicate returning P(TRUE))

- [`ellmer::type_number()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  /
  [`ellmer::type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html)
  -\> `"score"`

Predictions return native R types matching `signature`, while calibrated
per-field probabilities, confidences, token counts, and costs are
recorded in structured metadata (compatible with
[`decision_evidence()`](https://jameshwade.github.io/dsprrr/reference/decision_evidence.md),
[`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md),
[`export_traces()`](https://jameshwade.github.io/dsprrr/reference/export_traces.md),
[`evaluate()`](https://jameshwade.github.io/dsprrr/reference/evaluate.md),
and
[`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md)).

## Usage

``` r
system_one_module(
  signature,
  model = "typesafe/jev-latest",
  provider = c("openrouter", "typesafe", "ollama"),
  base_url = NULL,
  api_key = NULL,
  criteria = list(),
  decisions = list(),
  state_fn = NULL,
  timeout = 30,
  name = NULL,
  config = list(),
  .transport = NULL
)
```

## Arguments

- signature:

  A
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  object or signature string whose output fields are boolean, enum, or
  numeric decision types.

- model:

  Model identifier sent in the request payload (default
  `"typesafe/jev-latest"`).

- provider:

  API provider preset: `"openrouter"` (default,
  `https://openrouter.ai/api/v1/decisions`), `"typesafe"`
  (`https://api.typesafe.ai/v1/systemone`), or `"ollama"`
  (`http://localhost:11434/v1/systemone`).

- base_url:

  Optional custom endpoint URL overriding the `provider` default (for
  example `"https://openrouter.ai/api/alpha/decisions"`).

- api_key:

  Optional API key string or zero-argument function returning the key.
  Defaults to `OPENROUTER_API_KEY` (for `"openrouter"`),
  `TYPESAFE_API_KEY` (for `"typesafe"`), or none (for `"ollama"`).

- criteria:

  Optional named list mapping output field names to option or rubric
  criteria descriptions sent to the decision model.

- decisions:

  Optional named list of
  [`decision_bool()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md),
  [`decision_choice()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md),
  or
  [`decision_score()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md)
  specs controlling thresholds, weights, cuts, and criteria.

- state_fn:

  Optional function `function(inputs)` returning a character string
  state passed to the API. Defaults to formatting the signature's inputs
  with optional instructions.

- timeout:

  Request timeout in seconds (default `30`).

- name:

  Optional module name stored in `config$name`.

- config:

  Optional configuration list.

- .transport:

  Optional transport function `function(body, url, headers)` returning a
  parsed response list, useful for offline testing or custom proxies.

## Value

A `SystemOneModule` (R6 subclass of `FnModule` / `Module`) ready for
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md),
[`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md),
and
[`evaluate()`](https://jameshwade.github.io/dsprrr/reference/evaluate.md).

## See also

Other decisions:
[`ReAnchor()`](https://jameshwade.github.io/dsprrr/reference/ReAnchor.md),
[`decision_evidence()`](https://jameshwade.github.io/dsprrr/reference/decision_evidence.md),
[`decision_settings()`](https://jameshwade.github.io/dsprrr/reference/decision_settings.md),
[`decision_types`](https://jameshwade.github.io/dsprrr/reference/decision_types.md),
[`with_decisions()`](https://jameshwade.github.io/dsprrr/reference/with_decisions.md)

Other program constructors:
[`chain_of_thought()`](https://jameshwade.github.io/dsprrr/reference/chain_of_thought.md),
[`code_act()`](https://jameshwade.github.io/dsprrr/reference/code_act.md),
[`flex()`](https://jameshwade.github.io/dsprrr/reference/flex.md),
[`module()`](https://jameshwade.github.io/dsprrr/reference/module.md),
[`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md),
[`multi_chain_comparison()`](https://jameshwade.github.io/dsprrr/reference/multi_chain_comparison.md),
[`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md),
[`rag_module()`](https://jameshwade.github.io/dsprrr/reference/rag_module.md),
[`react()`](https://jameshwade.github.io/dsprrr/reference/react.md),
[`rlm()`](https://jameshwade.github.io/dsprrr/reference/rlm.md),
[`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md)

## Examples

``` r
# Offline example using a mock transport
mock_transport <- function(body, url, headers) {
  list(
    answers = list(
      kind = list(
        choice = "bug",
        confidence = 0.94,
        probabilities = list(bug = 0.94, feature = 0.06)
      ),
      urgent = list(probability = 0.88)
    ),
    usage = list(prompt_tokens = 42L, completion_tokens = 0L, cost = 0.00004)
  )
}

sig <- signature(
  "issue -> kind: enum('bug', 'feature'), urgent: bool",
  instructions = "Triage incoming software issues."
)
triage <- system_one_module(
  sig,
  model = "typesafe/jev-latest",
  api_key = "demo-key",
  .transport = mock_transport
)
res <- run(
  triage,
  issue = "App crashes on launch",
  .return_format = "structured"
)
res$output
#> $kind
#> [1] "bug"
#> 
#> $urgent
#> [1] TRUE
#> 
decision_evidence(res)
#> # A tibble: 2 × 9
#>     row field  kind   value     probability score level confidence probabilities
#>   <int> <chr>  <chr>  <list>          <dbl> <dbl> <int>      <dbl> <list>       
#> 1     1 kind   choice <chr [1]>       NA       NA     0       0.94 <dbl [2]>    
#> 2     1 urgent bool   <lgl [1]>        0.88    NA    NA       0.76 <dbl [2]>    
```
