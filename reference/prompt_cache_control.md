# Configure provider-side prompt caching

`prompt_cache_control()` configures how `dsprrr` separates a module's
static prompt prefix (signature instructions and few-shot
demonstrations) from per-call inputs so model providers can cache the
stable prefix across calls.

When enabled, static instructions and demonstrations are placed in the
request's `system_prompt` on a cloned Chat instead of being concatenated
into the user message with per-call inputs:

- **Anthropic**
  ([`ellmer::chat_anthropic()`](https://ellmer.tidyverse.org/reference/chat_anthropic.html)):
  `ellmer` automatically marks the system prompt with `cache_control`
  using the Chat's `cache` TTL (or the override supplied via `ttl`).

- **OpenAI**
  ([`ellmer::chat_openai()`](https://ellmer.tidyverse.org/reference/chat_openai.html)):
  placing the static prefix in the leading system message enables
  automatic prefix caching, and optional `cache_key` / `retention`
  values are forwarded as `prompt_cache_key` and
  `prompt_cache_retention`.

- **Other providers** (e.g., Google Gemini, AWS Bedrock): benefit from a
  stable leading system prompt and, for Bedrock, optional `ttl` cache
  point configuration.

## Usage

``` r
prompt_cache_control(
  enabled = TRUE,
  prefix = c("instructions_and_demos", "instructions", "none"),
  ttl = NULL,
  cache_key = NULL,
  retention = NULL
)
```

## Arguments

- enabled:

  Logical; whether provider-side prompt caching is enabled (default
  `TRUE`).

- prefix:

  Which static prompt sections to move into `system_prompt`:

  - `"instructions_and_demos"` (default): move both signature
    instructions and few-shot demonstrations into `system_prompt`,
    keeping only per-call inputs in the user message.

  - `"instructions"`: move only signature instructions into
    `system_prompt`, keeping demonstrations and inputs in the user
    message.

  - `"none"`: keep the combined user message layout and apply only
    explicit provider cache parameters (`ttl`, `cache_key`,
    `retention`).

- ttl:

  Optional provider cache lifetime override (`"5m"`, `"1h"`, or
  `"none"`). Applied on cloned Chats whose provider supports explicit
  cache TTLs (such as Anthropic or AWS Bedrock). `NULL` (default)
  preserves the Chat's existing cache setting.

- cache_key:

  Optional non-empty string forwarded as `prompt_cache_key` in request
  arguments (used by OpenAI prefix caching to route related calls to the
  same cache shard).

- retention:

  Optional non-empty string forwarded as `prompt_cache_retention` in
  request arguments (for example `"in_memory"` or `"24h"` on supported
  OpenAI models).

## Value

A list of class `"dsprrr_prompt_cache_control"`.

## Details

Provider-side prompt caching is opt-in (`enabled = FALSE` when omitted)
so existing prompts and recorded cassettes remain unchanged unless
enabled via module configuration
(`config = list(prompt_cache = prompt_cache_control())`) or task-local
scoping
([`with_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md),
[`local_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md)).

Read-side cache telemetry (`cached_input_tokens`) is always extracted
from provider responses regardless of this setting.

## See also

Other configuration:
[`cache_stats()`](https://jameshwade.github.io/dsprrr/reference/cache_stats.md),
[`clear_cache()`](https://jameshwade.github.io/dsprrr/reference/clear_cache.md),
[`configure_cache()`](https://jameshwade.github.io/dsprrr/reference/configure_cache.md),
[`dsp_configure()`](https://jameshwade.github.io/dsprrr/reference/dsp_configure.md),
[`dsprrr_sitrep()`](https://jameshwade.github.io/dsprrr/reference/dsprrr_sitrep.md),
[`get_default_chat()`](https://jameshwade.github.io/dsprrr/reference/get_default_chat.md),
[`is_reasoning_model()`](https://jameshwade.github.io/dsprrr/reference/is_reasoning_model.md),
[`with_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md),
[`with_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md)

## Examples

``` r
prompt_cache_control()
#> 
#> ── dsprrr Prompt Cache Control 
#> • Enabled: TRUE
#> • Static prefix: "instructions_and_demos"
prompt_cache_control(prefix = "instructions", ttl = "1h")
#> 
#> ── dsprrr Prompt Cache Control 
#> • Enabled: TRUE
#> • Static prefix: "instructions"
#> • TTL: "1h"
prompt_cache_control(cache_key = "support-triage-v1", retention = "24h")
#> 
#> ── dsprrr Prompt Cache Control 
#> • Enabled: TRUE
#> • Static prefix: "instructions_and_demos"
#> • Cache key: "support-triage-v1"
#> • Retention: "24h"
```
