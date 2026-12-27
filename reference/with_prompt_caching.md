# Scope provider-side prompt caching to a block or function

`with_prompt_caching()` evaluates `code` with a task-local provider
prompt caching policy. `local_prompt_caching()` binds the policy until
the calling function exits. Modules that specify their own
`config$prompt_cache` take precedence over the scoped default.

## Usage

``` r
with_prompt_caching(code, control = prompt_cache_control())

local_prompt_caching(control = prompt_cache_control(), .env = parent.frame())
```

## Arguments

- code:

  Expression to evaluate with the scoped prompt-caching control.

- control:

  A
  [`prompt_cache_control()`](https://jameshwade.github.io/dsprrr/reference/prompt_cache_control.md)
  object, `TRUE`, `FALSE`, or a TTL string (`"5m"`, `"1h"`, `"none"`).

- .env:

  Environment whose exit ends the scope for `local_prompt_caching()`.

## Value

`with_prompt_caching()` returns the value of `code`.
`local_prompt_caching()` returns `NULL` invisibly.

## See also

Other configuration:
[`cache_stats()`](https://jameshwade.github.io/dsprrr/reference/cache_stats.md),
[`clear_cache()`](https://jameshwade.github.io/dsprrr/reference/clear_cache.md),
[`configure_cache()`](https://jameshwade.github.io/dsprrr/reference/configure_cache.md),
[`dsp_configure()`](https://jameshwade.github.io/dsprrr/reference/dsp_configure.md),
[`dsprrr_sitrep()`](https://jameshwade.github.io/dsprrr/reference/dsprrr_sitrep.md),
[`get_default_chat()`](https://jameshwade.github.io/dsprrr/reference/get_default_chat.md),
[`is_reasoning_model()`](https://jameshwade.github.io/dsprrr/reference/is_reasoning_model.md),
[`prompt_cache_control()`](https://jameshwade.github.io/dsprrr/reference/prompt_cache_control.md),
[`with_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md)

## Examples

``` r
with_prompt_caching(
  {
    sig <- signature("text -> label", instructions = "Classify text.")
    mod <- module(sig)
    mod$signature@instructions
  },
  control = prompt_cache_control(ttl = "5m")
)
#> [1] "Classify text."
```
