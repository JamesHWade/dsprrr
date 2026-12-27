# COPRO: refine instructions by coordinate ascent

`COPRO()` (coordinate prompt optimization) asks a model to rewrite the
program's instructions, scores each rewrite, and continues from the best
one. It changes instructions only, never demonstrations.

## Usage

``` r
COPRO(
  metric = NULL,
  metric_threshold = NULL,
  max_errors = 5L,
  prompt_model = NULL,
  breadth = 10L,
  depth = 3L,
  init_temperature = 1.4,
  track_stats = TRUE,
  seed = 0L,
  log_dir = NULL
)
```

## Arguments

- metric:

  A metric function (required), such as
  `metric_exact_match(field = "answer")`.

- metric_threshold:

  Accepted for consistency with the other optimizers (see
  [`Teleprompter()`](https://jameshwade.github.io/dsprrr/reference/Teleprompter.md)).
  COPRO prints it but does not use it: its failure cutoff is fixed at
  0.5.

- max_errors:

  Integer; stop after this many consecutive failed evaluations when
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  gets no `control` (default `5L`).

- prompt_model:

  Optional ellmer Chat that writes the rewrites. `NULL` (the default)
  uses the `.llm` passed to
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md).
  Each rewrite request uses a fresh, turn-cleared clone, so COPRO does
  not change the supplied Chat's conversation history.

- breadth:

  Integer number of rewrites requested per round (default `10L`).

- depth:

  Integer number of rounds (default `3L`).

- init_temperature:

  Sampling temperature for each rewrite request (default `1.4`). Set it
  to `NULL` to leave the prompt Chat's configured temperature unchanged,
  which is useful for reasoning models or providers that reject
  `temperature`.

- track_stats:

  Whether to record every scored instruction in the optimization result
  (default `TRUE`).

- seed:

  Seed for the failure scan's row sample (default `0L`), or `NULL`.

- log_dir:

  Directory for a
  [TrialLog](https://jameshwade.github.io/dsprrr/reference/TrialLog.md)
  with one trial per scored rewrite, or `NULL` (the default).

## Value

A `COPRO` object to pass to
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md).

## Details

Works on single modules as well as composite programs (pipelines,
parallel modules, wrappers, ensembles, and custom
[`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
composites), optimizing each unfrozen instruction-bearing module by
coordinate ascent while respecting
[`freeze_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md).

Before the search, COPRO scores up to 20 random training rows and keeps
the rows scoring below 0.5 as failures; up to three of them are shown in
every rewrite request. Then, for each of `depth` rounds:

1.  `breadth` rewrites of the current best instructions are requested
    from `prompt_model` (or from `.llm` when `prompt_model` is `NULL`),
    and duplicates are dropped.

2.  Each rewrite is scored on `valset` (or `trainset`).

3.  The best rewrite becomes the new starting point if it beats the
    current score.

With `track_stats = TRUE` (the default), every scored instruction is
listed in `optimization_result(compiled)$trials` and in
`optimization_result(compiled)$extensions$copro$history`.

Fine-grained deterministic checkpoint resume is supported via
`optimizer_control(checkpoint_path = ..., resume = TRUE)`. Checkpoints
persist failure-scan rows, baseline progress, per-depth/per-breadth
generation cursors, candidate evaluation rows, instruction history, best
program, lineage, and RNG state.

## See also

Other teleprompters:
[`AutoResearch()`](https://jameshwade.github.io/dsprrr/reference/AutoResearch.md),
[`BetterTogether()`](https://jameshwade.github.io/dsprrr/reference/BetterTogether.md),
[`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
[`BootstrapFewShotWithRandomSearch()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShotWithRandomSearch.md),
[`BootstrapFinetune()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFinetune.md),
[`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md),
[`GRPO()`](https://jameshwade.github.io/dsprrr/reference/GRPO.md),
[`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md),
[`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md),
[`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md),
[`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md),
[`MetaHarness()`](https://jameshwade.github.io/dsprrr/reference/MetaHarness.md),
[`Omni()`](https://jameshwade.github.io/dsprrr/reference/Omni.md),
[`ReAnchor()`](https://jameshwade.github.io/dsprrr/reference/ReAnchor.md),
[`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md),
[`Teleprompter()`](https://jameshwade.github.io/dsprrr/reference/Teleprompter.md),
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md),
[`finetune_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md),
[`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)

## Examples

``` r
tp <- COPRO(
  metric = metric_exact_match(field = "answer"),
  breadth = 4L,
  depth = 2L
)
tp
#> 
#> ── COPRO Teleprompter 
#> breadth: 4
#> depth: 2
#> init_temperature: 1.4
#> track_stats: TRUE
#> seed: 0

# \donttest{
if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
  qa <- module(signature("question -> answer"))
  trainset <- data.frame(
    question = c("Capital of France?", "Capital of Peru?", "Capital of Chad?"),
    answer = c("Paris", "Lima", "N'Djamena")
  )
  tp <- COPRO(
    metric = metric_exact_match(field = "answer"),
    prompt_model = ellmer::chat_openai(model = "gpt-6-luna"),
    init_temperature = NULL,
    breadth = 4L,
    depth = 2L
  )
  compiled <- compile(
    qa,
    tp,
    trainset,
    .llm = ellmer::chat_openai(model = "gpt-6-luna")
  )
  optimization_result(compiled)$trials
}
# }
```
