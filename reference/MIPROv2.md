# MIPROv2: search instructions and demonstrations together

`MIPROv2()` builds a few candidate demonstration sets and candidate
instructions, then searches their combinations: most trials score a
small minibatch of training rows, and every few trials a combination is
scored on the full validation set.
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
returns a copy of the program with the best combination.

## Usage

``` r
MIPROv2(
  metric = NULL,
  metric_threshold = NULL,
  max_errors = 5L,
  task_model = NULL,
  prompt_model = NULL,
  init_temperature = 1,
  propose_instructions = NULL,
  teacher_settings = NULL,
  max_bootstrapped_demos = 4L,
  max_labeled_demos = 4L,
  auto = "light",
  num_candidates = NULL,
  num_threads = 1L,
  seed = 9L,
  track_stats = TRUE,
  log_dir = NULL,
  trial_temperature = NULL
)
```

## Arguments

- metric:

  A metric function (required), such as
  `metric_exact_match(field = "answer")`.

- metric_threshold:

  Passed to the
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  demonstration runs: the minimum score for a bootstrapped output to
  become a demonstration. `NULL` (the default) keeps any output that
  scores above 0.

- max_errors:

  Integer; stop after this many consecutive failed evaluations when
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  gets no `control` (default `5L`).

- task_model:

  Optional ellmer Chat used to score candidates during the search.
  `NULL` (the default) uses the `.llm` passed to
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md).
  The demonstration runs always use `.llm`, and the compiled program
  does not keep `task_model`.

- prompt_model:

  Optional ellmer Chat used to summarize the dataset and propose
  grounded instruction candidates. Each proposal uses a fresh,
  turn-cleared clone so the supplied Chat is never mutated. When `NULL`
  (the default) and `propose_instructions = TRUE`, `.llm` is used
  instead.

- init_temperature:

  Optional sampling temperature applied to cloned `prompt_model` calls
  during instruction proposal (default `1.0`). Set to `NULL` to keep the
  prompt Chat's configured temperature unchanged.

- propose_instructions:

  Optional logical controlling whether MIPROv2 calls an LLM to propose
  grounded instruction candidates. `NULL` (the default) enables LLM
  proposals automatically when `prompt_model` is supplied and uses
  static tips otherwise. `TRUE` enables LLM proposals using
  `prompt_model %||% .llm` (falling back cleanly to static tips if
  unavailable); `FALSE` always uses static tips.

- teacher_settings:

  Passed to the
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  demonstration runs. These settings do not affect candidate scoring.

- max_bootstrapped_demos, max_labeled_demos:

  Integer settings for the demonstration candidates (defaults `4L` and
  `4L`), with the same meaning as in
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md).

- auto:

  Search preset: `"light"` (the default), `"medium"`, `"heavy"`, or
  `NULL` to size the search with `num_candidates`. See Presets.

- num_candidates:

  Used only when `auto = NULL`: sets both the number of trials and the
  number of instruction candidates.

- num_threads:

  Integer number of rows scored at the same time (default `1L`). Ignored
  when
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  gets a `control`.

- seed:

  Integer seed (default `9L`) for the candidate order, minibatches, tip
  choice and bootstrap seeds. It must be an integer such as `42L`; a
  double such as `42` currently makes compilation fail.

- track_stats:

  Whether to keep the trial history in `optimization_result()$trials`
  (default `TRUE`).

- log_dir:

  Directory for a
  [TrialLog](https://jameshwade.github.io/dsprrr/reference/TrialLog.md)
  with one trial per search step, or `NULL` (the default).

- trial_temperature:

  Optional temperature for scoring candidates. The default `NULL`
  preserves each predictor's settings. The override applies only during
  search. Each trial has a separate response cache entry, including when
  a later trial scores the same candidate again.

## Value

A `MIPROv2` object to pass to
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md).

## Details

### Candidates

- Demonstration sets: one
  [`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md)
  set of `max_labeled_demos` rows, plus
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  runs with different seeds. Because BootstrapFewShot does not currently
  shuffle rows, the bootstrapped sets are often identical.

- Instructions: the program's own instructions, plus candidate rewrites.
  When `prompt_model` is provided or `propose_instructions = TRUE`,
  MIPROv2 uses a grounded LLM proposer (calling `prompt_model %||% .llm`
  on a fresh, turn-cleared clone with `init_temperature`) that
  summarizes the dataset, inspects sampled demonstrations and signature
  fields, and proposes diverse task-specific instructions. When disabled
  (`propose_instructions = FALSE`) or when no prompt Chat is available
  or a proposal fails, MIPROv2 falls back cleanly to deterministic
  tip-based variants (up to 6 distinct candidates).

### Search

Every pairing of a demonstration set and an instruction is a candidate.
DSPy searches these with Bayesian optimization; dsprrr uses a UCB1
bandit. Each candidate is first tried once, in random order. After that,
each trial picks the candidate with the highest mean score plus an
exploration bonus of `sqrt(2 * log(t) / n)`, where `t` is the trial
number and `n` is how often the candidate was tried. Most trials score a
random minibatch of `trainset`; at a fixed interval (see Presets) a
trial scores the whole `valset` instead, or `trainset` when no `valset`
is given. The winner is the candidate with the best full evaluation, or,
with a warning, the best minibatch score when no full evaluation
finished. A scheduled full evaluation prioritizes the highest
mean-scoring candidate that has not yet completed a successful full
evaluation, even when untried candidates remain. Full-only schedules
retain the initial untried-candidate exploration, and failed or `NA`
full evaluations remain eligible for retry.

### Presets

|  |  |  |  |  |  |
|----|----|----|----|----|----|
| `auto` | Trials | Minibatch rows | Full evaluation every | Demo sets | Instructions |
| `"light"` (default) | 20 | 5 | 5 trials | 3 | 5 |
| `"medium"` | 50 | 10 | 10 trials | 5 | 6 |
| `"heavy"` | 100 | 20 | 20 trials | 7 | 6 |
| `NULL` | `num_candidates` (20 if `NULL`) | 10 | 5 trials | 4 | `num_candidates`, at most 6 |

Demo sets and instructions are upper bounds: a bootstrap run that
collects no demonstrations adds no set. Minibatches never exceed
`nrow(trainset)`. The training set needs more rows than
`max_labeled_demos`: otherwise the run currently stops before the first
trial and returns the program unchanged, with status `"partial"` in
[`optimization_result()`](https://jameshwade.github.io/dsprrr/reference/optimization_result.md).

### Nested predictors

For programs with nested predictors, such as an RLM, MIPROv2 tunes each
inner predictor's instructions and keeps their demonstrations. Set
`max_bootstrapped_demos = 0L` for these programs.

## See also

Other teleprompters:
[`AutoResearch()`](https://jameshwade.github.io/dsprrr/reference/AutoResearch.md),
[`BetterTogether()`](https://jameshwade.github.io/dsprrr/reference/BetterTogether.md),
[`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
[`BootstrapFewShotWithRandomSearch()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShotWithRandomSearch.md),
[`BootstrapFinetune()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFinetune.md),
[`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md),
[`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md),
[`GRPO()`](https://jameshwade.github.io/dsprrr/reference/GRPO.md),
[`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md),
[`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md),
[`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md),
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
tp <- MIPROv2(
  metric = metric_exact_match(field = "answer"),
  auto = "light",
  max_labeled_demos = 2L,
  max_bootstrapped_demos = 2L
)
tp
#> 
#> ── MIPROv2 Teleprompter 
#> auto: light
#> max_bootstrapped_demos: 2
#> max_labeled_demos: 2
#> seed: 9
#> num_threads: 1
#> metric: <function>

# \donttest{
if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
  qa <- module(signature("question -> answer"))
  # Use a few dozen rows in practice
  trainset <- data.frame(
    question = c(
      "Capital of France?", "Capital of Peru?", "Capital of Chad?",
      "Capital of Cuba?", "Capital of Laos?", "Capital of Oman?"
    ),
    answer = c("Paris", "Lima", "N'Djamena", "Havana", "Vientiane", "Muscat")
  )
  compiled <- compile(
    qa,
    tp,
    trainset,
    .llm = ellmer::chat_openai(model = "gpt-6-luna")
  )
  optimization_result(compiled)
}
# }
```
