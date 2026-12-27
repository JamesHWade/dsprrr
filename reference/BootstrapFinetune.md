# BootstrapFinetune: distill teacher traces into fine-tuned model weights

`BootstrapFinetune()` implements DSPy's weight-distillation optimizer.
It runs a teacher program (typically already optimized with
[`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
[`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md),
or [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md))
across `trainset`, optionally filters successful traces with `metric`,
converts each predictor's inputs and outputs into standardized chat-SFT
training examples, submits them to a
[`finetune_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md),
and returns a student program wired to the resulting fine-tuned model(s)
with few-shot demonstrations stripped by default.

## Usage

``` r
BootstrapFinetune(
  metric = NULL,
  metric_threshold = NULL,
  max_errors = 5L,
  backend = NULL,
  target_model = NULL,
  multitask = TRUE,
  train_kwargs = list(),
  strip_demos = TRUE,
  num_threads = NULL,
  seed = 0L,
  log_dir = NULL
)
```

## Arguments

- metric:

  Optional metric function used to filter teacher traces. When `NULL`
  (the default), all successful teacher traces are kept (unlabeled
  distillation).

- metric_threshold:

  Optional numeric threshold for keeping a teacher trace when `metric`
  is provided. `NULL` keeps traces with `score > 0`.

- max_errors:

  Integer; stop after this many consecutive failed teacher evaluations
  when
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  gets no `control` (default `5L`).

- backend:

  A
  [`finetune_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)
  object controlling how training data is exported or submitted (for
  example
  [`finetune_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)
  or
  [`finetune_openai_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)).
  `NULL` defaults to
  [`finetune_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md).

- target_model:

  Optional base model identifier to fine-tune (for example
  `"gpt-4o-mini-2024-07-18"`). When `NULL`, inferred from `.student_llm`
  or `.llm` if available.

- multitask:

  Logical scalar: `TRUE` (the default) pools traces across all
  predictors into one fine-tuning job; `FALSE` trains one model per
  predictor.

- train_kwargs:

  Named list of backend-specific training hyperparameters (for example
  `list(n_epochs = 3L)`).

- strip_demos:

  Logical scalar: `TRUE` (the default) clears few-shot demonstrations on
  the fine-tuned student predictors because those behaviors are
  distilled into model weights.

- num_threads:

  Optional positive integer concurrency hint (default `NULL`).

- seed:

  Optional random seed for shuffling training records before submission
  (default `0L`).

- log_dir:

  Optional directory for a
  [TrialLog](https://jameshwade.github.io/dsprrr/reference/TrialLog.md).

## Value

A `BootstrapFinetune` object to pass to
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md).

## Details

Works on single modules as well as composite programs (`PipelineModule`,
`ParallelModule`, and custom
[`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
composites), respecting
[`freeze_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md).

When `multitask = TRUE` (the default), traces from every tunable
predictor in the program graph are pooled into a single fine-tuning
dataset and one fine-tuned model is attached across predictors. When
`multitask = FALSE`, each predictor path receives its own dataset and
fine-tuning job.

When `metric` is `NULL`, all successful teacher traces are retained,
enabling distillation on unlabeled inputs. When `metric` is provided,
only traces passing `metric_threshold` (or scoring strictly above `0`
when `metric_threshold` is `NULL`) are included in the fine-tuning
dataset.

## See also

Other teleprompters:
[`AutoResearch()`](https://jameshwade.github.io/dsprrr/reference/AutoResearch.md),
[`BetterTogether()`](https://jameshwade.github.io/dsprrr/reference/BetterTogether.md),
[`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
[`BootstrapFewShotWithRandomSearch()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShotWithRandomSearch.md),
[`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md),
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
tp <- BootstrapFinetune(
  metric = metric_exact_match(field = "answer"),
  backend = finetune_jsonl_backend(dir = tempdir()),
  target_model = "gpt-4o-mini-2024-07-18"
)
tp
#> 
#> ── BootstrapFinetune Teleprompter 
#> backend: jsonl
#> target_model: gpt-4o-mini-2024-07-18
#> multitask: TRUE
#> strip_demos: TRUE
#> seed: 0
```
