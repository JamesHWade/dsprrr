# GRPO: group relative policy optimization

`GRPO()` implements DSPy's Group Relative Policy Optimization loop on
top of a provider-neutral
[`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md).
At each training step, GRPO samples a minibatch of training inputs,
executes `num_rollouts_per_input` independent rollouts per input, scores
every rollout with `metric`, computes group-relative normalized
advantages `(r - mean(r)) / (sd(r) + advantage_eps)`, and dispatches
qualifying rollout trajectories to the RL backend for a policy update.

## Usage

``` r
GRPO(
  metric = NULL,
  metric_threshold = NULL,
  max_errors = 5L,
  backend = NULL,
  target_model = NULL,
  num_train_steps = 10L,
  num_dspy_examples_per_grpo_step = 4L,
  num_rollouts_per_input = 4L,
  rollout_temperature = 1,
  kl_coeff = 0.01,
  advantage_eps = 1e-08,
  skip_zero_variance = TRUE,
  eval_every = NULL,
  strip_demos = TRUE,
  train_kwargs = list(),
  seed = 0L,
  log_dir = NULL
)
```

## Arguments

- metric:

  A reward metric function (required), including
  [`metric_with_trace()`](https://jameshwade.github.io/dsprrr/reference/metric_with_trace.md)
  or
  [`metric_with_feedback()`](https://jameshwade.github.io/dsprrr/reference/metric_with_feedback.md)
  metrics.

- metric_threshold:

  Optional threshold stored for consistency with
  [`Teleprompter()`](https://jameshwade.github.io/dsprrr/reference/Teleprompter.md).

- max_errors:

  Integer; stop after this many consecutive failed rollout evaluations
  when
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  gets no `control` (default `5L`).

- backend:

  An
  [`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)
  object (for example
  [`rl_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)
  or a custom server backend). `NULL` defaults to
  [`rl_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md).

- target_model:

  Optional base model name for the RL session. When `NULL`, inferred
  from the initial policy Chat if available.

- num_train_steps:

  Positive integer number of GRPO optimization steps (default `10L`).

- num_dspy_examples_per_grpo_step:

  Positive integer minibatch size per GRPO step (default `4L`).

- num_rollouts_per_input:

  Integer group size `G >= 2L` (number of rollouts per training input,
  default `4L`).

- rollout_temperature:

  Optional sampling temperature applied to cloned rollout Chats so group
  samples exhibit reward variance (default `1.0`). Set to `NULL` to
  preserve the Chat's configured temperature.

- kl_coeff:

  Non-negative numeric KL penalty coefficient passed in the backend
  session configuration (default `0.01`).

- advantage_eps:

  Positive numeric stabilizer added to group standard deviation when
  normalizing advantages (default `1e-8`).

- skip_zero_variance:

  Logical scalar: `TRUE` (the default) skips input groups with zero
  reward variance (`sd < advantage_eps`).

- eval_every:

  Optional positive integer interval for evaluating `valset` and
  tracking the best checkpointed policy (`NULL` disables periodic
  validation).

- strip_demos:

  Logical scalar: `TRUE` (the default) clears few-shot demos on the
  trained student copy.

- train_kwargs:

  Named list of extra backend-specific RL hyperparameters passed to
  `backend$start()`.

- seed:

  Optional random seed (default `0L`).

- log_dir:

  Optional directory for a
  [TrialLog](https://jameshwade.github.io/dsprrr/reference/TrialLog.md).

## Value

A `GRPO` object to pass to
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md).

## Details

`GRPO()` shares dsprrr's `OptimizerControl` / `OptimizerBudget`
accounting, trace capture
([`metric_with_trace()`](https://jameshwade.github.io/dsprrr/reference/metric_with_trace.md)
and
[`metric_with_feedback()`](https://jameshwade.github.io/dsprrr/reference/metric_with_feedback.md)),
and artifact persistence
([`program_artifact()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)),
while keeping weight updates behind
[`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)
so core dsprrr is never coupled to a single external RL service.

Backend sessions are always torn down via
`backend$stop(session, reason)` on completion, budget stop, or error.
When `skip_zero_variance = TRUE` (the default), input groups whose
rollouts all achieve identical rewards (zero variance) contribute zero
gradient signal and are skipped.

Without a validation score, GRPO returns the final policy. In that case,
`best_trial` and `best_score` in
[`optimization_result()`](https://jameshwade.github.io/dsprrr/reference/optimization_result.md)
describe the final step and its mean training reward. With validation,
they describe the highest-scoring validation step, with ties going to
the later step. Both fields are `NA` if no step produced a score.

With validation, a backend that updates weights in place should supply
`snapshot_chat` to
[`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md).
GRPO uses the checkpoint Chat for the selected program and records its
model in the trial and `best_params`. Training continues on the live
policy. If a later update reuses the selected model and endpoint, GRPO
fails unless a newer validation result replaces that selection.

GRPO trains one policy per backend session. All mutable predictors must
use the same model and endpoint. Pass `.llm` to
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
to override their local Chats with one policy. Training records include
the system prompt used for each call, including the Chat's own
instructions and any module prefix. Adapter retries keep the original
exchange and the retry together. If a native structured response has no
recorded JSON text, GRPO serializes the returned value. ReAct records
retain full tool observations, including text beyond the display limit.

The compiled program keeps the initial fallback Chat on predictors
without their own Chat, including frozen predictors.
[`multi_chain_comparison()`](https://jameshwade.github.io/dsprrr/reference/multi_chain_comparison.md)
and
[`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md)
pass their own Chat to their predictors. GRPO updates that Chat along
with the predictors. If the wrapper also controls a frozen or otherwise
untargeted predictor, GRPO stops before starting the backend to avoid
changing that predictor's policy.

## See also

Other teleprompters:
[`AutoResearch()`](https://jameshwade.github.io/dsprrr/reference/AutoResearch.md),
[`BetterTogether()`](https://jameshwade.github.io/dsprrr/reference/BetterTogether.md),
[`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
[`BootstrapFewShotWithRandomSearch()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShotWithRandomSearch.md),
[`BootstrapFinetune()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFinetune.md),
[`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md),
[`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md),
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
tp <- GRPO(
  metric = metric_exact_match(field = "answer"),
  backend = rl_jsonl_backend(dir = tempdir()),
  num_train_steps = 2L,
  num_dspy_examples_per_grpo_step = 2L,
  num_rollouts_per_input = 4L
)
tp
#> 
#> ── GRPO Teleprompter 
#> backend: jsonl
#> num_train_steps: 2
#> batch_size: 2 examples/step
#> num_rollouts_per_input: 4
#> kl_coeff: 0.01
#> skip_zero_variance: TRUE
#> seed: 0
```
