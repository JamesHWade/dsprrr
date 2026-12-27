# Create a provider-neutral RL training backend

`rl_training_backend()` defines the training-provider boundary for
[`GRPO()`](https://jameshwade.github.io/dsprrr/reference/GRPO.md). It
separates rollout generation, trace capture, reward evaluation, and
`OptimizerBudget` enforcement in R from weight-update execution,
avoiding coupling to any single Python RL server (such as Arbor,
OpenRLHF, TRL, VERL, or Tinker).

`rl_jsonl_backend()` is a built-in local backend that persists each GRPO
step's grouped rollouts, rewards, and group-relative advantages as JSONL
files for offline inspection or external trainers. Without a
`chat_factory`, exporting a batch keeps the current model. The filename
identifies the step.

## Usage

``` r
rl_training_backend(
  name,
  start,
  step,
  checkpoint = NULL,
  stop = NULL,
  as_chat = NULL,
  snapshot_chat = NULL
)

rl_jsonl_backend(dir = tempfile("dsprrr-grpo-"), chat_factory = NULL)
```

## Arguments

- name:

  Non-empty string identifying the RL backend.

- start:

  Function `function(model, config)` that initializes a training session
  and returns a session handle (list or environment).

- step:

  Function `function(session, batch_records, step_index)` that consumes
  one step's rollout records (each containing `group_id`,
  `predictor_path`, `messages`, `reward`, `advantage`,
  `group_mean_reward`, `group_sd_reward`) and returns a list with
  optional fields `session`, `model`, `chat`, and `metrics`. If the
  model identifier changes, supply an ellmer Chat serving that policy
  through `chat` or `as_chat`. Otherwise GRPO stops before validation or
  the next rollout. Updates in place can reuse the existing Chat. For an
  export-only step that leaves the policy unchanged, return
  `policy_updated = FALSE`. GRPO retains the updated session but ignores
  `model` and `chat` and skips `as_chat`.

- checkpoint:

  Optional function `function(session, path)` to save a backend
  checkpoint.

- stop:

  Optional function `function(session, reason)` invoked on normal
  completion, budget stop, cancellation, or error to tear down backend
  resources.

- as_chat:

  Optional function `function(session, model, template_chat)` returning
  an ellmer `Chat` pointing at the updated policy `model`. Return `NULL`
  only if the existing Chat still serves that policy and the model
  identifier is unchanged.

- snapshot_chat:

  Optional function `function(session, model, step_index)` that pins the
  current weights and returns an ellmer Chat for that checkpoint. GRPO
  calls it when a validation score wins or ties. The returned Chat must
  keep serving those weights after later updates and session teardown.
  Give the checkpoint its own model name or endpoint. Training continues
  on the live Chat. Without this callback, Chats from `step` or
  `as_chat` must already refer to immutable policy versions.

- dir:

  Directory where `rl_jsonl_backend()` writes per-step `.jsonl` GRPO
  batch files. Repeated step numbers receive a unique suffix.

- chat_factory:

  Optional function `function(session, model, template_chat)` used by
  `rl_jsonl_backend()` to build an updated policy `Chat`.

## Value

A `dsprrr_rl_backend` object.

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
[`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md),
[`MetaHarness()`](https://jameshwade.github.io/dsprrr/reference/MetaHarness.md),
[`Omni()`](https://jameshwade.github.io/dsprrr/reference/Omni.md),
[`ReAnchor()`](https://jameshwade.github.io/dsprrr/reference/ReAnchor.md),
[`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md),
[`Teleprompter()`](https://jameshwade.github.io/dsprrr/reference/Teleprompter.md),
[`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md),
[`finetune_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)

## Examples

``` r
backend <- rl_jsonl_backend(dir = tempdir())
backend
#> 
#> ── dsprrr RL Training Backend 
#> name: jsonl
```
