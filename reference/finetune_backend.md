# Create a provider-neutral fine-tuning backend

`finetune_backend()` defines a pluggable backend for
[`BootstrapFinetune()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFinetune.md).
Built-in backends cover local chat-SFT JSONL export
(`finetune_jsonl_backend()`) and OpenAI's cloud fine-tuning API
(`finetune_openai_backend()`). Supply custom callbacks to connect
Together, Fireworks, Vertex AI, Bedrock, Axolotl, or native R
`torch`/`luz` trainers.

## Usage

``` r
finetune_backend(name, start, poll = NULL, cancel = NULL, as_chat = NULL)

finetune_jsonl_backend(dir = tempfile("dsprrr-finetune-"), chat_factory = NULL)

finetune_openai_backend(
  api_key = NULL,
  base_url = "https://api.openai.com/v1",
  poll_interval = 10,
  max_wait = 7200,
  .transport = NULL
)
```

## Arguments

- name:

  Non-empty string identifying the backend.

- start:

  Function `function(dataset, target_model, train_kwargs, metadata)`
  that launches a fine-tuning job and returns a `dsprrr_finetune_job`
  (or a list coerced into one with `id`, `status`, and optional
  `fine_tuned_model`, `dataset_path`, `metrics`).

- poll:

  Optional function `function(job)` returning an updated
  `dsprrr_finetune_job`. Defaults to returning `job` unchanged (for
  synchronous backends).

- cancel:

  Optional function `function(job)` that cancels an in-flight job and
  returns an updated `dsprrr_finetune_job`.

- as_chat:

  Optional function `function(job, template_chat = NULL)` returning an
  ellmer `Chat` pointing at the fine-tuned model, or `NULL` when the
  backend only exports training data.

- dir:

  Directory where `finetune_jsonl_backend()` writes `.jsonl` training
  files. Created automatically if needed. Reusing a label adds a unique
  suffix to preserve earlier exports.

- chat_factory:

  Optional function `function(job, template_chat = NULL)` used by
  `finetune_jsonl_backend()` to build an ellmer `Chat` after export.

- api_key:

  API key for `finetune_openai_backend()`. Defaults to
  `Sys.getenv("OPENAI_API_KEY")`.

- base_url:

  Base URL for `finetune_openai_backend()` (default
  `"https://api.openai.com/v1"`).

- poll_interval:

  Seconds between polling requests in `finetune_openai_backend()`
  (default `10`).

- max_wait:

  Maximum seconds to wait for a cloud fine-tuning job before aborting
  (default `7200`).

- .transport:

  Optional transport function `function(req)` overriding
  [`httr2::req_perform()`](https://httr2.r-lib.org/reference/req_perform.html)
  for offline testing.

## Value

A `dsprrr_finetune_backend` object.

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
[`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)

## Examples

``` r
backend <- finetune_jsonl_backend(dir = tempdir())
backend
#> 
#> ── dsprrr Fine-Tuning Backend 
#> name: jsonl
```
