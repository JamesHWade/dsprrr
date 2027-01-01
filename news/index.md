# Changelog

## dsprrr (development version)

- Parallel runs stop with an error when a mirai worker does not start,
  instead of waiting forever. `total_timeout` now includes the time
  workers take to start, and applies while they do.
  `options(dsprrr.mirai_startup_timeout = )` sets how long to wait for
  each worker, 60 seconds by default
  ([\#372](https://github.com/JamesHWade/dsprrr/issues/372)).
- Interrupting a parallel
  [`Omni()`](https://jameshwade.github.io/dsprrr/reference/Omni.md) run
  stops its workers before closing the worker pool, which makes it less
  likely to hang the R session
  ([\#374](https://github.com/JamesHWade/dsprrr/issues/374)).
- A batch row or parallel branch that runs out of time no longer calls
  the model afterwards. mirai sometimes lost the cancellation, so the
  call went ahead and its answer was thrown away
  ([\#367](https://github.com/JamesHWade/dsprrr/issues/367)).
- Stopping parallel work after a timeout, an error limit or an interrupt
  is much less likely to hang the R session. Cancelled mirai workers now
  get a moment to send their last reply before the worker pool is
  closed.
- Changing a runtime setting on a module that already has one, such as
  `mod$config$temperature <- 0.8`, now takes effect. The new value was
  ignored if the setting came from
  [`module()`](https://jameshwade.github.io/dsprrr/reference/module.md)
  or an optimizer
  ([\#201](https://github.com/JamesHWade/dsprrr/issues/201)).
- The Shiny demo highlights the current investigation phase with a ring
  in the phase color
  ([\#331](https://github.com/JamesHWade/dsprrr/issues/331)).
- RLM replay now evaluates nested calls such as `note(llm_query(q))` in
  execution order in both
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) and
  [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
  ([\#326](https://github.com/JamesHWade/dsprrr/issues/326)).
- [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md)
  and
  [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md)
  report the trial that produced the selected program, even after a
  partial evaluation or with statistics off
  ([\#318](https://github.com/JamesHWade/dsprrr/issues/318)).
- [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  and
  [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md)
  no longer stop after the first bootstrap call when
  [`optimizer_control()`](https://jameshwade.github.io/dsprrr/reference/optimizer_control.md)
  caps provider calls or tokens.
- [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md)
  records completed steps in ordinary and resumed searches
  ([\#327](https://github.com/JamesHWade/dsprrr/issues/327)).
- [`finetune_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)
  and
  [`rl_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)
  now publish complete files under distinct paths when a label or step
  number is reused
  ([\#319](https://github.com/JamesHWade/dsprrr/issues/319)).
- [`metric_field_match()`](https://jameshwade.github.io/dsprrr/reference/metric_field_match.md)
  compares factors by label and list-columns by the value they hold, so
  correct answers in those columns no longer score 0.
- [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
  checks training and query embeddings for numeric, finite values and
  compatible dimensions before ranking or caching
  ([\#321](https://github.com/JamesHWade/dsprrr/issues/321)).
- [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
  waits for text-mode ReAct tools to finish before recording their
  observations or requesting the next action
  ([\#320](https://github.com/JamesHWade/dsprrr/issues/320)).
- [`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md)
  now finds the outcome among several output fields, for example when
  `reasoning` comes before the label. It also warns when a predicted
  class is not a level of the outcome, instead of silently returning
  `NA`.
- [`system_one_module()`](https://jameshwade.github.io/dsprrr/reference/system_one_module.md)
  validates provider evidence before decoding and uses the current
  signature when running, copying and restoring
  ([\#317](https://github.com/JamesHWade/dsprrr/issues/317),
  [\#322](https://github.com/JamesHWade/dsprrr/issues/322)).
- [`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md)
  and
  [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)
  preserve arrays in demonstrations and training examples. Nested errors
  name the offending field
  ([\#323](https://github.com/JamesHWade/dsprrr/issues/323),
  [\#330](https://github.com/JamesHWade/dsprrr/issues/330)).
- [`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md)
  and
  [`export_traces()`](https://jameshwade.github.io/dsprrr/reference/export_traces.md)
  now report the tokens and known cost of ensembles, pipelines and other
  composite modules. Summaries previously showed 0 tokens. Unknown token
  totals are `NA`, including in
  [`summarize_traces_df()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces_df.md),
  [`as_vitals_cost()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_cost.md)
  and multi-epoch evaluation. Runs that make no model call, such as
  cache hits, count as zero tokens
  ([\#355](https://github.com/JamesHWade/dsprrr/issues/355)).
- [`get_tokens()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  works on batches and evaluations of ensembles and other composite
  modules, and
  [`summarize_traces_df()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces_df.md)
  reports an unknown cost as `NA` instead of 0.
- The `$forward()` method of an
  [`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md)
  now rejects a data frame that does not have exactly one row. It used
  to answer the first row and ignore the rest. Use
  [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md)
  for several rows
  ([\#368](https://github.com/JamesHWade/dsprrr/issues/368)).
- The `$forward()` methods of Predict, ReAct, RAG, CodeAct, Program of
  Thought and multi-chain comparison modules also reject a data frame
  that does not have exactly one row, instead of using only the first.
  Use
  [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md)
  for several rows
  ([\#371](https://github.com/JamesHWade/dsprrr/issues/371)).
- [`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md)
  now checks required fields inside returned objects and arrays without
  coercing their values
  ([\#330](https://github.com/JamesHWade/dsprrr/issues/330)).
- Predict renders templates once and records the prompts and request
  counts for adapter attempts, including retries and cache replays
  ([\#314](https://github.com/JamesHWade/dsprrr/issues/314),
  [\#315](https://github.com/JamesHWade/dsprrr/issues/315)).
- Optimizer checkpoints, trial logs and program artifacts are written
  much faster, most of all on macOS. File formats and safety checks are
  the same.
- Predict modules validate custom adapters and their fallbacks before
  execution. Built-in adapters retain their identities after loading
  ([\#324](https://github.com/JamesHWade/dsprrr/issues/324),
  [\#325](https://github.com/JamesHWade/dsprrr/issues/325)).
- [`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md)
  and
  [`code_act()`](https://jameshwade.github.io/dsprrr/reference/code_act.md)
  now record a trace for each run and report its tokens, cost and model
  calls.
  [`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md),
  [`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md)
  and optimizer usage caps therefore include them.
- `metric_detect_*()` and `metric_model_graded_*()` now work when
  `input_column` or `target_column` names another data column. The
  graded metrics also ask for `scorer_chat` when it is missing, instead
  of failing later with “attempt to apply non-function”
  ([\#369](https://github.com/JamesHWade/dsprrr/issues/369)).
- Printing
  [`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md)
  says when the cost is unknown, and for which model. It used to leave
  the line out, or show `$NA` for a model
  ([\#373](https://github.com/JamesHWade/dsprrr/issues/373)).
- [`run_stream()`](https://jameshwade.github.io/dsprrr/reference/run_stream.md)
  delivers completed fields for adapters. Raw streams reject adapters
  before contacting the model
  ([\#316](https://github.com/JamesHWade/dsprrr/issues/316)).
- Added
  [`GRPO()`](https://jameshwade.github.io/dsprrr/reference/GRPO.md)
  (Group Relative Policy Optimization) teleprompter and a
  provider-neutral RL training boundary
  ([`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md),
  [`rl_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md))
  with group-relative advantage normalization, zero-variance group
  filtering, `OptimizerBudget` accounting, guaranteed backend teardown,
  and artifact-safe provenance. Validation bypasses the response cache
  so each score reflects the current policy. Backends that update
  weights in place can use `snapshot_chat` to preserve the winning
  policy for inference. Compiled pipelines retain the fallback Chat used
  by frozen predictors. Training records preserve each call’s system
  prompt, adapter replies and retries, and the full text of ReAct tool
  observations. Before starting a session, GRPO checks that mutable
  predictors share one model and endpoint. Policy updates and selected
  checkpoints now reach the Chats that multi-chain comparison and RLM
  use to run their predictors. Exporting batches alone keeps the active
  model in the trial history. GRPO stops if a backend changes models
  without supplying a Chat for the new policy. When validation is
  disabled, the recorded trial and score describe the final policy
  returned by
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  ([\#231](https://github.com/JamesHWade/dsprrr/issues/231)).
- Added
  [`BootstrapFinetune()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFinetune.md)
  teleprompter and a provider-neutral fine-tuning backend contract
  ([`finetune_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md),
  [`finetune_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md),
  [`finetune_openai_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md))
  for distilling teacher traces into fine-tuned model weights across
  single and multi-module programs. Training records retain probability
  evidence only for student decision fields. Dataset runs use each
  predictor’s model unless you pass `.llm`
  ([\#232](https://github.com/JamesHWade/dsprrr/issues/232)).
- Added a native promise-based async iteration loop and async fallback
  extraction path for factory-backed
  [`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md)
  (`RLMModule$forward_async()` and
  [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)),
  supporting `.return_format = "structured"` with full trace, REPL
  history, usage, and native reasoning parity matching synchronous
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md)
  ([\#227](https://github.com/JamesHWade/dsprrr/issues/227)).
- Enhanced
  [`react()`](https://jameshwade.github.io/dsprrr/reference/react.md)
  async execution and trajectory optimization:
  [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
  now supports explicit `.history` continuation for scalar `ReactModule`
  calls,
  [`react_async_control()`](https://jameshwade.github.io/dsprrr/reference/react_async_control.md)
  adds `tool_mode = c("sequential", "concurrent")` and hard abort
  (`$abort()`, `abort_mode = "hard"`, and `$on_abort()` teardown hooks),
  and ReAct traces record plain-data `trajectory` steps preserved by
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
  `format_demos()`, and
  [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md)
  reflection ([\#194](https://github.com/JamesHWade/dsprrr/issues/194)).
- Added fine-grained deterministic checkpoint resume to
  [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md),
  persisting baseline rows, step/minibatch/variability candidate
  cursors, partial row evaluations, hard examples, generated rules and
  demos, patience state, best program, lineage, and RNG state. Resume
  checks the starting Chat settings and history. Partially scored
  candidates keep their trial IDs on resume and can win only after
  scoring completes
  ([\#207](https://github.com/JamesHWade/dsprrr/issues/207)).
- Added fine-grained deterministic checkpoint resume to
  [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md),
  persisting failure-scan rows, baseline evaluation, depth/breadth
  generation cursors, deduplicated candidates, partial candidate
  evaluation rows, instruction history, best program, lineage, and RNG
  state ([\#206](https://github.com/JamesHWade/dsprrr/issues/206)).
- Upgraded
  [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md) with
  budget-driven search presets (`auto = c("light", "medium", "heavy")`)
  and `max_full_evals`, a cached validation subsample acceptance gate
  for lineage-merged candidates, and expanded deterministic checkpoint
  resume for `FlexModule`, `"all"` and custom `component_selector`s,
  `num_threads > 1`, and registered custom runtimes
  ([\#199](https://github.com/JamesHWade/dsprrr/issues/199)).
- Upgraded
  [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md) with
  single-pass multi-metric scoring (evaluating model inference once per
  candidate across all metrics in both standard and checkpointed runs)
  and optional `minibatch_size` screening for discovery and child
  acceptance ([\#221](https://github.com/JamesHWade/dsprrr/issues/221)).
- Added an LLM-backed grounded instruction proposer and optional
  `prompt_model`, `init_temperature`, and `propose_instructions`
  controls to
  [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md),
  grounding instruction proposals in dataset summaries and sampled
  demonstrations with clean fallback to static tips
  ([\#224](https://github.com/JamesHWade/dsprrr/issues/224)).
- Added System One / Decisions API support via
  [`system_one_module()`](https://jameshwade.github.io/dsprrr/reference/system_one_module.md)
  (OpenRouter `/api/v1/decisions`, TypeSafe `/v1/systemone`, and Ollama
  `/v1/systemone`) mapping signature fields to `choice`, `noul`, and
  `score` primitives, and enabled structured `.metadata` telemetry
  (`tokens`, `cost`, `model`, `prompt`, `confidence`, `probabilities`,
  `decisions`) in
  [`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md)
  traces. Without an explicit total,
  [`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md)
  reports total tokens only when both input and output counts are known
  ([\#188](https://github.com/JamesHWade/dsprrr/issues/188)).
- Added a unified `Embedder` abstraction (`Embedder`,
  [`embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md),
  [`embed()`](https://jameshwade.github.io/dsprrr/reference/embed.md),
  [`as_vectorizer()`](https://jameshwade.github.io/dsprrr/reference/as_vectorizer.md))
  with batching, per-text in-memory caching, L2 normalization,
  `ragnar::embed_*()` provider routing, and first-class support in
  [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
  and
  [`create_search_tool()`](https://jameshwade.github.io/dsprrr/reference/create_search_tool.md)
  ([\#236](https://github.com/JamesHWade/dsprrr/issues/236)).
- Added a DSPy-aligned Adapter abstraction
  ([`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md),
  [`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md),
  [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md),
  [`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md),
  [`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md),
  [`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md),
  [`local_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md),
  [`get_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md))
  with `[[ ## field ## ]]` marker formatting/parsing, automatic
  parse-failure fallback (`ChatAdapter` -\> `JSONAdapter`, `JSONAdapter`
  native structured -\> JSON text with repair), and a
  `use_native_function_calling` toggle for text-based ReAct tool loops
  ([\#209](https://github.com/JamesHWade/dsprrr/issues/209)).
- Added provider-side prompt caching controls
  ([`prompt_cache_control()`](https://jameshwade.github.io/dsprrr/reference/prompt_cache_control.md),
  [`with_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md),
  [`local_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md),
  and `config$prompt_cache`) to separate static instructions and
  demonstrations into `system_prompt` for Anthropic `cache_control`, AWS
  Bedrock cache points, and OpenAI prefix caching (`prompt_cache_key`,
  `prompt_cache_retention`)
  ([\#235](https://github.com/JamesHWade/dsprrr/issues/235)).

## dsprrr 0.1.0

Initial CRAN release. `dsprrr` is experimental and its API may still
evolve.

### Core programming model

- Declare and transform LLM tasks with typed inputs, outputs, and
  instructions using
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md),
  [`input()`](https://jameshwade.github.io/dsprrr/reference/input.md),
  [`with_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md),
  [`append_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md),
  [`with_reasoning()`](https://jameshwade.github.io/dsprrr/reference/with_reasoning.md),
  [`signature_equal()`](https://jameshwade.github.io/dsprrr/reference/signature_equal.md),
  [`with_updated_fields()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`append_input()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`prepend_input()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`append_output()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`prepend_output()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  and
  [`delete_field()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  ([\#197](https://github.com/JamesHWade/dsprrr/issues/197),
  [\#216](https://github.com/JamesHWade/dsprrr/issues/216)).
- Turn signatures into runnable programs with
  [`module()`](https://jameshwade.github.io/dsprrr/reference/module.md),
  [`chain_of_thought()`](https://jameshwade.github.io/dsprrr/reference/chain_of_thought.md)
  (supporting `"rationale"`, `"plan"`, and `"native"` reasoning modes),
  [`multi_chain_comparison()`](https://jameshwade.github.io/dsprrr/reference/multi_chain_comparison.md),
  [`react()`](https://jameshwade.github.io/dsprrr/reference/react.md)
  (including tool-loop `finalization = "submit"`),
  [`rag_module()`](https://jameshwade.github.io/dsprrr/reference/rag_module.md),
  [`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md),
  and code-executing modules
  ([`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md),
  [`code_act()`](https://jameshwade.github.io/dsprrr/reference/code_act.md)).
- Compose and harden programs with
  [`pipeline()`](https://jameshwade.github.io/dsprrr/reference/pipeline.md)
  / `%>>%`,
  [`step()`](https://jameshwade.github.io/dsprrr/reference/step.md),
  [`parallel()`](https://jameshwade.github.io/dsprrr/reference/parallel.md)
  (`ParallelModule`)
  ([\#234](https://github.com/JamesHWade/dsprrr/issues/234)),
  [`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
  [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md),
  [`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md)
  (with
  [`reduce_majority()`](https://jameshwade.github.io/dsprrr/reference/reduce_majority.md),
  [`reduce_weighted_vote()`](https://jameshwade.github.io/dsprrr/reference/reduce_weighted_vote.md),
  and
  [`reduce_best_by_metric()`](https://jameshwade.github.io/dsprrr/reference/reduce_best_by_metric.md)),
  and output assertions
  ([`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md),
  [`assert_output()`](https://jameshwade.github.io/dsprrr/reference/assertions.md),
  [`suggest_output()`](https://jameshwade.github.io/dsprrr/reference/assertions.md)),
  including per-attempt temperature schedules
  ([\#213](https://github.com/JamesHWade/dsprrr/issues/213),
  [\#215](https://github.com/JamesHWade/dsprrr/issues/215),
  [\#217](https://github.com/JamesHWade/dsprrr/issues/217),
  [\#218](https://github.com/JamesHWade/dsprrr/issues/218),
  [\#219](https://github.com/JamesHWade/dsprrr/issues/219)).
- Run programs on single inputs, vectors, or data frames with
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md),
  [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md),
  [`concurrency_control()`](https://jameshwade.github.io/dsprrr/reference/concurrency_control.md)
  (sequential, `ellmer` parallel, and `mirai` backends),
  [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
  (sharing the response cache with
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) for
  prediction modules),
  [`run_stream()`](https://jameshwade.github.io/dsprrr/reference/run_stream.md),
  and
  [`stream_async()`](https://jameshwade.github.io/dsprrr/reference/stream_async.md)
  ([\#210](https://github.com/JamesHWade/dsprrr/issues/210),
  [\#212](https://github.com/JamesHWade/dsprrr/issues/212)).
- Manage chats, task-local execution contexts, portable conversation
  histories, and two-tier response caching with
  [`dsp_configure()`](https://jameshwade.github.io/dsprrr/reference/dsp_configure.md),
  [`with_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md),
  [`local_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md),
  [`with_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md),
  [`local_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md),
  [`conversation_history()`](https://jameshwade.github.io/dsprrr/reference/conversation_history.md),
  [`save_history()`](https://jameshwade.github.io/dsprrr/reference/save_history.md)
  /
  [`load_history()`](https://jameshwade.github.io/dsprrr/reference/load_history.md),
  [`configure_cache()`](https://jameshwade.github.io/dsprrr/reference/configure_cache.md),
  [`cache_stats()`](https://jameshwade.github.io/dsprrr/reference/cache_stats.md),
  and
  [`dsprrr_sitrep()`](https://jameshwade.github.io/dsprrr/reference/dsprrr_sitrep.md)
  ([\#198](https://github.com/JamesHWade/dsprrr/issues/198)).
- Observe execution with a unified lifecycle event protocol
  ([`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
  [`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
  [`local_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
  [`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md),
  and per-module `$add_listener()` methods)
  ([\#195](https://github.com/JamesHWade/dsprrr/issues/195)) and
  OpenTelemetry tracing
  ([`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md),
  [`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md),
  [`local_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md))
  ([\#211](https://github.com/JamesHWade/dsprrr/issues/211)).

### Evaluation and optimization

- Measure program quality with
  [`evaluate()`](https://jameshwade.github.io/dsprrr/reference/evaluate.md),
  built-in metrics
  ([`metric_exact_match()`](https://jameshwade.github.io/dsprrr/reference/metric_exact_match.md),
  [`metric_f1()`](https://jameshwade.github.io/dsprrr/reference/metric_f1.md),
  [`metric_contains()`](https://jameshwade.github.io/dsprrr/reference/metric_contains.md),
  [`metric_field_match()`](https://jameshwade.github.io/dsprrr/reference/metric_field_match.md),
  [`metric_custom()`](https://jameshwade.github.io/dsprrr/reference/metric_custom.md),
  [`metric_threshold()`](https://jameshwade.github.io/dsprrr/reference/metric_threshold.md),
  [`metric_with_feedback()`](https://jameshwade.github.io/dsprrr/reference/metric_with_feedback.md),
  [`metric_with_trace()`](https://jameshwade.github.io/dsprrr/reference/metric_with_trace.md)),
  and `vitals` bridges
  ([`as_vitals_solver()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_solver.md),
  [`as_vitals_task()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_task.md),
  [`as_dsprrr_metric()`](https://jameshwade.github.io/dsprrr/reference/as_dsprrr_metric.md)).
- Optimize demonstrations, instructions, and request settings across
  single predictors and composite module graphs
  ([`named_parameters()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md),
  [`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md),
  [`freeze_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md))
  with
  [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  and teleprompters
  ([`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md),
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
  [`BootstrapFewShotWithRandomSearch()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShotWithRandomSearch.md),
  [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md),
  [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md),
  [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md),
  [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md),
  [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md),
  [`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md),
  [`BetterTogether()`](https://jameshwade.github.io/dsprrr/reference/BetterTogether.md))
  or
  [`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md),
  with isolated sampling controls, scheduled full evaluations, patience,
  and reproducible seeded splits
  ([\#187](https://github.com/JamesHWade/dsprrr/issues/187),
  [\#196](https://github.com/JamesHWade/dsprrr/issues/196),
  [\#203](https://github.com/JamesHWade/dsprrr/issues/203),
  [\#210](https://github.com/JamesHWade/dsprrr/issues/210),
  [\#213](https://github.com/JamesHWade/dsprrr/issues/213),
  [\#214](https://github.com/JamesHWade/dsprrr/issues/214),
  [\#222](https://github.com/JamesHWade/dsprrr/issues/222),
  [\#223](https://github.com/JamesHWade/dsprrr/issues/223)).
- Inspect results, traces, prompts, and spend with
  [`optimization_result()`](https://jameshwade.github.io/dsprrr/reference/optimization_result.md),
  [`optimization_summary()`](https://jameshwade.github.io/dsprrr/reference/optimization_summary.md),
  [`best_params()`](https://jameshwade.github.io/dsprrr/reference/best_params.md),
  [`best_demos()`](https://jameshwade.github.io/dsprrr/reference/best_demos.md),
  [`top_trials()`](https://jameshwade.github.io/dsprrr/reference/top_trials.md),
  [`config_diff()`](https://jameshwade.github.io/dsprrr/reference/config_diff.md),
  [`get_last_prompt()`](https://jameshwade.github.io/dsprrr/reference/get_last_prompt.md),
  [`inspect_history()`](https://jameshwade.github.io/dsprrr/reference/inspect_history.md),
  [`export_traces()`](https://jameshwade.github.io/dsprrr/reference/export_traces.md),
  [`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md),
  [`get_batch_metadata()`](https://jameshwade.github.io/dsprrr/reference/accessors.md),
  and
  [`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md)
  ([\#202](https://github.com/JamesHWade/dsprrr/issues/202)).

### Persistence and integrations

- Save and restore versioned program artifacts with
  [`save_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md),
  [`load_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md),
  [`program_artifact()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md),
  [`program_artifact_id()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md),
  [`pin_module_config()`](https://jameshwade.github.io/dsprrr/reference/pin_module_config.md),
  [`restore_module_config()`](https://jameshwade.github.io/dsprrr/reference/restore_module_config.md),
  and
  [`export_module_code()`](https://jameshwade.github.io/dsprrr/reference/export_module_code.md).
- Integrate with the wider R ecosystem via
  [`as_ellmer_tool()`](https://jameshwade.github.io/dsprrr/reference/as_ellmer_tool.md),
  [`ragnar_tool()`](https://jameshwade.github.io/dsprrr/reference/ragnar_tool.md),
  [`create_search_tool()`](https://jameshwade.github.io/dsprrr/reference/create_search_tool.md),
  [`use_dsprrr_template()`](https://jameshwade.github.io/dsprrr/reference/use_dsprrr_template.md),
  [`validate_workflow()`](https://jameshwade.github.io/dsprrr/reference/validate_workflow.md),
  [`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md)
  (`parsnip` with
  [`tune::tune_grid()`](https://tune.tidymodels.org/reference/tune_grid.html)
  and
  [`tune::tune_bayes()`](https://tune.tidymodels.org/reference/tune_bayes.html)
  workflows), and `dials` parameters
  ([`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md),
  [`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md),
  [`reasoning_effort()`](https://jameshwade.github.io/dsprrr/reference/reasoning_effort.md))
  ([\#203](https://github.com/JamesHWade/dsprrr/issues/203),
  [\#228](https://github.com/JamesHWade/dsprrr/issues/228)).

### Experimental features

- Recursive Language Models
  ([`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md),
  [`rlm()`](https://jameshwade.github.io/dsprrr/reference/rlm.md),
  [`mcp_repl_runner()`](https://jameshwade.github.io/dsprrr/reference/mcp_repl_runner.md),
  [`r_code_runner()`](https://jameshwade.github.io/dsprrr/reference/r_code_runner.md),
  [`run_demo()`](https://jameshwade.github.io/dsprrr/reference/run_demo.md),
  plus `peek_chars()`, `peek_lines()`, and location-aware
  [`search()`](https://rdrr.io/r/base/search.html) in RLM actions)
  ([\#225](https://github.com/JamesHWade/dsprrr/issues/225),
  [\#226](https://github.com/JamesHWade/dsprrr/issues/226)),
  whole-program optimization
  ([`flex()`](https://jameshwade.github.io/dsprrr/reference/flex.md)),
  calibrated decision outputs
  ([`with_decisions()`](https://jameshwade.github.io/dsprrr/reference/with_decisions.md),
  [`decision_bool()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md),
  [`decision_score()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md),
  [`decision_choice()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md),
  [`ReAnchor()`](https://jameshwade.github.io/dsprrr/reference/ReAnchor.md)),
  and meta/agentic optimizers
  ([`Omni()`](https://jameshwade.github.io/dsprrr/reference/Omni.md),
  [`AutoResearch()`](https://jameshwade.github.io/dsprrr/reference/AutoResearch.md),
  [`MetaHarness()`](https://jameshwade.github.io/dsprrr/reference/MetaHarness.md)).

### Requirements

- Requires R \>= 4.1.0 and `ellmer` \>= 0.5.0.
- Installing from source requires a C compiler (used for exact
  filesystem identity checks in local persistence guards).
