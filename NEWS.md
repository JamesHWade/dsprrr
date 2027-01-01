# dsprrr (development version)

* Parallel runs stop with an error when a mirai worker does not start, instead
  of waiting forever. `total_timeout` now includes the time workers take to
  start, and applies while they do. `options(dsprrr.mirai_startup_timeout = )`
  sets how long to wait for each worker, 60 seconds by default (#372).
* Interrupting a parallel `Omni()` run stops its workers before closing the
  worker pool, which makes it less likely to hang the R session (#374).
* A batch row or parallel branch that runs out of time no longer calls the
  model afterwards. mirai sometimes lost the cancellation, so the call went
  ahead and its answer was thrown away (#367).
* Stopping parallel work after a timeout, an error limit or an interrupt is
  much less likely to hang the R session. Cancelled mirai workers now get a
  moment to send their last reply before the worker pool is closed.
* Changing a runtime setting on a module that already has one, such as
  `mod$config$temperature <- 0.8`, now takes effect. The new value was
  ignored if the setting came from `module()` or an optimizer (#201).
* The Shiny demo highlights the current investigation phase with a ring
  in the phase color (#331).
* RLM replay now evaluates nested calls such as `note(llm_query(q))`
  in execution order in both `run()` and `run_async()` (#326).
* `COPRO()` and `SIMBA()` report the trial that produced the selected
  program, even after a partial evaluation or with statistics off (#318).
* `BootstrapFewShot()` and `MIPROv2()` no longer stop after the first
  bootstrap call when `optimizer_control()` caps provider calls or tokens.
* `SIMBA()` records completed steps in ordinary and resumed searches (#327).
* `finetune_jsonl_backend()` and `rl_jsonl_backend()` now publish complete
  files under distinct paths when a label or step number is reused (#319).
* `metric_field_match()` compares factors by label and list-columns by the
  value they hold, so correct answers in those columns no longer score 0.
* `KNNFewShot()` checks training and query embeddings for numeric, finite
  values and compatible dimensions before ranking or caching (#321).
* `run_async()` waits for text-mode ReAct tools to finish before recording
  their observations or requesting the next action (#320).
* `llm_predict()` now finds the outcome among several output fields, for
  example when `reasoning` comes before the label. It also warns when a
  predicted class is not a level of the outcome, instead of silently
  returning `NA`.
* `system_one_module()` validates provider evidence before decoding and
  uses the current signature when running, copying and restoring (#317, #322).
* `ChatAdapter()` and `JSONAdapter()` preserve arrays in demonstrations and
  training examples. Nested errors name the offending field (#323, #330).
* `summarize_traces()` and `export_traces()` now report the tokens and known
  cost of ensembles, pipelines and other composite modules. Summaries
  previously showed 0 tokens.
  Unknown token totals are `NA`, including in `summarize_traces_df()`,
  `as_vitals_cost()` and multi-epoch evaluation. Runs that make no model call,
  such as cache hits, count as zero tokens (#355).
* `get_tokens()` works on batches and evaluations of ensembles and other
  composite modules, and `summarize_traces_df()` reports an unknown cost as
  `NA` instead of 0.
* The `$forward()` method of an `ensemble()` now rejects a data frame that does
  not have exactly one row. It used to answer the first row and ignore the
  rest. Use `run_dataset()` for several rows (#368).
* The `$forward()` methods of Predict, ReAct, RAG, CodeAct, Program of Thought
  and multi-chain comparison modules also reject a data frame that does not have
  exactly one row, instead of using only the first. Use `run_dataset()` for
  several rows (#371).
* `module_fn()` now checks required fields inside returned objects and
  arrays without coercing their values (#330).
* Predict renders templates once and records the prompts and request counts
  for adapter attempts, including retries and cache replays (#314, #315).
* Optimizer checkpoints, trial logs and program artifacts are written much
  faster, most of all on macOS. File formats and safety checks are the same.
* Predict modules validate custom adapters and their fallbacks before
  execution. Built-in adapters retain their identities after loading (#324, #325).
* `program_of_thought()` and `code_act()` now record a trace for each run and
  report its tokens, cost and model calls. `summarize_traces()`,
  `session_cost()` and optimizer usage caps therefore include them.
* `metric_detect_*()` and `metric_model_graded_*()` now work when
  `input_column` or `target_column` names another data column. The graded
  metrics also ask for `scorer_chat` when it is missing, instead of failing
  later with "attempt to apply non-function" (#369).
* Printing `session_cost()` says when the cost is unknown, and for which model.
  It used to leave the line out, or show `$NA` for a model (#373).
* `run_stream()` delivers completed fields for adapters. Raw streams
  reject adapters before contacting the model (#316).
* Added `GRPO()` (Group Relative Policy Optimization) teleprompter and a
  provider-neutral RL training boundary (`rl_training_backend()`,
  `rl_jsonl_backend()`) with group-relative advantage normalization, zero-variance
  group filtering, `OptimizerBudget` accounting, guaranteed backend teardown,
  and artifact-safe provenance. Validation bypasses the response cache so
  each score reflects the current policy. Backends that update weights in
  place can use `snapshot_chat` to preserve the winning policy for inference.
  Compiled pipelines retain the fallback Chat used by frozen predictors.
  Training records preserve each call's system prompt, adapter replies
  and retries, and the full text of ReAct tool observations.
  Before starting a session, GRPO checks
  that mutable predictors share one model and endpoint.
  Policy updates and selected checkpoints now reach the Chats that
  multi-chain comparison and RLM use to run their predictors.
  Exporting batches alone keeps the active model in the trial history.
  GRPO stops if a backend changes models without supplying a Chat for
  the new policy.
  When validation is disabled, the recorded trial and score describe the
  final policy returned by `compile()` (#231).
* Added `BootstrapFinetune()` teleprompter and a provider-neutral fine-tuning
  backend contract (`finetune_backend()`, `finetune_jsonl_backend()`,
  `finetune_openai_backend()`) for distilling teacher traces into fine-tuned
  model weights across single and multi-module programs. Training records
  retain probability evidence only for student decision fields. Dataset
  runs use each predictor's model unless you pass `.llm` (#232).
* Added a native promise-based async iteration loop and async fallback
  extraction path for factory-backed `rlm_module()` (`RLMModule$forward_async()`
  and `run_async()`), supporting `.return_format = "structured"` with full
  trace, REPL history, usage, and native reasoning parity matching synchronous
  `run()` (#227).
* Enhanced `react()` async execution and trajectory optimization: `run_async()`
  now supports explicit `.history` continuation for scalar `ReactModule` calls,
  `react_async_control()` adds `tool_mode = c("sequential", "concurrent")` and
  hard abort (`$abort()`, `abort_mode = "hard"`, and `$on_abort()` teardown
  hooks), and ReAct traces record plain-data `trajectory` steps preserved by
  `BootstrapFewShot()`, `format_demos()`, and `GEPA()` reflection (#194).
* Added fine-grained deterministic checkpoint resume to `SIMBA()`, persisting
  baseline rows, step/minibatch/variability candidate cursors, partial row
  evaluations, hard examples, generated rules and demos, patience state, best
  program, lineage, and RNG state. Resume checks the starting Chat settings
  and history. Partially scored candidates keep their trial IDs on resume
  and can win only after scoring completes (#207).
* Added fine-grained deterministic checkpoint resume to `COPRO()`, persisting
  failure-scan rows, baseline evaluation, depth/breadth generation cursors,
  deduplicated candidates, partial candidate evaluation rows, instruction
  history, best program, lineage, and RNG state (#206).
* Upgraded `GEPA()` with budget-driven search presets (`auto = c("light", "medium", "heavy")`)
  and `max_full_evals`, a cached validation subsample acceptance gate for
  lineage-merged candidates, and expanded deterministic checkpoint resume for
  `FlexModule`, `"all"` and custom `component_selector`s, `num_threads > 1`, and
  registered custom runtimes (#199).
* Upgraded `GEPA()` with single-pass multi-metric scoring (evaluating model
  inference once per candidate across all metrics in both standard and
  checkpointed runs) and optional `minibatch_size` screening for discovery and
  child acceptance (#221).
* Added an LLM-backed grounded instruction proposer and optional `prompt_model`,
  `init_temperature`, and `propose_instructions` controls to `MIPROv2()`,
  grounding instruction proposals in dataset summaries and sampled
  demonstrations with clean fallback to static tips (#224).
* Added System One / Decisions API support via `system_one_module()`
  (OpenRouter `/api/v1/decisions`, TypeSafe `/v1/systemone`, and Ollama
  `/v1/systemone`) mapping signature fields to `choice`, `noul`, and `score`
  primitives, and enabled structured `.metadata` telemetry (`tokens`, `cost`,
  `model`, `prompt`, `confidence`, `probabilities`, `decisions`) in
  `module_fn()` traces. Without an explicit total, `module_fn()` reports
  total tokens only when both input and output counts are known (#188).
* Added a unified `Embedder` abstraction (`Embedder`, `embedder()`, `embed()`,
  `as_vectorizer()`) with batching, per-text in-memory caching, L2
  normalization, `ragnar::embed_*()` provider routing, and first-class support
  in `KNNFewShot()` and `create_search_tool()` (#236).
* Added a DSPy-aligned Adapter abstraction (`Adapter()`, `ChatAdapter()`,
  `JSONAdapter()`, `adapter_format()`, `adapter_parse()`, `with_adapter()`,
  `local_adapter()`, `get_adapter()`) with `[[ ## field ## ]]` marker
  formatting/parsing, automatic parse-failure fallback (`ChatAdapter` ->
  `JSONAdapter`, `JSONAdapter` native structured -> JSON text with repair),
  and a `use_native_function_calling` toggle for text-based ReAct tool loops
  (#209).
* Added provider-side prompt caching controls (`prompt_cache_control()`,
  `with_prompt_caching()`, `local_prompt_caching()`, and
  `config$prompt_cache`) to separate static instructions and demonstrations
  into `system_prompt` for Anthropic `cache_control`, AWS Bedrock cache points,
  and OpenAI prefix caching (`prompt_cache_key`, `prompt_cache_retention`)
  (#235).

# dsprrr 0.1.0

Initial CRAN release. `dsprrr` is experimental and its API may still evolve.

## Core programming model

* Declare and transform LLM tasks with typed inputs, outputs, and instructions
  using `signature()`, `input()`, `with_instructions()`,
  `append_instructions()`, `with_reasoning()`, `signature_equal()`,
  `with_updated_fields()`, `append_input()`, `prepend_input()`,
  `append_output()`, `prepend_output()`, and `delete_field()` (#197, #216).
* Turn signatures into runnable programs with `module()`, `chain_of_thought()`
  (supporting `"rationale"`, `"plan"`, and `"native"` reasoning modes),
  `multi_chain_comparison()`, `react()` (including tool-loop
  `finalization = "submit"`), `rag_module()`, `module_fn()`, and
  code-executing modules (`program_of_thought()`, `code_act()`).
* Compose and harden programs with `pipeline()` / `%>>%`, `step()`,
  `parallel()` (`ParallelModule`) (#234), `best_of_n()`, `refine()`,
  `ensemble()` (with `reduce_majority()`, `reduce_weighted_vote()`, and
  `reduce_best_by_metric()`), and output assertions (`with_assertions()`,
  `assert_output()`, `suggest_output()`), including per-attempt temperature
  schedules (#213, #215, #217, #218, #219).
* Run programs on single inputs, vectors, or data frames with `run()`,
  `run_dataset()`, `concurrency_control()` (sequential, `ellmer` parallel, and
  `mirai` backends), `run_async()` (sharing the response cache with `run()` for
  prediction modules), `run_stream()`, and `stream_async()` (#210, #212).
* Manage chats, task-local execution contexts, portable conversation histories,
  and two-tier response caching with `dsp_configure()`, `with_lm()`,
  `local_lm()`, `with_prompt_history()`, `local_prompt_history()`,
  `conversation_history()`, `save_history()` / `load_history()`,
  `configure_cache()`, `cache_stats()`, and `dsprrr_sitrep()` (#198).
* Observe execution with a unified lifecycle event protocol
  (`lifecycle_listener()`, `with_lifecycle_listener()`,
  `local_lifecycle_listener()`, `lifecycle_stream_status_listener()`, and
  per-module `$add_listener()` methods) (#195) and OpenTelemetry tracing
  (`otel_lifecycle_listener()`, `with_otel_tracing()`, `local_otel_tracing()`)
  (#211).

## Evaluation and optimization

* Measure program quality with `evaluate()`, built-in metrics
  (`metric_exact_match()`, `metric_f1()`, `metric_contains()`,
  `metric_field_match()`, `metric_custom()`, `metric_threshold()`,
  `metric_with_feedback()`, `metric_with_trace()`), and `vitals` bridges
  (`as_vitals_solver()`, `as_vitals_task()`, `as_dsprrr_metric()`).
* Optimize demonstrations, instructions, and request settings across single
  predictors and composite module graphs (`named_parameters()`,
  `module_graph()`, `freeze_modules()`) with `compile()` and teleprompters
  (`LabeledFewShot()`, `BootstrapFewShot()`,
  `BootstrapFewShotWithRandomSearch()`, `KNNFewShot()`, `COPRO()`, `MIPROv2()`,
  `GEPA()`, `SIMBA()`, `GridSearchTeleprompter()`, `BetterTogether()`) or
  `optimize_grid()`, with isolated sampling controls, scheduled full
  evaluations, patience, and reproducible seeded splits (#187, #196, #203,
  #210, #213, #214, #222, #223).
* Inspect results, traces, prompts, and spend with `optimization_result()`,
  `optimization_summary()`, `best_params()`, `best_demos()`, `top_trials()`,
  `config_diff()`, `get_last_prompt()`, `inspect_history()`, `export_traces()`,
  `summarize_traces()`, `get_batch_metadata()`, and `session_cost()` (#202).

## Persistence and integrations

* Save and restore versioned program artifacts with `save_program()`,
  `load_program()`, `program_artifact()`, `program_artifact_id()`,
  `pin_module_config()`, `restore_module_config()`, and `export_module_code()`.
* Integrate with the wider R ecosystem via `as_ellmer_tool()`, `ragnar_tool()`,
  `create_search_tool()`, `use_dsprrr_template()`, `validate_workflow()`,
  `llm_predict()` (`parsnip` with `tune::tune_grid()` and `tune::tune_bayes()`
  workflows), and `dials` parameters (`temperature()`, `top_p()`,
  `reasoning_effort()`) (#203, #228).

## Experimental features

* Recursive Language Models (`rlm_module()`, `rlm()`, `mcp_repl_runner()`,
  `r_code_runner()`, `run_demo()`, plus `peek_chars()`, `peek_lines()`, and
  location-aware `search()` in RLM actions) (#225, #226), whole-program
  optimization (`flex()`), calibrated decision outputs (`with_decisions()`,
  `decision_bool()`, `decision_score()`, `decision_choice()`, `ReAnchor()`),
  and meta/agentic optimizers (`Omni()`, `AutoResearch()`, `MetaHarness()`).

## Requirements

* Requires R >= 4.1.0 and `ellmer` >= 0.5.0.
* Installing from source requires a C compiler (used for exact filesystem
  identity checks in local persistence guards).
