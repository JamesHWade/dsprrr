# Changelog

## dsprrr (development version)

- Migrated
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
  [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md),
  [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md),
  [`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md),
  [`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md),
  and
  [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
  onto the module-graph protocol
  ([`named_parameters()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  /
  [`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)).
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  now jointly compiles `ParallelModule`, fan-out/fan-in pipelines,
  wrappers, ensembles, and custom `graph_children()` composites;
  [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md)
  and
  [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md)
  coordinate updates across unfrozen child predictors;
  [`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md),
  [`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md),
  and
  [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
  target mutable graph predictors while respecting
  [`freeze_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md).
  Grid search preserves each predictor’s instructions unless a variant
  replaces them and applies suffixes to each predictor separately. It
  can still tune wrapper settings when the inner predictor is frozen or
  independently compiled.
  [`named_parameters()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  excludes
  [`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md)
  nodes ([\#196](https://github.com/JamesHWade/dsprrr/issues/196)).

- Added
  [`parallel()`](https://jameshwade.github.io/dsprrr/reference/parallel.md)
  (`ParallelModule`) for executing heterogeneous submodules on the same
  input sequentially, concurrently across `mirai` workers via
  [`concurrency_control()`](https://jameshwade.github.io/dsprrr/reference/concurrency_control.md),
  or concurrently on the event loop via
  [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md).
  Supports custom `.combine` reducers, `.on_error = "null"` partial
  resilience, `%>>%` fan-out/fan-in pipelines,
  [`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md),
  [`save_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
  /
  [`load_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md),
  lifecycle events, and OpenTelemetry spans. Scoped listeners also
  receive nested pipeline events from `mirai` workers. Branches preserve
  array and object inputs that represent a single example
  ([\#234](https://github.com/JamesHWade/dsprrr/issues/234)).

- Added OpenTelemetry tracing over the lifecycle event protocol with
  [`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md),
  [`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md),
  and
  [`local_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md).
  Semantic parent spans wrap modules, pipeline steps, evaluations,
  epochs, and optimizer trials while `ellmer`’s native chat and tool
  spans attach as children without duplication. Span status reports the
  error type and omits the original message
  ([\#211](https://github.com/JamesHWade/dsprrr/issues/211)).

- Added a unified lifecycle event protocol with
  [`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md),
  [`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
  [`local_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md),
  [`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md),
  and per-module `$add_listener()` / `$remove_listener()` /
  `$get_listeners()` / `$clear_listeners()` methods. Events carry stable
  `call_id` / `parent_id` nesting across sync, async, and parallel
  execution for modules, pipeline steps, provider calls, tools, cache
  activity, evaluations, optimizer trials, and stream statuses, with
  opt-in redacted payloads and isolated callback errors. Error messages
  can contain inputs, so only listeners that request payloads receive
  redacted details
  ([\#195](https://github.com/JamesHWade/dsprrr/issues/195)).

- [`with_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md)
  keeps a scoped chat across promise callbacks.
  [`local_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md)
  and
  [`local_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md)
  keep their settings private while a
  [`coro::async()`](https://coro.r-lib.org/reference/async.html) task
  waits. New
  [`with_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md)
  and
  [`local_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md)
  scope
  [`inspect_history()`](https://jameshwade.github.io/dsprrr/reference/inspect_history.md),
  [`get_last_prompt()`](https://jameshwade.github.io/dsprrr/reference/get_last_prompt.md),
  [`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md),
  and
  [`clear_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/clear_prompt_history.md)
  to a task, and Shiny reactive sessions isolate prompt history per
  session automatically
  ([\#198](https://github.com/JamesHWade/dsprrr/issues/198)).

- [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md)
  samples each minibatch attempt independently with caching enabled. Set
  `variability_temperature` to change sampling while finding hard
  examples without changing how candidates are scored
  ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md)
  now samples each trial separately, even when scoring the same
  candidate again. `trial_temperature` affects only the search
  ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md)
  now applies `init_temperature` to each independent instruction
  rewrite. Set it to `NULL` to keep the prompt model’s own settings
  ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  and its random search and
  [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md)
  callers apply `teacher_settings` while generating demos. Separate
  rounds can sample different answers without changing the student’s
  settings ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md)
  caches responses separately for each candidate in a generation.
  Metrics on the same candidate can reuse predictions. Set
  `reflection_temperature` to control rewrites independently of task
  evaluation ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- Optimizers now preserve shared predictors and custom graph children
  when copying programs, while keeping chat histories independent
  ([\#196](https://github.com/JamesHWade/dsprrr/issues/196)).

- [`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
  [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md),
  and
  [`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md)
  accept an optional `attempt_temperature` for all attempts or a
  separate value for each one. The wrapped module keeps its original
  settings ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- Start a new checkpoint for
  [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md),
  [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md),
  and [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md)
  after updating. These optimizers reject older checkpoints to avoid
  mixing scores from different sampling and caching rules
  ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- The tidymodels vignette shows how to tune
  [`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md)
  with
  [`tune::tune_bayes()`](https://tune.tidymodels.org/reference/tune_bayes.html)
  and the ranges from
  [`module_parameters()`](https://jameshwade.github.io/dsprrr/reference/module_parameters.md)
  ([\#228](https://github.com/JamesHWade/dsprrr/issues/228)).

- [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md)
  now gives a one-row Predict dataset its own chat, so evaluating a
  single example leaves the original history intact
  ([\#213](https://github.com/JamesHWade/dsprrr/issues/213)).

- [`reduce_best_by_metric()`](https://jameshwade.github.io/dsprrr/reference/reduce_best_by_metric.md)
  can select ensemble outputs using each row’s label without passing it
  to members. Majority and weighted voting warn when they drop missing
  votes and fail if no votes remain
  ([\#218](https://github.com/JamesHWade/dsprrr/issues/218)).

- [`as_reward_fn()`](https://jameshwade.github.io/dsprrr/reference/as_reward_fn.md),
  [`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
  [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md)
  and
  [`reduce_best_by_metric()`](https://jameshwade.github.io/dsprrr/reference/reduce_best_by_metric.md)
  use the score returned by feedback metrics
  ([\#215](https://github.com/JamesHWade/dsprrr/issues/215)).

- [`as_vitals_solver()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_solver.md)
  returns `NA_character_` for missing or empty text predictions and
  keeps the other rows in the batch
  ([\#215](https://github.com/JamesHWade/dsprrr/issues/215)).

- [`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
  [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md),
  [`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md)
  and
  [`pipeline()`](https://jameshwade.github.io/dsprrr/reference/pipeline.md)
  reject multi-row data frames passed directly to `$forward()`. Pipeline
  streaming checks the same boundary. Use
  [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md)
  for multiple rows
  ([\#219](https://github.com/JamesHWade/dsprrr/issues/219)).

- [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  keeps all labeled output fields and passes the training row to
  multi-output metrics such as
  [`metric_field_match()`](https://jameshwade.github.io/dsprrr/reference/metric_field_match.md)
  ([\#187](https://github.com/JamesHWade/dsprrr/issues/187)).

- [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md)
  and
  [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md)
  now reject pipelines and other composite modules before spending model
  calls on edits that leave the children unchanged
  ([\#214](https://github.com/JamesHWade/dsprrr/issues/214)).

- [`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md)
  accepts a `seed` for its validation split. Seeded draws in
  [`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md)
  and seeded validation splits leave the caller’s random number stream
  unchanged ([\#210](https://github.com/JamesHWade/dsprrr/issues/210)).

- [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md)
  uses scheduled full evaluations to check the strongest minibatch
  candidates that still need a full score. Resuming an older checkpoint
  preserves valid scores even after missing evaluations
  ([\#223](https://github.com/JamesHWade/dsprrr/issues/223)).

- [`module()`](https://jameshwade.github.io/dsprrr/reference/module.md)
  labels few-shot examples with the output names from the signature
  ([\#216](https://github.com/JamesHWade/dsprrr/issues/216)).

- [`multi_chain_comparison()`](https://jameshwade.github.io/dsprrr/reference/multi_chain_comparison.md)
  gives each attempt a separate cache entry.
  [`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md)
  can cache code generation and repair while running the code on every
  call. ReAct and CodeAct always run their tool loops
  ([\#212](https://github.com/JamesHWade/dsprrr/issues/212)).

- [`rag_module()`](https://jameshwade.github.io/dsprrr/reference/rag_module.md)
  includes retrieved context once, even when the signature declares the
  context field
  ([\#220](https://github.com/JamesHWade/dsprrr/issues/220)).

- [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md)
  and
  [`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md)
  include retry feedback in custom prediction templates that omit the
  feedback field
  ([\#217](https://github.com/JamesHWade/dsprrr/issues/217)).

- [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
  shares the response cache with
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) for
  prediction modules. Async cache hits report zero provider calls. Pass
  `.cache = FALSE` to skip the cache for a call
  ([\#210](https://github.com/JamesHWade/dsprrr/issues/210)).

- [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  preserves commas and apostrophes in quoted enum values
  ([\#216](https://github.com/JamesHWade/dsprrr/issues/216)).

- [`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md)
  and
  [`summarize_traces_df()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces_df.md)
  report an unknown total when any row lacks a latency measurement and
  average only measured rows
  ([\#202](https://github.com/JamesHWade/dsprrr/issues/202)).

- [`signature_equal()`](https://jameshwade.github.io/dsprrr/reference/signature_equal.md)
  compares the instructions, fields and nested types of two signatures,
  including signatures read back from disk
  ([\#197](https://github.com/JamesHWade/dsprrr/issues/197)).

- [`rag_module()`](https://jameshwade.github.io/dsprrr/reference/rag_module.md)
  skips missing, empty or multivalued query fields when looking for a
  retrieval query. Its `$reset_copy()` method now preserves
  `fail_on_retrieval_error` so a strict copy stops before calling the
  model when retrieval fails
  ([\#203](https://github.com/JamesHWade/dsprrr/issues/203)).

- [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
  preserves array and object fields as one cell per query in
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) and
  [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md).
  It rejects multiple values in a scalar field before embedding
  ([\#203](https://github.com/JamesHWade/dsprrr/issues/203)).

- RLM actions can use `peek_chars()` and `peek_lines()` to choose
  explicit units for strings and character vectors. Existing `peek()`
  calls keep their original behavior
  ([\#226](https://github.com/JamesHWade/dsprrr/issues/226)).

- In RLM actions, `search(..., locations = TRUE)` returns line numbers,
  character positions and UTF-8 byte offsets alongside each match
  ([\#225](https://github.com/JamesHWade/dsprrr/issues/225)).

- [`get_batch_metadata()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  reports elapsed milliseconds once for each native ellmer wave,
  including each evaluation epoch. Unmeasured row latencies are `NA` in
  results and traces
  ([\#202](https://github.com/JamesHWade/dsprrr/issues/202)).

- [`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md)
  supports [`update()`](https://rdrr.io/r/stats/update.html) so
  `tune_grid()` can apply candidate parameter values in a tidymodels
  workflow ([\#203](https://github.com/JamesHWade/dsprrr/issues/203)).

- [`with_updated_fields()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`append_input()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`prepend_input()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`append_output()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md),
  [`prepend_output()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  and
  [`delete_field()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  edit a signature without changing the original
  ([\#197](https://github.com/JamesHWade/dsprrr/issues/197)).

- [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md)
  now samples another minibatch after a step fails to improve the score.
  It stops after three consecutive misses by default. Set
  `patience = 1L` to restore the previous stopping rule
  ([\#222](https://github.com/JamesHWade/dsprrr/issues/222)).

## dsprrr 0.1.0

Initial CRAN release. `dsprrr` is experimental and its API may still
evolve.

- Keep examples and tests compatible with CRAN temporary directories
  without relaxing the persistent-storage guards.
- Run a focused set of core and storage checks on CRAN; developer CI
  still runs the full suite.
- Cite the upstream source for the Omni announcement through a pinned
  link.

### Core programming model

- Declare LLM tasks with typed inputs, outputs, and instructions using
  [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md),
  [`input()`](https://jameshwade.github.io/dsprrr/reference/input.md),
  [`with_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md),
  [`append_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md),
  and
  [`with_reasoning()`](https://jameshwade.github.io/dsprrr/reference/with_reasoning.md).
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
  [`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md),
  [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md),
  [`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md),
  and output assertions
  ([`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md),
  [`assert_output()`](https://jameshwade.github.io/dsprrr/reference/assertions.md),
  [`suggest_output()`](https://jameshwade.github.io/dsprrr/reference/assertions.md)).
- Run programs on single inputs, vectors, or data frames with
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md),
  [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md),
  [`concurrency_control()`](https://jameshwade.github.io/dsprrr/reference/concurrency_control.md)
  (sequential, `ellmer` parallel, and `mirai` backends),
  [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md),
  [`run_stream()`](https://jameshwade.github.io/dsprrr/reference/run_stream.md),
  and
  [`stream_async()`](https://jameshwade.github.io/dsprrr/reference/stream_async.md).
- Manage chats, portable conversation histories, and two-tier response
  caching with
  [`dsp_configure()`](https://jameshwade.github.io/dsprrr/reference/dsp_configure.md),
  [`with_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md),
  [`local_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md),
  [`conversation_history()`](https://jameshwade.github.io/dsprrr/reference/conversation_history.md),
  [`save_history()`](https://jameshwade.github.io/dsprrr/reference/save_history.md)
  /
  [`load_history()`](https://jameshwade.github.io/dsprrr/reference/load_history.md),
  [`configure_cache()`](https://jameshwade.github.io/dsprrr/reference/configure_cache.md),
  [`cache_stats()`](https://jameshwade.github.io/dsprrr/reference/cache_stats.md),
  and
  [`dsprrr_sitrep()`](https://jameshwade.github.io/dsprrr/reference/dsprrr_sitrep.md).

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
- Optimize demonstrations, instructions, and request settings with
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
  [`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md).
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
  and
  [`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md).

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
  (`parsnip`), and `dials` parameters
  ([`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md),
  [`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md),
  [`reasoning_effort()`](https://jameshwade.github.io/dsprrr/reference/reasoning_effort.md)).

### Experimental features

- Recursive Language Models
  ([`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md),
  [`rlm()`](https://jameshwade.github.io/dsprrr/reference/rlm.md),
  [`mcp_repl_runner()`](https://jameshwade.github.io/dsprrr/reference/mcp_repl_runner.md),
  [`r_code_runner()`](https://jameshwade.github.io/dsprrr/reference/r_code_runner.md),
  [`run_demo()`](https://jameshwade.github.io/dsprrr/reference/run_demo.md)),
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
