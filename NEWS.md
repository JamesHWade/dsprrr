# dsprrr (development version)

* Migrated `BootstrapFewShot()`, `COPRO()`, `SIMBA()`, `LabeledFewShot()`,
  `GridSearchTeleprompter()`, and `KNNFewShot()` onto the module-graph protocol
  (`named_parameters()` / `module_graph()`). `BootstrapFewShot()` now jointly
  compiles `ParallelModule`, fan-out/fan-in pipelines, wrappers, ensembles, and
  custom `graph_children()` composites; `COPRO()` and `SIMBA()` coordinate
  updates across unfrozen child predictors; `LabeledFewShot()`,
  `GridSearchTeleprompter()`, and `KNNFewShot()` target mutable graph
  predictors while respecting `freeze_modules()`. Grid search preserves each
  predictor's instructions unless a variant replaces them and applies suffixes
  to each predictor separately. It can still tune wrapper settings when
  the inner predictor is frozen or independently compiled.
  `named_parameters()` excludes `module_fn()` nodes (#196).

* Added `parallel()` (`ParallelModule`) for executing heterogeneous submodules
  on the same input sequentially, concurrently across `mirai` workers via
  `concurrency_control()`, or concurrently on the event loop via `run_async()`.
  Supports custom `.combine` reducers, `.on_error = "null"` partial resilience,
  `%>>%` fan-out/fan-in pipelines, `module_graph()`, `save_program()` /
  `load_program()`, lifecycle events, and OpenTelemetry spans. Scoped listeners
  also receive nested pipeline events from `mirai` workers. Branches preserve
  array and object inputs that represent a single example (#234).

* Added OpenTelemetry tracing over the lifecycle event protocol with
  `otel_lifecycle_listener()`, `with_otel_tracing()`, and
  `local_otel_tracing()`. Semantic parent spans wrap modules, pipeline steps,
  evaluations, epochs, and optimizer trials while `ellmer`'s native chat and
  tool spans attach as children without duplication. Span status reports
  the error type and omits the original message (#211).

* Added a unified lifecycle event protocol with `lifecycle_listener()`,
  `with_lifecycle_listener()`, `local_lifecycle_listener()`,
  `lifecycle_stream_status_listener()`, and per-module `$add_listener()` /
  `$remove_listener()` / `$get_listeners()` / `$clear_listeners()` methods.
  Events carry stable `call_id` / `parent_id` nesting across sync, async, and
  parallel execution for modules, pipeline steps, provider calls, tools, cache
  activity, evaluations, optimizer trials, and stream statuses, with opt-in
  redacted payloads and isolated callback errors. Error messages can contain
  inputs, so only listeners that request payloads receive redacted details
  (#195).

* `with_lm()` keeps a scoped chat across promise callbacks. `local_lm()`
  and `local_prompt_history()` keep their settings private while a
  `coro::async()` task waits. New `with_prompt_history()` and `local_prompt_history()`
  scope `inspect_history()`, `get_last_prompt()`, `session_cost()`, and
  `clear_prompt_history()` to a task, and Shiny reactive sessions isolate prompt
  history per session automatically (#198).

* `SIMBA()` samples each minibatch attempt independently with caching enabled.
  Set `variability_temperature` to change sampling while finding hard examples
  without changing how candidates are scored (#213).

* `MIPROv2()` now samples each trial separately, even when scoring the same
  candidate again. `trial_temperature` affects only the search (#213).

* `COPRO()` now applies `init_temperature` to each independent instruction
  rewrite. Set it to `NULL` to keep the prompt model's own settings (#213).

* `BootstrapFewShot()` and its random search and `MIPROv2()` callers apply
  `teacher_settings` while generating demos. Separate rounds can sample
  different answers without changing the student's settings (#213).

* `GEPA()` caches responses separately for each candidate in a generation.
  Metrics on the same candidate can reuse predictions. Set `reflection_temperature`
  to control rewrites independently of task evaluation (#213).

* Optimizers now preserve shared predictors and custom graph children when
  copying programs, while keeping chat histories independent (#196).

* `best_of_n()`, `refine()`, and `with_assertions()` accept an optional
  `attempt_temperature` for all attempts or a separate value for each one.
  The wrapped module keeps its original settings (#213).

* Start a new checkpoint for `BootstrapFewShot()`, `MIPROv2()`, and `GEPA()`
  after updating. These optimizers reject older checkpoints to avoid mixing
  scores from different sampling and caching rules (#213).

* The tidymodels vignette shows how to tune `llm_predict()` with
  `tune::tune_bayes()` and the ranges from `module_parameters()` (#228).

* `run_dataset()` now gives a one-row Predict dataset its own chat, so
  evaluating a single example leaves the original history intact (#213).

* `reduce_best_by_metric()` can select ensemble outputs using each row's
  label without passing it to members. Majority and weighted voting warn
  when they drop missing votes and fail if no votes remain (#218).

* `as_reward_fn()`, `best_of_n()`, `refine()` and `reduce_best_by_metric()`
  use the score returned by feedback metrics (#215).

* `as_vitals_solver()` returns `NA_character_` for missing or empty text
  predictions and keeps the other rows in the batch (#215).

* `best_of_n()`, `refine()`, `with_assertions()` and `pipeline()` reject
  multi-row data frames passed directly to `$forward()`. Pipeline streaming
  checks the same boundary. Use `run_dataset()` for multiple rows (#219).

* `BootstrapFewShot()` keeps all labeled output fields and passes the training
  row to multi-output metrics such as `metric_field_match()` (#187).

* `COPRO()` and `SIMBA()` now reject pipelines and other composite modules
  before spending model calls on edits that leave the children unchanged (#214).

* `GridSearchTeleprompter()` accepts a `seed` for its validation split.
  Seeded draws in `LabeledFewShot()` and seeded validation splits leave the
  caller's random number stream unchanged (#210).

* `MIPROv2()` uses scheduled full evaluations to check the strongest
  minibatch candidates that still need a full score. Resuming an older
  checkpoint preserves valid scores even after missing evaluations (#223).

* `module()` labels few-shot examples with the output names from the
  signature (#216).

* `multi_chain_comparison()` gives each attempt a separate cache entry.
  `program_of_thought()` can cache code generation and repair while running
  the code on every call. ReAct and CodeAct always run their tool loops (#212).

* `rag_module()` includes retrieved context once, even when the signature
  declares the context field (#220).

* `refine()` and `with_assertions()` include retry feedback in custom
  prediction templates that omit the feedback field (#217).

* `run_async()` shares the response cache with `run()` for prediction modules.
  Async cache hits report zero provider calls. Pass `.cache = FALSE` to
  skip the cache for a call (#210).

* `signature()` preserves commas and apostrophes in quoted enum values (#216).

* `summarize_traces()` and `summarize_traces_df()` report an unknown total
  when any row lacks a latency measurement and average only measured rows
  (#202).

* `signature_equal()` compares the instructions, fields and nested types
  of two signatures, including signatures read back from disk (#197).

* `rag_module()` skips missing, empty or multivalued query fields when
  looking for a retrieval query. Its `$reset_copy()` method now preserves
  `fail_on_retrieval_error` so a strict copy stops before calling the model
  when retrieval fails (#203).

* `KNNFewShot()` preserves array and object fields as one cell per query in
  `run()` and `run_dataset()`. It rejects multiple values in a scalar field
  before embedding (#203).

* RLM actions can use `peek_chars()` and `peek_lines()` to choose explicit
  units for strings and character vectors. Existing `peek()` calls keep
  their original behavior (#226).

* In RLM actions, `search(..., locations = TRUE)` returns line numbers,
  character positions and UTF-8 byte offsets alongside each match (#225).

* `get_batch_metadata()` reports elapsed milliseconds once for each native
  ellmer wave, including each evaluation epoch. Unmeasured row latencies
  are `NA` in results and traces (#202).

* `llm_predict()` supports `update()` so `tune_grid()` can apply candidate
  parameter values in a tidymodels workflow (#203).

* `with_updated_fields()`, `append_input()`, `prepend_input()`, `append_output()`,
  `prepend_output()` and `delete_field()` edit a signature without changing
  the original (#197).

* `SIMBA()` now samples another minibatch after a step fails to improve the
  score. It stops after three consecutive misses by default. Set
  `patience = 1L` to restore the previous stopping rule (#222).

# dsprrr 0.1.0

Initial CRAN release. `dsprrr` is experimental and its API may still evolve.

* Keep examples and tests compatible with CRAN temporary directories without
  relaxing the persistent-storage guards.
* Run a focused set of core and storage checks on CRAN; developer CI still
  runs the full suite.
* Cite the upstream source for the Omni announcement through a pinned link.

## Core programming model

* Declare LLM tasks with typed inputs, outputs, and instructions using
  `signature()`, `input()`, `with_instructions()`, `append_instructions()`,
  and `with_reasoning()`.
* Turn signatures into runnable programs with `module()`, `chain_of_thought()`
  (supporting `"rationale"`, `"plan"`, and `"native"` reasoning modes),
  `multi_chain_comparison()`, `react()` (including tool-loop `finalization = "submit"`),
  `rag_module()`, `module_fn()`, and code-executing modules (`program_of_thought()`,
  `code_act()`).
* Compose and harden programs with `pipeline()` / `%>>%`, `step()`,
  `best_of_n()`, `refine()`, `ensemble()`, and output assertions
  (`with_assertions()`, `assert_output()`, `suggest_output()`).
* Run programs on single inputs, vectors, or data frames with `run()`,
  `run_dataset()`, `concurrency_control()` (sequential, `ellmer` parallel, and
  `mirai` backends), `run_async()`, `run_stream()`, and `stream_async()`.
* Manage chats, portable conversation histories, and two-tier response caching
  with `dsp_configure()`, `with_lm()`, `local_lm()`, `conversation_history()`,
  `save_history()` / `load_history()`, `configure_cache()`, `cache_stats()`,
  and `dsprrr_sitrep()`.

## Evaluation and optimization

* Measure program quality with `evaluate()`, built-in metrics
  (`metric_exact_match()`, `metric_f1()`, `metric_contains()`,
  `metric_field_match()`, `metric_custom()`, `metric_threshold()`,
  `metric_with_feedback()`, `metric_with_trace()`), and `vitals` bridges
  (`as_vitals_solver()`, `as_vitals_task()`, `as_dsprrr_metric()`).
* Optimize demonstrations, instructions, and request settings with `compile()`
  and teleprompters (`LabeledFewShot()`, `BootstrapFewShot()`,
  `BootstrapFewShotWithRandomSearch()`, `KNNFewShot()`, `COPRO()`, `MIPROv2()`,
  `GEPA()`, `SIMBA()`, `GridSearchTeleprompter()`, `BetterTogether()`) or
  `optimize_grid()`.
* Inspect results, traces, prompts, and spend with `optimization_result()`,
  `optimization_summary()`, `best_params()`, `best_demos()`, `top_trials()`,
  `config_diff()`, `get_last_prompt()`, `inspect_history()`, `export_traces()`,
  `summarize_traces()`, and `session_cost()`.

## Persistence and integrations

* Save and restore versioned program artifacts with `save_program()`,
  `load_program()`, `program_artifact()`, `program_artifact_id()`,
  `pin_module_config()`, `restore_module_config()`, and `export_module_code()`.
* Integrate with the wider R ecosystem via `as_ellmer_tool()`, `ragnar_tool()`,
  `create_search_tool()`, `use_dsprrr_template()`, `validate_workflow()`,
  `llm_predict()` (`parsnip`), and `dials` parameters (`temperature()`,
  `top_p()`, `reasoning_effort()`).

## Experimental features

* Recursive Language Models (`rlm_module()`, `rlm()`, `mcp_repl_runner()`,
  `r_code_runner()`, `run_demo()`), whole-program optimization (`flex()`),
  calibrated decision outputs (`with_decisions()`, `decision_bool()`,
  `decision_score()`, `decision_choice()`, `ReAnchor()`), and meta/agentic
  optimizers (`Omni()`, `AutoResearch()`, `MetaHarness()`).

## Requirements

* Requires R >= 4.1.0 and `ellmer` >= 0.5.0.
* Installing from source requires a C compiler (used for exact filesystem
  identity checks in local persistence guards).
