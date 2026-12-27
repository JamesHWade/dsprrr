# Package index

## Signatures

Declare a task’s inputs, typed outputs and instructions.

- [`signature()`](https://jameshwade.github.io/dsprrr/reference/signature.md)
  : Define a module's inputs and outputs
- [`input()`](https://jameshwade.github.io/dsprrr/reference/input.md) :
  Describe one signature input
- [`with_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md)
  [`append_instructions()`](https://jameshwade.github.io/dsprrr/reference/with_instructions.md)
  : Replace or extend signature instructions
- [`signature_equal()`](https://jameshwade.github.io/dsprrr/reference/signature_equal.md)
  : Compare two signatures
- [`with_updated_fields()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  [`append_input()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  [`prepend_input()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  [`append_output()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  [`prepend_output()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  [`delete_field()`](https://jameshwade.github.io/dsprrr/reference/with_updated_fields.md)
  : Edit, add or delete fields in a signature
- [`with_reasoning()`](https://jameshwade.github.io/dsprrr/reference/with_reasoning.md)
  : Add a reasoning field to a signature
- [`without_reasoning()`](https://jameshwade.github.io/dsprrr/reference/without_reasoning.md)
  : Remove the reasoning field from a signature
- [`has_reasoning()`](https://jameshwade.github.io/dsprrr/reference/has_reasoning.md)
  : Test whether a signature has a reasoning field

## Build a program

Turn a signature into a module.
[`module()`](https://jameshwade.github.io/dsprrr/reference/module.md)
makes one model call; the other constructors answer the same signature
in a different way.

- [`module()`](https://jameshwade.github.io/dsprrr/reference/module.md)
  : Create a prediction module
- [`chain_of_thought()`](https://jameshwade.github.io/dsprrr/reference/chain_of_thought.md)
  : Create a chain-of-thought module
- [`multi_chain_comparison()`](https://jameshwade.github.io/dsprrr/reference/multi_chain_comparison.md)
  : Compare several reasoning chains and synthesize an answer
- [`react()`](https://jameshwade.github.io/dsprrr/reference/react.md) :
  Create a tool-using ReAct module
- [`rag_module()`](https://jameshwade.github.io/dsprrr/reference/rag_module.md)
  : Create a retrieval-augmented generation module
- [`module_fn()`](https://jameshwade.github.io/dsprrr/reference/module_fn.md)
  : Wrap an R function as a module
- [`flex()`](https://jameshwade.github.io/dsprrr/reference/flex.md)
  **\[experimental\]** : Flex: a module whose implementation can be
  optimized

## Compose programs

Chain modules, retry them with a reward, combine answers, or transform
program graphs.

- [`` `%>>%` ``](https://jameshwade.github.io/dsprrr/reference/pipeline.md)
  [`pipeline()`](https://jameshwade.github.io/dsprrr/reference/pipeline.md)
  : Chain modules into a pipeline
- [`step()`](https://jameshwade.github.io/dsprrr/reference/step.md) :
  Configure one pipeline step
- [`parallel()`](https://jameshwade.github.io/dsprrr/reference/parallel.md)
  : Run heterogeneous modules in parallel on the same input
- [`best_of_n()`](https://jameshwade.github.io/dsprrr/reference/best_of_n.md)
  : Run a module up to N times and keep the best result
- [`refine()`](https://jameshwade.github.io/dsprrr/reference/refine.md)
  : Retry a module with feedback until it scores well
- [`as_reward_fn()`](https://jameshwade.github.io/dsprrr/reference/as_reward_fn.md)
  : Turn a metric into a reward function
- [`ensemble()`](https://jameshwade.github.io/dsprrr/reference/ensemble.md)
  : Combine several modules into one
- [`reduce_majority()`](https://jameshwade.github.io/dsprrr/reference/reduce_majority.md)
  : Pick the most common ensemble output
- [`reduce_weighted_vote()`](https://jameshwade.github.io/dsprrr/reference/reduce_weighted_vote.md)
  : Pick the ensemble output with the most total weight
- [`reduce_first()`](https://jameshwade.github.io/dsprrr/reference/reduce_first.md)
  : Pick the first successful ensemble output
- [`reduce_best_by_metric()`](https://jameshwade.github.io/dsprrr/reference/reduce_best_by_metric.md)
  : Pick the ensemble output that scores best against a known answer
- [`module_graph()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`named_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`named_parameters()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`map_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`replace_module()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`freeze_modules()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`is_module_frozen()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`set_module_lm()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  [`module_children()`](https://jameshwade.github.io/dsprrr/reference/module-graph.md)
  : Inspect and transform nested programs

## Programs that run code

Let a model write and run R code, and choose where that code runs.

- [`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md)
  : Create a Program of Thought module that answers by running R code
- [`code_act()`](https://jameshwade.github.io/dsprrr/reference/code_act.md)
  : Create a CodeAct agent that calls tools and runs R code
- [`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md)
  **\[experimental\]** : Create an RLM module that explores its inputs
  with R code
- [`rlm()`](https://jameshwade.github.io/dsprrr/reference/rlm.md) : Run
  a recursive language model (RLM) in one call
- [`r_code_runner()`](https://jameshwade.github.io/dsprrr/reference/r_code_runner.md)
  : Run R code in a separate process
- [`mcp_repl_runner()`](https://jameshwade.github.io/dsprrr/reference/mcp_repl_runner.md)
  : Run R code in an operating-system sandbox with mcp-repl
- [`run_demo()`](https://jameshwade.github.io/dsprrr/reference/run_demo.md)
  : Run the interactive RLM demo

## Run programs

Run a module on named inputs or on a data frame, in parallel,
asynchronously or as a stream, and read what came back.

- [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) : Run
  a module on named inputs
- [`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md)
  : Run a module on each row of a data frame
- [`predict(`*`<Module>`*`)`](https://jameshwade.github.io/dsprrr/reference/predict.Module.md)
  : Predict with a module on new data
- [`concurrency_control()`](https://jameshwade.github.io/dsprrr/reference/concurrency_control.md)
  : Control how batches run in parallel
- [`run_async()`](https://jameshwade.github.io/dsprrr/reference/run_async.md)
  : Run a module asynchronously
- [`react_async_control()`](https://jameshwade.github.io/dsprrr/reference/react_async_control.md)
  : Create control for asynchronous ReAct execution
- [`run_stream()`](https://jameshwade.github.io/dsprrr/reference/run_stream.md)
  : Run a module with streaming callbacks
- [`stream_listener()`](https://jameshwade.github.io/dsprrr/reference/stream_listener.md)
  : Listen to one output field while streaming
- [`stream_async()`](https://jameshwade.github.io/dsprrr/reference/stream_async.md)
  : Stream a module's text output asynchronously
- [`get_output()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  [`get_metadata()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  [`get_batch_metadata()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  [`get_history()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  [`get_tokens()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  [`get_cost()`](https://jameshwade.github.io/dsprrr/reference/accessors.md)
  : Extract outputs, metadata and costs from results

## Conversation history

Copy, inspect, and save portable ellmer conversation turns.

- [`conversation_history()`](https://jameshwade.github.io/dsprrr/reference/conversation_history.md)
  : Construct a portable conversation history
- [`history_turns()`](https://jameshwade.github.io/dsprrr/reference/history_turns.md)
  : Reconstruct native ellmer turns from conversation history
- [`save_history()`](https://jameshwade.github.io/dsprrr/reference/save_history.md)
  : Save conversation history as JSON
- [`load_history()`](https://jameshwade.github.io/dsprrr/reference/load_history.md)
  : Load conversation history from JSON

## Validate outputs

Check outputs and retry with feedback when a check fails.

- [`with_assertions()`](https://jameshwade.github.io/dsprrr/reference/with_assertions.md)
  : Validate a module's outputs and retry on failure
- [`assert_output()`](https://jameshwade.github.io/dsprrr/reference/assertions.md)
  [`suggest_output()`](https://jameshwade.github.io/dsprrr/reference/assertions.md)
  [`assertion_set()`](https://jameshwade.github.io/dsprrr/reference/assertions.md)
  : Define output assertions
- [`assert_length()`](https://jameshwade.github.io/dsprrr/reference/assert_length.md)
  : Assert the length of an output
- [`assert_contains()`](https://jameshwade.github.io/dsprrr/reference/assert_contains.md)
  : Assert that an output contains a string
- [`assert_not_contains()`](https://jameshwade.github.io/dsprrr/reference/assert_not_contains.md)
  : Assert that an output does not contain a string
- [`assert_matches()`](https://jameshwade.github.io/dsprrr/reference/assert_matches.md)
  : Assert that an output matches a regular expression
- [`assert_not_matches()`](https://jameshwade.github.io/dsprrr/reference/assert_not_matches.md)
  : Assert that an output does not match a regular expression
- [`assert_one_of()`](https://jameshwade.github.io/dsprrr/reference/assert_one_of.md)
  : Assert that an output is one of a set of values
- [`assert_range()`](https://jameshwade.github.io/dsprrr/reference/assert_range.md)
  : Assert that a numeric output is within a range
- [`assert_not_empty()`](https://jameshwade.github.io/dsprrr/reference/assert_not_empty.md)
  : Assert that an output is not empty
- [`assert_custom()`](https://jameshwade.github.io/dsprrr/reference/assert_custom.md)
  : Assert a custom condition

## Evaluate

Score a program on labeled data with a metric.

- [`evaluate()`](https://jameshwade.github.io/dsprrr/reference/evaluate.md)
  : Score a module on a dataset
- [`metric_exact_match()`](https://jameshwade.github.io/dsprrr/reference/metric_exact_match.md)
  : Exact-match metric
- [`metric_f1()`](https://jameshwade.github.io/dsprrr/reference/metric_f1.md)
  : Token-overlap F1 metric
- [`metric_contains()`](https://jameshwade.github.io/dsprrr/reference/metric_contains.md)
  : Metric that checks for a pattern in the output
- [`metric_field_match()`](https://jameshwade.github.io/dsprrr/reference/metric_field_match.md)
  : Metric that compares several output fields
- [`metric_custom()`](https://jameshwade.github.io/dsprrr/reference/metric_custom.md)
  : Wrap a custom metric function
- [`metric_threshold()`](https://jameshwade.github.io/dsprrr/reference/metric_threshold.md)
  : Turn a numeric metric into pass/fail
- [`metric_with_feedback()`](https://jameshwade.github.io/dsprrr/reference/metric_with_feedback.md)
  : Metric that returns a score and feedback
- [`metric_with_trace()`](https://jameshwade.github.io/dsprrr/reference/metric_with_trace.md)
  : Metric that also sees the execution trace
- [`metric_model_graded_qa()`](https://jameshwade.github.io/dsprrr/reference/vitals_metrics.md)
  [`metric_model_graded_fact()`](https://jameshwade.github.io/dsprrr/reference/vitals_metrics.md)
  [`metric_detect_match()`](https://jameshwade.github.io/dsprrr/reference/vitals_metrics.md)
  [`metric_detect_includes()`](https://jameshwade.github.io/dsprrr/reference/vitals_metrics.md)
  [`metric_detect_pattern()`](https://jameshwade.github.io/dsprrr/reference/vitals_metrics.md)
  : Metrics built on vitals scorers

## Optimize with compile()

Optimizers, which dsprrr calls teleprompters, tune a program’s
demonstrations or instructions against a metric. The “Choose an
optimizer” article compares them.

- [`compile()`](https://jameshwade.github.io/dsprrr/reference/compile.md)
  : Optimize a program with a teleprompter
- [`LabeledFewShot()`](https://jameshwade.github.io/dsprrr/reference/LabeledFewShot.md)
  : Labeled few-shot: add training rows as demonstrations
- [`BootstrapFewShot()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShot.md)
  : BootstrapFewShot: keep the program's own successful outputs as demos
- [`BootstrapFewShotWithRandomSearch()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFewShotWithRandomSearch.md)
  : BootstrapFewShot with random search over candidate programs
- [`KNNFewShot()`](https://jameshwade.github.io/dsprrr/reference/KNNFewShot.md)
  : KNN few-shot: choose demonstrations by similarity at run time
- [`COPRO()`](https://jameshwade.github.io/dsprrr/reference/COPRO.md) :
  COPRO: refine instructions by coordinate ascent
- [`MIPROv2()`](https://jameshwade.github.io/dsprrr/reference/MIPROv2.md)
  : MIPROv2: search instructions and demonstrations together
- [`GEPA()`](https://jameshwade.github.io/dsprrr/reference/GEPA.md) :
  GEPA: reflective prompt evolution
- [`SIMBA()`](https://jameshwade.github.io/dsprrr/reference/SIMBA.md) :
  SIMBA: stochastic introspective mini-batch ascent
- [`GridSearchTeleprompter()`](https://jameshwade.github.io/dsprrr/reference/GridSearchTeleprompter.md)
  : Grid search over instructions and demos
- [`BetterTogether()`](https://jameshwade.github.io/dsprrr/reference/BetterTogether.md)
  : BetterTogether: run several optimizers in sequence
- [`Teleprompter()`](https://jameshwade.github.io/dsprrr/reference/Teleprompter.md)
  : Arguments shared by all optimizers

## Grid search

Try combinations of request settings, instructions and templates.

- [`optimize_grid()`](https://jameshwade.github.io/dsprrr/reference/optimize_grid.md)
  : Grid search over module settings
- [`module_trials()`](https://jameshwade.github.io/dsprrr/reference/module_trials.md)
  : Summarize grid search trials
- [`module_metrics()`](https://jameshwade.github.io/dsprrr/reference/module_metrics.md)
  : Per-trial metrics from a grid search
- [`module_parameters()`](https://jameshwade.github.io/dsprrr/reference/module_parameters.md)
  : Build a tidymodels parameter set for a module

## Experimental optimizers

Compose optimizers, tune calibrated decision rules, distill weights, or
let an agent run experiments.

- [`BootstrapFinetune()`](https://jameshwade.github.io/dsprrr/reference/BootstrapFinetune.md)
  : BootstrapFinetune: distill teacher traces into fine-tuned model
  weights
- [`finetune_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)
  [`finetune_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)
  [`finetune_openai_backend()`](https://jameshwade.github.io/dsprrr/reference/finetune_backend.md)
  : Create a provider-neutral fine-tuning backend
- [`GRPO()`](https://jameshwade.github.io/dsprrr/reference/GRPO.md) :
  GRPO: group relative policy optimization
- [`rl_training_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)
  [`rl_jsonl_backend()`](https://jameshwade.github.io/dsprrr/reference/rl_training_backend.md)
  : Create a provider-neutral RL training backend
- [`Omni()`](https://jameshwade.github.io/dsprrr/reference/Omni.md) :
  Omni: explore with several optimizers, then continue from the best
- [`AutoResearch()`](https://jameshwade.github.io/dsprrr/reference/AutoResearch.md)
  : AutoResearch: let an agent run optimization experiments
- [`MetaHarness()`](https://jameshwade.github.io/dsprrr/reference/MetaHarness.md)
  : Meta-Harness: fresh proposer sessions over a candidate frontier
- [`ReAnchor()`](https://jameshwade.github.io/dsprrr/reference/ReAnchor.md)
  **\[experimental\]** : ReAnchor: calibrate decision outputs against a
  metric

## Inspect optimization results

See what an optimizer changed and reuse the result.

- [`optimization_result()`](https://jameshwade.github.io/dsprrr/reference/optimization_result.md)
  [`print(`*`<dsprrr_optimization_result>`*`)`](https://jameshwade.github.io/dsprrr/reference/optimization_result.md)
  : Inspect what an optimizer did
- [`optimization_summary()`](https://jameshwade.github.io/dsprrr/reference/optimization_summary.md)
  [`print(`*`<dsprrr_optimization_summary>`*`)`](https://jameshwade.github.io/dsprrr/reference/optimization_summary.md)
  : Summarize an optimization result
- [`best_params()`](https://jameshwade.github.io/dsprrr/reference/best_params.md)
  : Best parameters found by an optimizer
- [`best_demos()`](https://jameshwade.github.io/dsprrr/reference/best_demos.md)
  : Demonstrations attached to a module
- [`top_trials()`](https://jameshwade.github.io/dsprrr/reference/top_trials.md)
  : Highest-scoring optimization trials
- [`config_diff()`](https://jameshwade.github.io/dsprrr/reference/config_diff.md)
  : Compare a module's settings with baseline values
- [`apply_best_config()`](https://jameshwade.github.io/dsprrr/reference/apply_best_config.md)
  : Copy optimized settings to another module
- [`export_module_code()`](https://jameshwade.github.io/dsprrr/reference/export_module_code.md)
  : Export a program as standalone R code

## Calibrated decisions

Experimental. Yes/no and label outputs decoded locally from probability
evidence, with thresholds you can tune, plus System One decision models.

- [`decision_bool()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md)
  [`decision_score()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md)
  [`decision_choice()`](https://jameshwade.github.io/dsprrr/reference/decision_types.md)
  **\[experimental\]** : Calibrated decision outputs
- [`with_decisions()`](https://jameshwade.github.io/dsprrr/reference/with_decisions.md)
  **\[experimental\]** : Attach calibrated decision outputs to a module
- [`decision_settings()`](https://jameshwade.github.io/dsprrr/reference/decision_settings.md)
  **\[experimental\]** : Decision settings of a module
- [`decision_evidence()`](https://jameshwade.github.io/dsprrr/reference/decision_evidence.md)
  **\[experimental\]** : Probability evidence behind decision outputs
- [`system_one_module()`](https://jameshwade.github.io/dsprrr/reference/system_one_module.md)
  **\[experimental\]** : Create a System One / Decisions API module

## Models and caching

Choose the chat a call uses and control the response cache.

- [`dsp_configure()`](https://jameshwade.github.io/dsprrr/reference/dsp_configure.md)
  : Configure the default chat from a provider name

- [`get_default_chat()`](https://jameshwade.github.io/dsprrr/reference/get_default_chat.md)
  [`set_default_chat()`](https://jameshwade.github.io/dsprrr/reference/get_default_chat.md)
  [`clear_default_chat()`](https://jameshwade.github.io/dsprrr/reference/get_default_chat.md)
  : Get, set or clear the default chat

- [`with_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md)
  [`local_lm()`](https://jameshwade.github.io/dsprrr/reference/with_lm.md)
  : Use a chat for a block of code

- [`is_reasoning_model()`](https://jameshwade.github.io/dsprrr/reference/is_reasoning_model.md)
  : Test whether a model name is a reasoning model

- [`configure_cache()`](https://jameshwade.github.io/dsprrr/reference/configure_cache.md)
  : Configure the response cache

- [`prompt_cache_control()`](https://jameshwade.github.io/dsprrr/reference/prompt_cache_control.md)
  : Configure provider-side prompt caching

- [`with_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md)
  [`local_prompt_caching()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_caching.md)
  : Scope provider-side prompt caching to a block or function

- [`Adapter()`](https://jameshwade.github.io/dsprrr/reference/Adapter.md)
  : Base Adapter class for prompt formatting and output parsing

- [`ChatAdapter()`](https://jameshwade.github.io/dsprrr/reference/ChatAdapter.md)
  :

  Chat adapter with DSPy `[[ ## field ## ]]` markers and JSON fallback

- [`JSONAdapter()`](https://jameshwade.github.io/dsprrr/reference/JSONAdapter.md)
  : JSON adapter with native structured outputs and JSON-repair fallback

- [`adapter_format()`](https://jameshwade.github.io/dsprrr/reference/adapter_format.md)
  : Format a prompt using an Adapter

- [`adapter_parse()`](https://jameshwade.github.io/dsprrr/reference/adapter_parse.md)
  : Parse model output using an Adapter

- [`with_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)
  [`local_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)
  [`get_adapter()`](https://jameshwade.github.io/dsprrr/reference/with_adapter.md)
  : Scope an Adapter to a block of code or function

- [`cache_stats()`](https://jameshwade.github.io/dsprrr/reference/cache_stats.md)
  : Report response-cache statistics

- [`clear_cache()`](https://jameshwade.github.io/dsprrr/reference/clear_cache.md)
  : Clear the response cache

- [`dsprrr_sitrep()`](https://jameshwade.github.io/dsprrr/reference/dsprrr_sitrep.md)
  : Report dsprrr's configuration

## Prompts, traces and costs

Inspect what was sent to the model, what came back and what it cost.

- [`get_last_prompt()`](https://jameshwade.github.io/dsprrr/reference/get_last_prompt.md)
  : Show the most recent prompt and response
- [`inspect_history()`](https://jameshwade.github.io/dsprrr/reference/inspect_history.md)
  : List recent model calls
- [`clear_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/clear_prompt_history.md)
  : Clear the prompt history
- [`with_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md)
  [`local_prompt_history()`](https://jameshwade.github.io/dsprrr/reference/with_prompt_history.md)
  : Scope prompt history to a block of code or function
- [`lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_listener.md)
  : Create a lifecycle event listener
- [`with_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md)
  [`local_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/with_lifecycle_listener.md)
  : Scope lifecycle listeners to a block of code or function
- [`lifecycle_stream_status_listener()`](https://jameshwade.github.io/dsprrr/reference/lifecycle_stream_status_listener.md)
  : Adapt lifecycle stream events to a run_stream() status callback
- [`otel_lifecycle_listener()`](https://jameshwade.github.io/dsprrr/reference/otel_lifecycle_listener.md)
  : Create an OpenTelemetry lifecycle event listener
- [`with_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)
  [`local_otel_tracing()`](https://jameshwade.github.io/dsprrr/reference/with_otel_tracing.md)
  : Enable OpenTelemetry tracing for a block of code or function
- [`export_traces()`](https://jameshwade.github.io/dsprrr/reference/export_traces.md)
  : Export a module's traces as a tibble
- [`summarize_traces()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces.md)
  : Summarize a module's traces
- [`clear_traces()`](https://jameshwade.github.io/dsprrr/reference/clear_traces.md)
  : Clear a module's traces
- [`session_cost()`](https://jameshwade.github.io/dsprrr/reference/session_cost.md)
  : Summarize this session's token use and cost

## Save and deploy

Save programs, pin them to a board, and start a workflow project.

- [`program_artifact()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
  [`program_artifact_id()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
  [`save_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
  [`load_program()`](https://jameshwade.github.io/dsprrr/reference/program-artifact.md)
  : Save and load complete programs
- [`pin_module_config()`](https://jameshwade.github.io/dsprrr/reference/pin_module_config.md)
  : Pin a program to a pins board
- [`restore_module_config()`](https://jameshwade.github.io/dsprrr/reference/restore_module_config.md)
  : Rebuild a program from a saved artifact
- [`pin_trace()`](https://jameshwade.github.io/dsprrr/reference/pin_trace.md)
  : Pin a module's traces to a pins board
- [`pin_vitals_log()`](https://jameshwade.github.io/dsprrr/reference/pin_vitals_log.md)
  : Pin evaluation results to a pins board
- [`use_dsprrr_template()`](https://jameshwade.github.io/dsprrr/reference/use_dsprrr_template.md)
  : Copy a workflow template into a project
- [`validate_workflow()`](https://jameshwade.github.io/dsprrr/reference/validate_workflow.md)
  : Check a module and its data before a run

## vitals

Evaluate modules with the vitals package.

- [`as_vitals_solver()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_solver.md)
  : Use a dsprrr module as a vitals solver
- [`as_vitals_task()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_task.md)
  : Build a vitals Task from a module and a data set
- [`as_vitals_samples()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_samples.md)
  : Convert dsprrr traces to vitals samples
- [`as_vitals_cost()`](https://jameshwade.github.io/dsprrr/reference/as_vitals_cost.md)
  : Report dsprrr costs in the vitals format
- [`as_dsprrr_traces()`](https://jameshwade.github.io/dsprrr/reference/as_dsprrr_traces.md)
  : Convert vitals samples to dsprrr traces
- [`summarize_traces_df()`](https://jameshwade.github.io/dsprrr/reference/summarize_traces_df.md)
  : Summarize a traces data frame
- [`as_dsprrr_metric()`](https://jameshwade.github.io/dsprrr/reference/as_dsprrr_metric.md)
  : Use a vitals scorer as a dsprrr metric

## Tools and retrieval

Expose modules as ellmer tools, compute embeddings, and search document
stores.

- [`as_ellmer_tool()`](https://jameshwade.github.io/dsprrr/reference/as_ellmer_tool.md)
  : Turn a module into an ellmer tool
- [`Embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md)
  [`embedder()`](https://jameshwade.github.io/dsprrr/reference/embedder.md)
  : Unified text embedding abstraction
- [`embed()`](https://jameshwade.github.io/dsprrr/reference/embed.md) :
  Compute text embeddings using an Embedder or vectorizer function
- [`as_vectorizer()`](https://jameshwade.github.io/dsprrr/reference/as_vectorizer.md)
  : Convert an Embedder to a plain vectorizer function
- [`ragnar_tool()`](https://jameshwade.github.io/dsprrr/reference/ragnar_tool.md)
  : Search a ragnar store from a tool-using module
- [`create_search_tool()`](https://jameshwade.github.io/dsprrr/reference/create_search_tool.md)
  : Build a search tool from a set of documents

## tidymodels

A parsnip model specification and dials parameters.

- [`llm_predict()`](https://jameshwade.github.io/dsprrr/reference/llm_predict.md)
  : LLM model specification for parsnip
- [`register_dsprrr_engine()`](https://jameshwade.github.io/dsprrr/reference/register_dsprrr_engine.md)
  : Register the dsprrr engine with parsnip
- [`temperature()`](https://jameshwade.github.io/dsprrr/reference/temperature.md)
  : Temperature parameter for dials
- [`top_p()`](https://jameshwade.github.io/dsprrr/reference/top_p.md) :
  Top-p parameter for dials
- [`reasoning_effort()`](https://jameshwade.github.io/dsprrr/reference/reasoning_effort.md)
  : Reasoning effort parameter for dials

## Build your own optimizer

Lower-level pieces the built-in optimizers are made from.

- [`optimizer_control()`](https://jameshwade.github.io/dsprrr/reference/optimizer_control.md)
  : Budgets and settings for an optimizer run
- [`eval_program()`](https://jameshwade.github.io/dsprrr/reference/eval_program.md)
  : Evaluate a program with per-example detail
- [`sample_dataset()`](https://jameshwade.github.io/dsprrr/reference/sample_dataset.md)
  : Sample rows reproducibly
- [`split_dataset()`](https://jameshwade.github.io/dsprrr/reference/split_dataset.md)
  : Split data into training and validation sets
- [`TrialLog`](https://jameshwade.github.io/dsprrr/reference/TrialLog.md)
  : Record optimization trials in memory or on disk
- [`create_trial()`](https://jameshwade.github.io/dsprrr/reference/create_trial.md)
  : Create an optimization trial record
- [`complete_trial()`](https://jameshwade.github.io/dsprrr/reference/complete_trial.md)
  : Record evaluation results on a trial
- [`write_trials_jsonl()`](https://jameshwade.github.io/dsprrr/reference/write_trials_jsonl.md)
  : Write trial records to a JSON Lines file
- [`read_trials_jsonl()`](https://jameshwade.github.io/dsprrr/reference/read_trials_jsonl.md)
  : Read trial records from a JSON Lines file
- [`load_trial_log()`](https://jameshwade.github.io/dsprrr/reference/load_trial_log.md)
  : Load a saved trial log
