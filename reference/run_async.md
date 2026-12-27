# Run a module asynchronously

`run_async()` starts one call of a module and returns a promise instead
of waiting for the result, so a Shiny app or other event loop stays
responsive and several calls can be in flight at once. Handle the result
with the promises package, for example
[`promises::then()`](https://rstudio.github.io/promises/reference/then.html).

## Usage

``` r
run_async(
  module,
  ...,
  .llm = NULL,
  .return_format = c("simple", "structured"),
  .trace_context = list(),
  .history = NULL,
  .control = NULL,
  .cache = NULL
)
```

## Arguments

- module:

  A prediction module from
  [`module()`](https://jameshwade.github.io/dsprrr/reference/module.md)
  or
  [`chain_of_thought()`](https://jameshwade.github.io/dsprrr/reference/chain_of_thought.md),
  or a
  [`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md),
  [`code_act()`](https://jameshwade.github.io/dsprrr/reference/code_act.md)
  or
  [`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md)
  module configured with `interpreter_factory`.

- ...:

  Inputs named after the signature's input fields (single values).

- .llm:

  An ellmer Chat; see
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md) for
  how it is chosen when omitted. Give concurrent calls separate chats,
  for example with `llm$clone()`.

- .return_format:

  Either `"simple"` (the default), which resolves to the output value,
  or `"structured"`, which resolves to a `dsprrr_result` with `output`,
  `chat`, and `metadata` fields.

- .trace_context:

  A named, JSON-compatible list, as in
  [`run()`](https://jameshwade.github.io/dsprrr/reference/run.md). The
  promise carries it in its `dsprrr_trace_context` attribute. Direct
  Predict calls also record it in the module's traces.

- .history:

  Optional portable
  [`conversation_history()`](https://jameshwade.github.io/dsprrr/reference/conversation_history.md)
  for explicit scalar root
  [`react()`](https://jameshwade.github.io/dsprrr/reference/react.md)
  continuation. Other modules reject explicit `.history` in async
  execution.

- .control:

  An optional
  [`react_async_control()`](https://jameshwade.github.io/dsprrr/reference/react_async_control.md)
  for progress reporting, tool execution concurrency (`"sequential"` or
  `"concurrent"`), and cooperative or hard cancellation. Supported only
  for
  [`react()`](https://jameshwade.github.io/dsprrr/reference/react.md)
  modules.

- .cache:

  For prediction modules, `NULL` follows
  [`configure_cache()`](https://jameshwade.github.io/dsprrr/reference/configure_cache.md),
  `FALSE` skips caching and `TRUE` uses the cache when globally enabled.
  ReAct and interpreter workflows bypass this response cache.

## Value

A promise that resolves to the module's output, matching
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md)'s
default result, or to a `dsprrr_result` when
`.return_format = "structured"`. Provider, decoding, and completion
failures reject the promise.

## Details

Prediction modules share the response cache with
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md). A hit
replays the Chat turns and resolves the promise without a provider
request. Each invocation records one trace, including its cache status
(`"hit"`, `"miss"` or `"bypass"`). Cache hits report zero
`provider_calls` in the trace and structured result. Only successful
calls populate the cache. Structured results include canonical usage,
decisions, and any provider-supplied native reasoning blocks recorded
for the current call; unavailable usage remains `NA` and absent native
reasoning remains `NULL`. ReAct failures and cancellations preserve the
partial native Chat history, observed tool results, and
requested-versus-result status in the trace. That partial history is not
a portable continuation or an instruction to replay tools.
Factory-backed
[`rlm_module()`](https://jameshwade.github.io/dsprrr/reference/rlm_module.md)
runs execute through a native promise-based async iteration loop and
async fallback extraction path supporting both
`.return_format = "simple"` and `.return_format = "structured"` with
trace and metadata parity matching synchronous
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md). Other
factory-backed code-running modules
([`program_of_thought()`](https://jameshwade.github.io/dsprrr/reference/program_of_thought.md),
[`code_act()`](https://jameshwade.github.io/dsprrr/reference/code_act.md))
keep their simple worker result behavior and reject structured results.
Modules bound to a caller-owned `runner` are rejected, because one
runner cannot serve concurrent calls. Other specialized modules, such as
pipelines, are rejected; use
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md).

Each direct provider call reserves its resolved Chat until the promise
settles. A concurrent call using that same Chat is rejected before
provider work; use separate Chats for overlapping calls.

ReAct modules use ellmer's async tool loop (`tool_mode = "sequential"`
by default, or `"concurrent"` via
[`react_async_control()`](https://jameshwade.github.io/dsprrr/reference/react_async_control.md))
and await their structured follow-up when configured. They support
explicit `.history` continuation (returning updated
`metadata$conversation_history`), progress reporting, cooperative
cancellation via `$cancel()`, and immediate hard abort via `$abort()` or
`abort_mode = "hard"`.

## See also

Other execution:
[`concurrency_control()`](https://jameshwade.github.io/dsprrr/reference/concurrency_control.md),
[`evaluate()`](https://jameshwade.github.io/dsprrr/reference/evaluate.md),
[`predict.Module()`](https://jameshwade.github.io/dsprrr/reference/predict.Module.md),
[`run()`](https://jameshwade.github.io/dsprrr/reference/run.md),
[`run_dataset()`](https://jameshwade.github.io/dsprrr/reference/run_dataset.md),
[`run_stream()`](https://jameshwade.github.io/dsprrr/reference/run_stream.md),
[`stream_async()`](https://jameshwade.github.io/dsprrr/reference/stream_async.md),
[`stream_listener()`](https://jameshwade.github.io/dsprrr/reference/stream_listener.md)

## Examples

``` r
summarize <- module(signature("text -> summary"))
summarize
#> 
#> ── PredictModule ──
#> 
#> ── Signature 
#> 
#> ── Signature ──
#> 
#> ── Inputs 
#> • text: "string" - Input: text
#> 
#> ── Output 
#> Type: "object(summary: string)"
#> 
#> ── Instructions 
#> Given the fields `text`, produce the fields `summary`.

# \donttest{
if (nzchar(Sys.getenv("OPENAI_API_KEY")) && rlang::is_installed("promises")) {
  llm <- ellmer::chat_openai(model = "gpt-6-luna")

  first <- run_async(summarize, text = "First article ...", .llm = llm$clone())
  second <- run_async(summarize, text = "Second article ...", .llm = llm$clone())

  promises::promise_all(first, second) |>
    promises::then(function(results) {
      vapply(results, function(r) r$summary, character(1))
    })
}
# }
```
