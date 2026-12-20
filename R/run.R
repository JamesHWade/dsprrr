#' Run a module on named inputs
#'
#' @description
#' `run()` calls a module with inputs named after its signature's input fields
#' and returns the outputs. Give a vector instead of a single value to run a
#' batch: each element is one call, and length-1 inputs are recycled.
#'
#' @param module A module, such as one created with [module()],
#'   [chain_of_thought()], [react()], [module_fn()] or [pipeline()].
#' @param ... Inputs named after the signature's input fields, followed by any
#'   of the runtime arguments described below. RLM modules ([rlm_module()])
#'   treat every value as one context object whatever its length; use
#'   [run_dataset()] to run them several times.
#' @param .history A `dsprrr_history` from [conversation_history()] or
#'   [load_history()]. With `NULL` (the default), `run()` uses the Chat's
#'   current turns unchanged. A
#'   non-`NULL` history is supported for scalar root [react()] and
#'   [rlm_module()] calls and requires `.return_format = "structured"`; the
#'   result carries the new history in `metadata$conversation_history`.
#'   ReAct and RLM histories cannot be mixed. RLM history requires an
#'   `interpreter_factory` and retains bounded textual evidence, not interpreter
#'   variables. Dataset, asynchronous and streaming entrypoints reject history.
#'
#' @section Runtime arguments:
#' These arguments start with a dot so they cannot clash with input names.
#' Any other dot-prefixed name is an error.
#' \describe{
#'   \item{`.llm`}{An ellmer Chat to use for this call. It takes precedence
#'     over the chat stored on the module, a chat set with [with_lm()] or
#'     [local_lm()], and the default chat; see [get_default_chat()] for the
#'     full order. An agent that follows ellmer's Chat protocol, such as a
#'     deputy `Agent`, also works; see `vignette("models-and-providers")`.}
#'   \item{`.cache`}{`NULL` (the default) follows [configure_cache()].
#'     `FALSE` skips the response cache for this call. `TRUE` uses it when
#'     caching is enabled globally and has no effect otherwise.}
#'   \item{`.concurrency`}{A policy from [concurrency_control()] for batch
#'     inputs. The default runs rows one after another.}
#'   \item{`.return_format`}{`"simple"` (the default) returns the outputs;
#'     `"structured"` also returns the Chat and call metadata (see Value).}
#'   \item{`.show_prompt`}{If `TRUE`, print a preview before the call: the
#'     instructions (first 200 characters), the input field names, the output
#'     type and the number of demos. It does not show the filled-in prompt;
#'     use [get_last_prompt()] after the call for that.}
#'   \item{`.trace_context`}{A named, JSON-compatible list copied into the
#'     call metadata and traces, for example `list(request_id = "abc")`. It is
#'     never sent to the model and is not part of cache keys. Credential-like
#'     field names and runtime objects are rejected.}
#'   \item{`.progress`}{Show a progress bar for batch inputs. Default
#'     `TRUE`.}
#'   \item{`.verbose`}{If `TRUE`, print the rendered input section of each
#'     prompt. Default `FALSE`.}
#' }
#'
#' @details
#' ellmer retries failed requests (see `options(ellmer_max_tries = )`). A
#' failure that remains raises an error for a single input. In a batch, a
#' failed row becomes `NA` with a warning, and with
#' `.return_format = "structured"` its message is in `metadata$error`.
#'
#' Batches must have inputs of one common length, or length 1. If every input
#' has length zero, `run()` returns an empty list without calling the model.
#' Modules with their own execution loop, such as [react()], accept single
#' inputs only; use [run_dataset()] for them when no conversation history is
#' supplied. Explicit history is supported only for scalar root ReAct and RLM
#' calls with `.return_format = "structured"`.
#'
#' An input can also be an ellmer content object, such as
#' `ellmer::content_image_file("receipt.png")`; prediction modules send it to
#' the model along with the text of the prompt.
#'
#' Each call records a trace on the module (see [export_traces()]).
#' Prediction modules also add every model call to the session's prompt
#' history (see [inspect_history()]).
#'
#' @return With `.return_format = "simple"`, the outputs as a named list with
#'   one element per output field, for example `list(answer = "4")`. A
#'   signature whose output type is a bare ellmer type (such as
#'   `ellmer::type_enum()`) returns the bare value instead. A batch returns a
#'   list with one such result per input element.
#'
#'   With `.return_format = "structured"`, a list of class `dsprrr_result`
#'   with elements `output` (as above), `chat` (the ellmer Chat used) and
#'   `metadata` (model, prompt, token counts, cost, latency, cache status and
#'   error). When explicit history is supplied, the updated history is stored
#'   in `metadata$conversation_history`. A batch returns a list of these
#'   with class `dsprrr_batch_result`. Use [get_output()], [get_metadata()],
#'   [get_history()] or [get_cost()] to read them. Native ellmer batches
#'   measure a group of concurrent requests (a wave) together. Read the
#'   elapsed milliseconds for each wave with [get_batch_metadata()]. The
#'   `latency_ms` for an individual row is `NA` without a row measurement.
#' @export
#' @family execution
#' @examples
#' # A function-backed module runs without a model
#' shout <- module_fn("text -> reply", function(text) toupper(text))
#' run(shout, text = "hello")
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   llm <- ellmer::chat_openai(model = "gpt-6-luna")
#'   classify <- module(
#'     signature("text -> sentiment: enum('positive', 'negative', 'neutral')")
#'   )
#'
#'   # One input returns a named list
#'   result <- run(classify, text = "I love this!", .llm = llm)
#'   result$sentiment
#'
#'   # A vector runs a batch: one result per element
#'   run(classify, text = c("I love this!", "This is bad"), .llm = llm)
#'
#'   # Structured results carry the Chat and call metadata
#'   res <- run(
#'     classify,
#'     text = "Great!",
#'     .llm = llm,
#'     .return_format = "structured"
#'   )
#'   res$metadata$cost
#'
#'   # Explicit ReAct history is returned for a later scalar continuation
#'   agent <- react("question -> answer")
#'   first <- run(
#'     agent,
#'     question = "What is 2 + 2?",
#'     .llm = llm,
#'     .history = conversation_history(),
#'     .return_format = "structured"
#'   )
#'   next_history <- get_history(first)
#'
#'   # Skip the response cache for one call
#'   run(classify, text = "Great!", .llm = llm, .cache = FALSE)
#' }
#' }
run <- function(module, ..., .history = NULL) {
  if (!is.null(.history)) {
    assert_explicit_history_module(module, .history, entrypoint = "run()")
  }
  UseMethod("run")
}

#' Validate the `.cache` argument
#'
#' Shared by [run()] methods so every module type rejects malformed `.cache`
#' values the same way.
#' @noRd
validate_cache_arg <- function(.cache, call = rlang::caller_env()) {
  if (!is.null(.cache)) {
    if (!rlang::is_bool(.cache)) {
      cache_value <- .cache
      cli::cli_abort(
        c(
          "{.arg .cache} must be {.code TRUE}, {.code FALSE}, or {.code NULL}",
          "x" = "You provided: {.cls {class(cache_value)}} with value {.val {cache_value}}",
          "i" = "{.code TRUE} attempts to use cache (if available)",
          "i" = "{.code FALSE} bypasses cache for this call",
          "i" = "{.code NULL} uses global cache configuration (default)"
        ),
        call = call
      )
    }
  }
  invisible(.cache)
}

#' Validate and classify vectorized module inputs
#'
#' Scalar values may be recycled across a positive-size batch. Zero-length
#' values are compatible only with other zero-length values: recycling a scalar
#' into an empty batch would hide a likely data-shape bug and used to trigger a
#' provider call for a dataset with no rows.
#' @noRd
batch_input_contract <- function(inputs) {
  input_lengths <- vapply(inputs, batch_input_length, integer(1))
  if (length(input_lengths) == 0L) {
    return(list(kind = "scalar", size = 1L, lengths = input_lengths))
  }

  if (any(input_lengths == 0L)) {
    if (all(input_lengths == 0L)) {
      return(list(kind = "empty", size = 0L, lengths = input_lengths))
    }

    cli::cli_abort(
      c(
        "Zero-length inputs cannot be mixed with non-empty inputs",
        "x" = "Got lengths: {.val {input_lengths}}",
        "i" = "Use zero-length values for every input in an empty batch."
      ),
      class = "dsprrr_batch_length_error",
      input_lengths = input_lengths
    )
  }

  max_length <- max(input_lengths)
  invalid <- input_lengths != 1L & input_lengths != max_length
  if (any(invalid)) {
    cli::cli_abort(
      c(
        "All batch inputs must have the same length or length 1",
        "x" = "Got lengths: {.val {input_lengths}}",
        "i" = "Use length 1 only for values that should be recycled."
      ),
      class = "dsprrr_batch_length_error",
      input_lengths = input_lengths
    )
  }

  list(
    kind = if (max_length > 1L) "batch" else "scalar",
    size = as.integer(max_length),
    lengths = input_lengths
  )
}

#' Classify module inputs without confusing schema collections with batches
#'
#' Flex owns exact recursive validation for its scalar array and object fields.
#' RLM stages each supplied value as one REPL variable, regardless of its R
#' length. Those lengths therefore describe scalar module inputs, not dataset
#' rows. Explicit Flex and RLM batch execution goes through [run_dataset()].
#' @noRd
module_input_contract <- function(module, inputs) {
  if (inherits(module, c("FlexModule", "RLMModule"))) {
    return(list(
      kind = "scalar",
      size = 1L,
      lengths = vapply(inputs, batch_input_length, integer(1))
    ))
  }

  batch_input_contract(module_batch_inputs(module, inputs))
}

#' Identify fields that carry one value even when the value is a collection
#' @noRd
module_collection_fields <- function(module) {
  if (inherits(module, c("FlexModule", "RLMModule"))) {
    return(get_signature_input_names(module$signature))
  }
  if (inherits(module, "KNNFewShotModule")) {
    return(knn_structured_fields(module$signature))
  }
  if (inherits(module, "ParallelModule")) {
    fields <- lapply(module$modules, module_collection_fields)
    return(unique(unlist(fields, use.names = FALSE)))
  }
  character()
}

#' Keep collection fields intact for both sizing and row recycling
#' @noRd
module_batch_inputs <- function(module, inputs) {
  fields <- intersect(module_collection_fields(module), names(inputs))
  if (length(fields) > 0L) {
    inputs[fields] <- lapply(inputs[fields], list)
  }
  ensemble_batch_inputs(module, inputs)
}

#' Recycle module inputs using module-specific scalar object semantics
#' @noRd
module_batch_recycle_input <- function(module, value, size) {
  if (inherits(module, "RLMModule") && is.data.frame(value)) {
    return(rep(list(value), size))
  }
  batch_recycle_input(value, size)
}

#' Treat opaque runtime values as scalar batch inputs
#' @noRd
batch_input_is_identity_scalar <- function(value) {
  inherits(value, "S7_object") ||
    is.environment(value) ||
    is.function(value) ||
    isS4(value) ||
    is.language(value) ||
    typeof(value) %in% c("externalptr", "weakref")
}

#' Measure one batch input without dispatching through an unsafe length method
#' @noRd
batch_input_length <- function(value) {
  if (batch_input_is_identity_scalar(value)) {
    return(1L)
  }
  as.integer(length(value))
}

#' Recycle one scalar input while preserving opaque object identity
#' @noRd
batch_recycle_input <- function(value, size) {
  if (batch_input_length(value) != 1L) {
    return(value)
  }
  if (batch_input_is_identity_scalar(value)) {
    return(rep(list(value), size))
  }

  replicated <- tryCatch(rep(value, size), error = function(error) error)
  if (inherits(replicated, "condition")) {
    return(rep(list(value), size))
  }
  replicated
}

#' Construct an empty batch result without touching runtime state
#' @noRd
empty_batch_result <- function(.return_format) {
  result <- list()
  if (identical(.return_format, "structured")) {
    class(result) <- c("dsprrr_batch_result", "list")
  }
  result
}

#' @export
run.Module <- function(
  module,
  ...,
  .llm = NULL,
  .verbose = FALSE,
  .concurrency = NULL,
  .progress = TRUE,
  .return_format = c("simple", "structured"),
  .show_prompt = FALSE,
  .cache = NULL,
  .trace_context = list(),
  .history = NULL
) {
  assert_explicit_history_module(module, .history, entrypoint = "run()")
  .return_format <- rlang::arg_match(.return_format)
  if (!is.null(.history)) {
    assert_explicit_history_structured(.history, .return_format)
  }
  if (!is.null(.llm)) {
    assert_ellmer_chat(.llm, arg = ".llm")
  } else {
    assert_ellmer_chat(module$chat, arg = "module$chat", allow_null = TRUE)
  }
  invocation_trace_fields <- local_trace_context(
    module,
    .trace_context,
    supplied = !missing(.trace_context)
  )

  concurrency <- resolve_concurrency_control(.concurrency)
  validate_cache_arg(.cache)

  inputs <- list(...)
  input_contract <- module_input_contract(module, inputs)
  assert_explicit_history_scalar(.history, input_contract, "run()")
  if (identical(input_contract$kind, "batch")) {
    assert_native_reasoning_batch_supported(module)
  }
  concurrency_runtime <- NULL
  if (identical(input_contract$kind, "batch")) {
    # This branch dispatches interpreter workflows directly to the isolated
    # row scheduler instead of delegating through `Module$run()`. Preserve the
    # same signature boundary that the R6 entry point enforces before any
    # factory, provider, or worker work begins.
    if (interpreter_workflow_module(module)) {
      validate_signature_inputs(
        module$signature,
        inputs,
        missing = "error",
        extra = "warn",
        type = "warn",
        context = "inputs"
      )
    }
    runtime_chat <- .llm %||% module$chat %||% get_default_chat(create = FALSE)
    concurrency_runtime <- normalize_concurrency_runtime(
      concurrency,
      .llm = .llm,
      .chat = runtime_chat
    )
    if (interpreter_workflow_module(module)) {
      assert_factory_interpreter_async_supported(module, "run")
      concurrency_runtime <- normalize_factory_interpreter_batch_runtime(
        concurrency_runtime,
        explicit_llm = !is.null(.llm)
      )
    } else if (
      !identical(concurrency_runtime$effective_backend, "sequential")
    ) {
      cli::cli_abort(
        c(
          "Concurrent batch execution is not supported for this module",
          "x" = "{.cls {class(module)[1]}} does not implement the isolated Predict row contract.",
          "i" = "Use sequential execution or run scalar inputs."
        ),
        class = c(
          "dsprrr_batch_unsupported_module",
          "dsprrr_concurrency_unsupported_error"
        ),
        module_class = class(module)[1]
      )
    }
  }

  # Show prompt preview if requested
  if (.show_prompt) {
    show_prompt_preview(module)
  }

  if (identical(input_contract$kind, "batch")) {
    if (interpreter_workflow_module(module)) {
      inputs <- lapply(
        inputs,
        function(value) {
          module_batch_recycle_input(module, value, input_contract$size)
        }
      )
      return(trace_context_annotate_result(
        run_factory_interpreter_batch(
          module = module,
          inputs = inputs,
          n = input_contract$size,
          .llm = .llm,
          .progress = .progress,
          .return_format = .return_format,
          .concurrency = concurrency_runtime,
          .cache = .cache
        ),
        fields = invocation_trace_fields
      ))
    }
    unsupported_control <- is.finite(concurrency$max_errors) ||
      !isTRUE(concurrency$cancel)
    if (unsupported_control) {
      cli::cli_abort(
        c(
          "Generic Module row execution cannot enforce this concurrency control",
          "x" = "Finite error budgets and non-default cancellation are unsupported.",
          "i" = "Use the default sequential control or a Predict module with an isolated batch adapter."
        ),
        class = c(
          "dsprrr_batch_unsupported_module",
          "dsprrr_concurrency_unsupported_error"
        ),
        module_class = class(module)[1]
      )
    }
    inputs <- lapply(
      module_batch_inputs(module, inputs),
      function(value) {
        module_batch_recycle_input(module, value, input_contract$size)
      }
    )
    results <- run_scalar_dataset_rows(
      module = module,
      input_args = inputs,
      n = input_contract$size,
      .runtime_chat = runtime_chat,
      .verbose = .verbose,
      .progress = .progress,
      .return_format = .return_format,
      .concurrency = concurrency,
      .concurrency_runtime = concurrency_runtime,
      dots = list(.cache = .cache)
    )
    if (identical(.return_format, "structured")) {
      class(results) <- c("dsprrr_batch_result", "list")
    }
    return(trace_context_annotate_result(
      results,
      fields = invocation_trace_fields
    ))
  }

  # Delegate to the module's run method
  execution_args <- list(
    .llm = .llm,
    .verbose = .verbose,
    .progress = .progress,
    .return_format = .return_format,
    .cache = .cache
  )
  if (!is.null(concurrency_runtime)) {
    execution_args$.concurrency_runtime <- concurrency_runtime
  } else {
    execution_args$.concurrency <- concurrency
  }
  if (!is.null(.history)) {
    execution_args$.history <- .history
  }
  trace_context_annotate_result(
    do.call(module$run, c(inputs, execution_args)),
    fields = invocation_trace_fields
  )
}

#' @export
run.PredictModule <- function(
  module,
  ...,
  .llm = NULL,
  .verbose = FALSE,
  .concurrency = NULL,
  .progress = TRUE,
  .return_format = c("simple", "structured"),
  .show_prompt = FALSE,
  .cache = NULL,
  .trace_context = list(),
  .history = NULL
) {
  assert_explicit_history_module(module, .history, entrypoint = "run()")
  .return_format <- rlang::arg_match(.return_format)
  assert_explicit_history_structured(.history, .return_format)
  invocation_trace_fields <- local_trace_context(
    module,
    .trace_context,
    supplied = !missing(.trace_context)
  )

  concurrency <- resolve_concurrency_control(.concurrency)

  # Validate .cache parameter
  validate_cache_arg(.cache)

  # Show prompt preview if requested
  if (.show_prompt) {
    show_prompt_preview(module)
  }

  # Capture input arguments
  inputs <- list(...)

  # Validate return format
  .return_format <- match.arg(.return_format, c("simple", "structured"))

  # Validate inputs against signature
  validate_signature_inputs(
    module$signature,
    inputs,
    missing = if (inherits(module, "FlexModule")) "ignore" else "error",
    extra = if (inherits(module, "FlexModule")) "error" else "warn",
    type = if (inherits(module, "FlexModule")) "error" else "warn",
    context = "inputs",
    supplied = module$supplied_inputs()
  )

  input_contract <- module_input_contract(module, inputs)
  assert_explicit_history_scalar(.history, input_contract, "run()")

  trace_cursor <- evaluation_trace_cursor(module)

  execute_predict_run <- function() {
    if (identical(input_contract$kind, "batch")) {
      assert_native_reasoning_batch_supported(module)
    }

    if (identical(input_contract$kind, "empty")) {
      return(empty_batch_result(.return_format))
    }

    if (identical(input_contract$kind, "batch")) {
      if (!identical(class(module)[1], "PredictModule")) {
        cli::cli_abort(
          c(
            "Batch execution is not yet supported for specialized Predict modules",
            "x" = "{.cls {class(module)[1]}} overrides the row execution contract.",
            "i" = "Run scalar inputs so the module's specialized {.fn forward} method is preserved."
          ),
          class = "dsprrr_batch_unsupported_module",
          module_class = class(module)[1]
        )
      }

      runtime_chat <- .llm %||%
        module$chat %||%
        get_default_chat(create = FALSE)
      concurrency <- normalize_concurrency_runtime(
        concurrency,
        .llm = .llm,
        .chat = runtime_chat
      )

      # Expand scalar inputs to match batch size
      inputs <- lapply(inputs, batch_recycle_input, size = input_contract$size)

      # Process batch
      return(trace_context_annotate_result(
        run_batch(
          module,
          inputs,
          input_contract$size,
          .llm,
          .verbose,
          .progress,
          .return_format,
          .cache,
          concurrency
        ),
        fields = invocation_trace_fields
      ))
    }

    if (!identical(class(module)[1], "PredictModule")) {
      return(trace_context_annotate_result(
        run_predict_forward(
          module = module,
          inputs = inputs,
          .llm = .llm,
          .verbose = .verbose,
          .return_format = .return_format,
          .cache = .cache,
          .history = .history
        ),
        fields = invocation_trace_fields
      ))
    }

    trace_context_annotate_result(
      run_predict_scalar(
        module = module,
        inputs = inputs,
        .llm = .llm,
        .verbose = .verbose,
        .return_format = .return_format,
        .cache = .cache
      ),
      fields = invocation_trace_fields
    )
  }

  lifecycle_with_span(
    component_kind = "module",
    component_name = class(module)[1L],
    expr = execute_predict_run(),
    attributes = list(
      module_class = class(module)[1L],
      return_format = .return_format,
      input_kind = input_contract$kind
    ),
    payload = list(inputs = inputs),
    module = module,
    on_end = function(value) {
      usage <- lifecycle_module_run_usage(
        value,
        module,
        trace_cursor,
        chat = .llm %||% module$chat
      )
      list(
        usage = usage,
        payload = list(
          output = if (inherits(value, "dsprrr_result")) {
            value$output
          } else {
            value
          }
        )
      )
    }
  )
}

#' Normalize module runtime configuration
#' @noRd
normalize_module_config <- function(config) {
  if (is.null(config)) {
    config <- list()
  }

  if (!is.list(config)) {
    cli::cli_abort("{.arg config} must be a list")
  }

  invalid_chat_fields <- intersect(
    names(config),
    c("provider", "model", "api_args", "base_url", "credentials")
  )
  if (length(invalid_chat_fields) > 0L) {
    cli::cli_abort(
      c(
        "Chat configuration does not belong in {.arg config}",
        "i" = "Invalid fields: {.field {invalid_chat_fields}}",
        "i" = "Attach an ellmer Chat with {.arg chat} or configure the default Chat."
      ),
      class = "dsprrr_module_config_error"
    )
  }

  params <- config$params %||% list()
  for (name in runtime_param_names()) {
    if (is.null(params[[name]]) && !is.null(config[[name]])) {
      params[[name]] <- config[[name]]
    }
  }

  if (length(params) > 0) {
    config$params <- params
  }

  config
}

#' Runtime parameter names forwarded through ellmer
#' @noRd
runtime_param_names <- function() {
  c(
    "temperature",
    "top_p",
    "reasoning_effort",
    "frequency_penalty",
    "presence_penalty",
    "max_tokens",
    "max_output_tokens",
    "service_tier"
  )
}

#' Infer the logical module kind
#' @noRd
module_kind <- function(module) {
  module$config$.module_kind %||%
    switch(
      class(module)[1],
      "ReactModule" = "react",
      "MultiChainComparisonModule" = "multichain",
      "PredictModule" = "predict",
      # Fall back to the actual class name rather than silently claiming
      # "predict" -- otherwise unsupported module types (pipelines, ensembles,
      # RAG, ...) pass the persistence allow-list and serialize as a bare
      # PredictModule, losing all of their structure.
      class(module)[1]
    )
}

#' Resolve the Chat to use for module execution
#' @noRd
resolve_module_llm <- function(
  module,
  .llm = NULL,
  create = TRUE,
  extra_params = NULL
) {
  llm_arg <- if (!is.null(.llm)) {
    ".llm"
  } else if (!is.null(module$chat)) {
    "module$chat"
  } else {
    "default Chat"
  }
  llm <- .llm %||% module$chat %||% get_default_chat(create = FALSE)

  if (is.null(llm)) {
    if (!create) {
      return(NULL)
    }

    llm <- get_default_chat(create = TRUE)
  }
  llm <- assert_ellmer_chat(llm, arg = llm_arg)

  params <- module_runtime_params(module, extra_params = extra_params)
  if (length(params) == 0) {
    assert_async_chat_available(llm)
    return(llm)
  }

  resolved <- apply_chat_params(llm, params)
  assert_async_chat_available(resolved)
  resolved
}

#' Collect runtime params from module config
#' @noRd
module_runtime_params <- function(module, extra_params = NULL) {
  config <- normalize_module_config(module$config %||% list())
  params <- config$params %||% list()

  if (!is.null(extra_params) && length(extra_params) > 0) {
    for (name in names(extra_params)) {
      params[[name]] <- extra_params[[name]]
    }
  }

  params[!vapply(params, is.null, logical(1))]
}

#' Clone a Chat and apply runtime params to its provider
#' @noRd
apply_chat_params <- function(chat, params) {
  if (is.null(chat)) {
    return(chat)
  }
  chat <- assert_ellmer_chat(chat, arg = "chat")
  if (length(params) == 0) {
    return(chat)
  }

  cloned <- clone_ellmer_chat(chat, arg = "chat", reset_turns = FALSE)

  ellmer_chat_set_runtime_params(cloned, params)

  cloned
}

#' Determine if a value is an ellmer content object
#' @noRd
is_content_input <- function(x) {
  inherits(x, "ellmer::Content") ||
    any(grepl("(^|::)Content", class(x)))
}

#' Build a canonical request payload from an already-rendered prompt
#' @noRd
build_prompt_request <- function(prompt, instructions = "", inputs = list()) {
  prompt <- as.character(prompt %||% "")
  if (length(prompt) != 1L || is.na(prompt)) {
    prompt <- ""
  }
  instructions <- as.character(instructions %||% "")
  if (length(instructions) != 1L || is.na(instructions)) {
    instructions <- ""
  }
  full_prompt <- if (nzchar(instructions) && nzchar(prompt)) {
    paste(instructions, prompt, sep = "\n\n")
  } else if (nzchar(instructions)) {
    instructions
  } else {
    prompt
  }

  content_inputs <- unname(Filter(is_content_input, inputs))
  payload <- if (length(content_inputs) > 0L) {
    c(list(ellmer::ContentText(full_prompt)), content_inputs)
  } else {
    full_prompt
  }

  list(
    prompt = prompt,
    instructions = instructions,
    full_prompt = full_prompt,
    payload = payload,
    is_multimodal = length(content_inputs) > 0L
  )
}

#' Build the canonical request payload for a module execution
#' @noRd
build_module_request <- function(module, inputs) {
  build_prompt_request(
    prompt = build_prompt(module, inputs),
    instructions = module$signature@instructions %||% "",
    inputs = inputs
  )
}

#' Extract turn, token, cost, duration, and provider-call metadata after a call
#' @noRd
extract_call_usage_metadata <- function(
  llm,
  turns_before = NULL,
  cache_status = "unknown"
) {
  assistant_turn <- tryCatch(
    llm$last_turn(role = "assistant"),
    error = function(e) NULL
  )
  user_turn <- tryCatch(
    llm$last_turn(role = "user"),
    error = function(e) NULL
  )
  turn_delta <- verified_chat_turn_delta(llm, turns_before)
  turns <- turn_delta %||% list(user_turn, assistant_turn)

  verified_usage <- chat_usage_metadata(llm, turns_before)
  token_info <- if (!is.na(verified_usage$provider_calls)) {
    verified_usage[c(
      "input_tokens",
      "output_tokens",
      "cached_input_tokens",
      "total_tokens"
    )]
  } else if (!is.null(assistant_turn) && !is.null(assistant_turn@tokens)) {
    tokens <- assistant_turn@tokens
    input_tokens <- tokens[1]
    output_tokens <- tokens[2]
    list(
      input_tokens = input_tokens,
      output_tokens = output_tokens,
      cached_input_tokens = tokens[3],
      total_tokens = if (anyNA(c(input_tokens, output_tokens))) {
        NA_integer_
      } else {
        as.integer(input_tokens + output_tokens)
      }
    )
  } else {
    list(
      input_tokens = NA_integer_,
      output_tokens = NA_integer_,
      cached_input_tokens = NA_integer_,
      total_tokens = NA_integer_
    )
  }

  cost <- if (!is.na(verified_usage$provider_calls)) {
    verified_usage$cost
  } else if (!is.null(assistant_turn)) {
    assistant_turn@cost
  } else {
    NA_real_
  }
  duration_s <- if (!is.na(verified_usage$provider_calls)) {
    verified_usage$duration_s
  } else if (!is.null(assistant_turn)) {
    assistant_turn@duration
  } else {
    NA_real_
  }

  provider_calls <- if (identical(cache_status, "hit")) {
    0L
  } else if (!is.na(verified_usage$provider_calls)) {
    verified_usage$provider_calls
  } else if (cache_status %in% c("miss", "bypass")) {
    1L
  } else {
    NA_integer_
  }

  list(
    assistant_turn = assistant_turn,
    user_turn = user_turn,
    turn_delta = turn_delta,
    turns = turns,
    token_info = token_info,
    cost = cost,
    duration_s = duration_s,
    provider_calls = provider_calls
  )
}

#' Execute a structured ellmer call from a prepared request
#' @noRd
call_llm_request <- function(
  llm,
  request,
  output_type,
  .cache = NULL,
  rollout_id = NULL,
  .observer = NULL
) {
  cached_chat_structured(
    llm = llm,
    prompt = request$payload,
    output_type = output_type,
    rollout_id = rollout_id,
    .cache = .cache,
    .observer = .observer
  )
}

#' Return only the verified turn delta created by the current invocation
#' @noRd
verified_chat_turn_delta <- function(chat, turns_before) {
  if (is.null(turns_before)) {
    return(NULL)
  }
  turns_after <- batch_chat_turns(chat)
  if (is.null(turns_after) || length(turns_after) < length(turns_before)) {
    return(NULL)
  }
  before_n <- length(turns_before)
  if (
    before_n > 0L &&
      !identical(turns_after[seq_len(before_n)], turns_before)
  ) {
    return(NULL)
  }
  if (length(turns_after) == before_n) {
    return(list())
  }
  turns_after[seq.int(before_n + 1L, length(turns_after))]
}

#' Extract usage metadata from verified current-call assistant turns
#'
#' @param chat An ellmer Chat object
#' @param turns_before Verified Chat history captured immediately before the call
#' @return Named list of token and cost fields; unknown values remain `NA`
#' @noRd
chat_usage_metadata <- function(chat, turns_before = NULL) {
  turn_delta <- verified_chat_turn_delta(chat, turns_before)
  assistant_turns <- if (is.null(turn_delta)) {
    list()
  } else {
    Filter(
      function(turn) inherits(turn, "ellmer::AssistantTurn"),
      turn_delta
    )
  }
  if (length(assistant_turns) == 0L) {
    return(list(
      input_tokens = NA_integer_,
      output_tokens = NA_integer_,
      cached_input_tokens = NA_integer_,
      total_tokens = NA_integer_,
      cost = NA_real_,
      duration_s = NA_real_,
      provider_calls = NA_integer_
    ))
  }

  strict_sum <- function(values, integer = FALSE) {
    values <- vapply(
      values,
      function(value) {
        if (
          !is.numeric(value) ||
            length(value) != 1L ||
            is.na(value) ||
            !is.finite(value) ||
            value < 0
        ) {
          return(NA_real_)
        }
        as.numeric(value)
      },
      numeric(1)
    )
    if (length(values) == 0L || anyNA(values)) {
      return(if (integer) NA_integer_ else NA_real_)
    }
    total <- sum(values)
    if (
      integer &&
        (total > .Machine$integer.max || total != floor(total))
    ) {
      return(NA_integer_)
    }
    if (integer) as.integer(total) else total
  }
  tokens <- lapply(assistant_turns, function(turn) {
    tryCatch(turn@tokens, error = function(e) NULL)
  })
  token_field <- function(index) {
    lapply(tokens, function(value) {
      if (length(value) < index) NA_real_ else value[[index]]
    })
  }
  input_tokens <- strict_sum(token_field(1L), integer = TRUE)
  output_tokens <- strict_sum(token_field(2L), integer = TRUE)
  cached_input_tokens <- strict_sum(token_field(3L), integer = TRUE)
  total_tokens <- if (anyNA(c(input_tokens, output_tokens))) {
    NA_integer_
  } else if (
    as.double(input_tokens) + as.double(output_tokens) > .Machine$integer.max
  ) {
    NA_integer_
  } else {
    as.integer(input_tokens + output_tokens)
  }

  list(
    input_tokens = input_tokens,
    output_tokens = output_tokens,
    cached_input_tokens = cached_input_tokens,
    total_tokens = total_tokens,
    cost = strict_sum(lapply(assistant_turns, function(turn) {
      tryCatch(turn@cost, error = function(e) NA_real_)
    })),
    duration_s = strict_sum(lapply(assistant_turns, function(turn) {
      tryCatch(turn@duration, error = function(e) NA_real_)
    })),
    provider_calls = as.integer(length(assistant_turns))
  )
}

#' Normalize usage fields across every execution backend
#' @noRd
canonical_usage_metadata <- function(usage = list()) {
  defaults <- list(
    input_tokens = NA_integer_,
    output_tokens = NA_integer_,
    cached_input_tokens = NA_integer_,
    total_tokens = NA_integer_,
    cost = NA_real_,
    duration_s = NA_real_
  )
  for (name in intersect(names(usage), names(defaults))) {
    defaults[[name]] <- usage[[name]]
  }
  defaults
}

#' Normalize backend error values without assuming condition structure
#' @noRd
run_error_message <- function(error) {
  if (is.null(error)) {
    return(NA_character_)
  }
  if (inherits(error, "condition")) {
    return(conditionMessage(error))
  }
  if (is.list(error) && !is.null(error$message)) {
    return(as.character(error$message)[1])
  }
  value <- as.character(error)
  if (length(value) == 0L) NA_character_ else value[[1]]
}

#' Extract a stable error class from heterogeneous backend values
#' @noRd
run_error_class <- function(error) {
  if (is.null(error)) {
    return(NA_character_)
  }
  class(error)[1] %||% typeof(error)
}

#' Recover the original provider condition from a wrapped execution failure
#' @noRd
run_provider_error_condition <- function(error) {
  current <- error
  seen <- character()
  while (inherits(current, "condition")) {
    address <- rlang::obj_address(current)
    if (address %in% seen) {
      return(NULL)
    }
    seen <- c(seen, address)
    if (inherits(current, "dsprrr_provider_error")) {
      original <- current$parent %||% current
      class(original) <- unique(c(class(original), "dsprrr_provider_error"))
      return(original)
    }
    current <- current$parent %||% NULL
    if (is.null(current)) {
      return(NULL)
    }
  }
  NULL
}

#' Normalize backend missing-error sentinels to NULL
#' @noRd
normalize_backend_error <- function(error) {
  if (is.null(error) || length(error) == 0L) {
    return(NULL)
  }
  if (is.atomic(error) && length(error) == 1L && is.na(error)) {
    return(NULL)
  }
  error
}

#' Whether an error field contains a real, non-missing failure
#' @noRd
run_error_present <- function(error) {
  if (is.null(error) || length(error) == 0L) {
    return(FALSE)
  }
  if (inherits(error, "condition")) {
    return(TRUE)
  }
  if (is.atomic(error)) {
    values <- error[!is.na(error)]
    if (length(values) == 0L) {
      return(FALSE)
    }
    if (is.character(values)) {
      return(any(nzchar(trimws(values))))
    }
  }
  TRUE
}

#' Create the stable metadata contract shared by scalar and batch calls
#' @noRd
canonical_run_metadata <- function(
  request,
  started_at,
  ended_at,
  usage = list(),
  model = NA_character_,
  error = NULL,
  backend = "sequential",
  batch_index = 1L,
  cache = "unknown",
  latency_ms = NULL
) {
  usage <- canonical_usage_metadata(usage)
  error_message <- run_error_message(error)
  error_class <- run_error_class(error)
  latency_ms <- latency_ms %||%
    (as.numeric(difftime(ended_at, started_at, units = "secs")) * 1000)

  c(
    list(
      timestamp = ended_at,
      model = model,
      prompt = request$prompt,
      instructions = request$instructions,
      prompt_length = nchar(request$prompt),
      usage = usage,
      error = error_message,
      error_class = error_class,
      error_stage = if (is.null(error)) NA_character_ else "llm",
      cache = cache,
      backend = backend,
      batch_index = as.integer(batch_index),
      latency_ms = latency_ms
    ),
    concurrency_metadata(),
    trace_context_fields(),
    usage
  )
}

#' Build canonical trace turns without relying on shared Chat mutation
#' @noRd
canonical_trace_turns <- function(
  request,
  response,
  chat,
  turns_before,
  error = NULL
) {
  turns <- verified_chat_turn_delta(chat, turns_before)
  if (is.null(turns) || (length(turns) == 0L && !is.null(error))) {
    prompt_contents <- if (
      is.list(request$payload) &&
        length(request$payload) > 0L &&
        all(vapply(request$payload, is_content_input, logical(1)))
    ) {
      request$payload
    } else {
      list(ellmer::ContentText(as.character(request$payload)))
    }
    synthetic <- list(ellmer::UserTurn(contents = prompt_contents))
    if (is.null(error)) {
      response_text <- if (is.character(response) && length(response) == 1L) {
        response
      } else {
        as.character(jsonlite::toJSON(response, auto_unbox = TRUE))
      }
      synthetic <- c(
        synthetic,
        list(ellmer::AssistantTurn(
          contents = list(ellmer::ContentText(response_text))
        ))
      )
    }
    turns <- synthetic
  }

  user_turns <- Filter(
    function(turn) inherits(turn, "ellmer::UserTurn"),
    turns
  )
  assistant_turns <- Filter(
    function(turn) inherits(turn, "ellmer::AssistantTurn"),
    turns
  )
  list(
    turns = turns,
    user_turn = if (length(user_turns) > 0L) user_turns[[1]] else NULL,
    assistant_turn = if (length(assistant_turns) > 0L) {
      assistant_turns[[length(assistant_turns)]]
    } else {
      NULL
    }
  )
}

#' Create the canonical trace stored by run()
#' @noRd
canonical_run_trace <- function(
  inputs,
  response,
  request,
  chat,
  turns_before,
  metadata,
  error = NULL,
  store_chat = FALSE
) {
  turn_data <- canonical_trace_turns(
    request = request,
    response = response,
    chat = chat,
    turns_before = turns_before,
    error = error
  )
  trace <- list(
    timestamp = metadata$timestamp,
    inputs = inputs,
    output = response,
    prompt = request$full_prompt,
    instructions = request$instructions,
    user_turn = turn_data$user_turn,
    assistant_turn = turn_data$assistant_turn,
    turns = turn_data$turns,
    latency_ms = metadata$latency_ms,
    tokens = metadata$usage[c(
      "input_tokens",
      "output_tokens",
      "cached_input_tokens",
      "total_tokens"
    )],
    cost = metadata$cost,
    model = metadata$model,
    program_artifact_id = metadata$program_artifact_id,
    trace_context = metadata$trace_context,
    metadata = metadata
  )
  if (isTRUE(store_chat)) {
    trace$chat <- chat
  }
  trace
}

#' Attach a private trace envelope to an internal row result
#' @noRd
attach_run_trace <- function(result, trace, error = NULL) {
  if (is.null(result)) {
    result <- structure(
      list(),
      class = "dsprrr_internal_null_batch_result"
    )
  }
  attr(result, "dsprrr_trace") <- trace
  if (!is.null(error)) {
    attr(result, "dsprrr_error_condition") <- error
  }
  result
}

#' Remove private execution attributes before returning a public value
#' @noRd
strip_run_trace <- function(result) {
  null_result <- inherits(result, "dsprrr_internal_null_batch_result")
  attr(result, "dsprrr_trace") <- NULL
  attr(result, "dsprrr_error_condition") <- NULL
  attr(result, "error_message") <- NULL
  if (null_result) {
    return(NULL)
  }
  result
}

#' Commit worker traces once, in deterministic input order
#' @noRd
commit_run_traces <- function(module, traces, source = "PredictModule") {
  if (length(traces) == 0L) {
    return(invisible(module))
  }
  missing <- which(vapply(traces, is.null, logical(1)))
  if (length(missing) > 0L) {
    cli::cli_abort(
      c(
        "Batch execution did not return a trace for every attempted row",
        "x" = "Missing trace rows: {.val {missing}}"
      ),
      class = "dsprrr_trace_contract_error",
      missing_rows = missing
    )
  }

  traces <- lapply(traces, trace_context_annotate_event)
  module$state$traces <- append(module$state$traces, traces)
  for (trace in traces) {
    add_to_global_history(trace, source = source)
  }
  invisible(module)
}

#' Process a single batch item
#'
#' Core processing logic shared by both parallel and sequential execution.
#'
#' @param input_set Named list of inputs for this item
#' @param module The module to execute
#' @param llm The LLM client to use
#' @param index The batch index (for metadata)
#' @param .verbose Whether to print debug output
#' @param .return_format "simple" or "structured"
#' @return Processed result (simple value or structured list)
#' @noRd
process_batch_item <- function(
  input_set,
  module,
  llm,
  index,
  .verbose,
  .return_format,
  .cache = NULL,
  backend = "sequential",
  .capture_trace = FALSE
) {
  reasoning_mode <- module_reasoning_mode(module)
  request <- build_module_request(module, input_set)
  prompt <- request$prompt

  if (.verbose) {
    cli::cli_h3("Prompt {index}")
    cli::cli_code(prompt)
  }

  started_at <- Sys.time()
  turns_before <- batch_chat_turns(llm)
  run_before <- chat_last_run_id(llm)
  cache_state <- new.env(parent = emptyenv())
  cache_state$status <- "unknown"
  cache_observer <- function(status, ...) {
    cache_state$status <- status
    invisible(NULL)
  }

  decoded <- tryCatch(
    module_structured_call(module, function(output_type) {
      call_llm_request(
        llm = llm,
        request = request,
        output_type = output_type,
        .cache = .cache,
        .observer = cache_observer
      )
    }),
    error = function(e) e
  )
  ended_at <- Sys.time()
  error <- if (inherits(decoded, "condition")) decoded else NULL
  response <- if (is.null(error)) decoded$output else decoded
  usage <- if (is.null(error)) {
    chat_usage_metadata(llm, turns_before = turns_before)
  } else {
    canonical_usage_metadata()
  }
  model <- tryCatch(llm$get_model(), error = function(e) NA_character_)
  metadata <- canonical_run_metadata(
    request = request,
    started_at = started_at,
    ended_at = ended_at,
    usage = usage,
    model = model,
    error = error,
    backend = backend,
    batch_index = index,
    cache = cache_state$status
  )
  if (is.null(error) && !is.null(decoded$decisions)) {
    metadata$decisions <- decoded$decisions
  }
  if (
    is.null(error) &&
      !is.null(reasoning_mode) &&
      !identical(reasoning_mode, "rationale")
  ) {
    metadata$reasoning_mode <- reasoning_mode
  }
  if (is.null(error) && identical(reasoning_mode, "native")) {
    turn_delta <- verified_chat_turn_delta(llm, turns_before)
    metadata$native_reasoning <- native_reasoning_from_turns(turn_delta)
  }
  # A chat that records runs, such as a deputy Agent, made this call as one of
  # its runs, including a run that ended in an error.
  metadata$agent_run <- chat_new_run_receipt(llm, run_before)

  if (!is.null(error)) {
    return(create_error_result(
      error = error,
      index = index,
      prompt = request$prompt,
      instructions = request$instructions,
      llm = llm,
      .return_format = .return_format,
      inputs = input_set,
      request = request,
      turns_before = turns_before,
      metadata = metadata,
      module = module,
      .capture_trace = .capture_trace
    ))
  }

  completed_chat <- completed_batch_chat(
    request$payload,
    response,
    llm,
    turns_before = turns_before
  )
  trace <- canonical_run_trace(
    inputs = input_set,
    response = response,
    request = request,
    chat = completed_chat,
    turns_before = turns_before,
    metadata = metadata,
    store_chat = isTRUE(module$config$store_chat_in_traces)
  )
  result <- if (.return_format == "simple") {
    response
  } else {
    list(output = response, chat = completed_chat, metadata = metadata)
  }
  if (isTRUE(.capture_trace)) {
    result <- attach_run_trace(result, trace)
  }
  result
}

#' Preserve a completed stateful batch branch
#'
#' Sequential rows already run on isolated Chat branches. When post-call history
#' contains the original baseline plus a provider-recorded delta, return a deep
#' clone of that completed branch. Chats that record no delta use a synthetic
#' logging Chat instead.
#' @noRd
batch_chat_turns <- function(chat) {
  if (!is_ellmer_chat(chat)) {
    return(NULL)
  }
  get_turns <- tryCatch(chat$get_turns, error = function(e) NULL)
  if (!is.function(get_turns)) {
    return(NULL)
  }
  tryCatch(
    {
      turns <- get_turns()
      if (is.list(turns)) turns else NULL
    },
    error = function(e) NULL
  )
}

completed_batch_chat <- function(prompt, response, chat, turns_before = NULL) {
  turns_after <- batch_chat_turns(chat)
  before_n <- length(turns_before)
  recorded <- !is.null(turns_before) &&
    !is.null(turns_after) &&
    length(turns_after) > before_n &&
    (before_n == 0 ||
      identical(
        turns_after[seq_len(before_n)],
        turns_before
      ))
  if (!recorded) {
    return(mock_batch_chat(
      prompt,
      response,
      chat,
      turns_before = turns_before
    ))
  }

  batch_chat_copy(chat, "completed batch result")
}

#' Create a mock chat with recorded prompt/response for logging
#'
#' Creates a Chat object with synthetic turns representing the prompt and response.
#' This is used when using parallel_chat_structured which doesn't return per-request
#' chat histories. Follows the same pattern as vitals::generate_structured().
#'
#' @param prompt The prompt that was sent
#' @param response The response received (will be JSON-serialized if not string)
#' @param chat A Chat object to clone and populate with the mock turns
#' @param turns_before Exact Chat history from before the provider call
#' @return A cloned Chat with the baseline plus synthetic UserTurn and
#'   AssistantTurn representing the exchange
#' @noRd
mock_batch_chat <- function(prompt, response, chat, turns_before = NULL) {
  trusted <- cache_is_trusted_ellmer_chat(chat)
  provider <- if (trusted) {
    chat$get_provider()
  } else {
    ellmer::Provider(name = "dsprrr", base_url = "")
  }
  model <- if (trusted) ellmer_chat_model(chat) else NULL
  mock <- ellmer::Chat$new(
    provider = provider,
    model = model %||% ellmer::Model(name = "synthetic-batch-history")
  )

  prompt_contents <- if (
    is.list(prompt) &&
      length(prompt) > 0 &&
      all(vapply(prompt, is_content_input, logical(1)))
  ) {
    prompt
  } else {
    list(ellmer::ContentText(as.character(prompt)))
  }

  user_turn <- ellmer::UserTurn(contents = prompt_contents)

  # Serialize response to JSON if it's structured data
  response_text <- if (is.character(response) && length(response) == 1) {
    response
  } else {
    as.character(jsonlite::toJSON(response, auto_unbox = TRUE))
  }

  assistant_turn <- ellmer::AssistantTurn(
    contents = list(ellmer::ContentText(response_text))
  )

  baseline <- if (is.list(turns_before)) {
    rlang::duplicate(turns_before, shallow = FALSE)
  } else {
    rlang::duplicate(
      batch_chat_history(chat) %||% list(),
      shallow = FALSE
    )
  }
  updated <- c(baseline, list(user_turn, assistant_turn))
  tryCatch(
    mock$set_turns(updated),
    error = function(e) {
      cli::cli_abort(
        "Cannot record synthetic batch history",
        class = "dsprrr_chat_isolation_error",
        parent = e
      )
    }
  )
  recorded <- batch_chat_history(mock)
  if (is.null(recorded) || !identical(recorded, updated)) {
    cli::cli_abort(
      "Synthetic batch history could not be verified",
      class = "dsprrr_chat_isolation_error"
    )
  }
  mock
}

#' Create error result for batch processing
#'
#' @param error The error object
#' @param index The batch index
#' @param prompt The prompt that failed (for structured format)
#' @param instructions The instructions (for structured format)
#' @param llm The LLM client (for structured format, can be NULL)
#' @param .return_format "simple" or "structured"
#' @return Error result in appropriate format
#' @noRd
create_error_result <- function(
  error,
  index,
  prompt,
  instructions,
  llm,
  .return_format,
  inputs = NULL,
  request = NULL,
  turns_before = NULL,
  metadata = NULL,
  module = NULL,
  .capture_trace = FALSE
) {
  error_message <- run_error_message(error)

  result <- if (.return_format == "simple") {
    structure(
      NA,
      error_message = error_message
    )
  } else {
    list(
      output = NA,
      chat = llm,
      metadata = metadata %||%
        list(
          error = error_message,
          error_class = run_error_class(error),
          error_stage = "llm",
          batch_index = index,
          instructions = instructions,
          prompt = prompt
        )
    )
  }

  if (isTRUE(.capture_trace)) {
    request <- request %||%
      list(
        prompt = prompt,
        instructions = instructions,
        full_prompt = paste(
          Filter(nzchar, c(instructions, prompt)),
          collapse = "\n\n"
        ),
        payload = prompt
      )
    metadata <- metadata %||%
      canonical_run_metadata(
        request = request,
        started_at = Sys.time(),
        ended_at = Sys.time(),
        error = error,
        batch_index = index,
        latency_ms = NA_real_
      )
    trace <- canonical_run_trace(
      inputs = inputs %||% list(),
      response = NA,
      request = request,
      chat = llm,
      turns_before = turns_before,
      metadata = metadata,
      error = error,
      store_chat = !is.null(module) &&
        isTRUE(module$config$store_chat_in_traces)
    )
    result <- attach_run_trace(result, trace, error = error)
  }
  if (!is.null(error)) {
    attr(result, "dsprrr_error_condition") <- error
  }
  result
}

#' Construct a typed concurrency boundary condition
#' @noRd
concurrency_condition <- function(message, classes) {
  rlang::error_cnd(
    class = classes,
    message = as.character(message)[1]
  )
}

#' Attach the normalized concurrency contract to one row and its trace
#' @noRd
annotate_concurrency_result <- function(
  result,
  runtime,
  .return_format,
  cancelled = FALSE,
  cancellation_reason = NA_character_
) {
  fields <- concurrency_metadata(
    runtime,
    cancelled = cancelled,
    cancellation_reason = cancellation_reason
  )
  trace <- attr(result, "dsprrr_trace", exact = TRUE)
  if (!is.null(trace)) {
    trace$metadata[names(fields)] <- fields
    trace$metadata$backend <- runtime$effective_backend
    attr(result, "dsprrr_trace") <- trace
  }
  if (identical(.return_format, "structured")) {
    result$metadata[names(fields)] <- fields
    result$metadata$backend <- runtime$effective_backend
  }
  result
}

#' Replace display latency with a monotonic scheduler measurement
#' @noRd
set_concurrency_result_latency <- function(result, latency_ms, .return_format) {
  trace <- attr(result, "dsprrr_trace", exact = TRUE)
  if (!is.null(trace)) {
    trace$latency_ms <- latency_ms
    trace$metadata$latency_ms <- latency_ms
    attr(result, "dsprrr_trace") <- trace
  }
  if (identical(.return_format, "structured")) {
    result$metadata$latency_ms <- latency_ms
  }
  result
}

#' Whether an internal row result represents a failed execution
#' @noRd
concurrency_row_failed <- function(result, .return_format) {
  if (!is.null(attr(result, "dsprrr_error_condition", exact = TRUE))) {
    return(TRUE)
  }
  identical(.return_format, "structured") &&
    run_error_present(result$metadata$error)
}

#' Create an ordered typed row for work rejected by the scheduler
#' @noRd
create_concurrency_error_result <- function(
  module,
  input_set,
  index,
  llm,
  .return_format,
  runtime,
  message,
  classes,
  cancellation_reason,
  started_at = Sys.time()
) {
  request <- build_module_request(module, input_set)
  error <- concurrency_condition(message, classes)
  ended_at <- Sys.time()
  metadata <- canonical_run_metadata(
    request = request,
    started_at = started_at,
    ended_at = ended_at,
    error = error,
    backend = runtime$effective_backend,
    batch_index = index,
    cache = "bypass"
  )
  metadata$error_stage <- "concurrency"
  result <- create_error_result(
    error = error,
    index = index,
    prompt = request$prompt,
    instructions = request$instructions,
    llm = llm,
    .return_format = .return_format,
    inputs = input_set,
    request = request,
    turns_before = batch_chat_turns(llm),
    metadata = metadata,
    module = module,
    .capture_trace = TRUE
  )
  annotate_concurrency_result(
    result,
    runtime,
    .return_format,
    cancelled = TRUE,
    cancellation_reason = cancellation_reason
  )
}

#' Move private row traces onto a backend result container
#' @noRd
collect_backend_traces <- function(results) {
  traces <- lapply(results, attr, which = "dsprrr_trace", exact = TRUE)
  error_conditions <- lapply(
    results,
    attr,
    which = "dsprrr_error_condition",
    exact = TRUE
  )
  results <- lapply(results, strip_run_trace)
  attr(results, "dsprrr_traces") <- traces
  attr(results, "dsprrr_error_conditions") <- error_conditions
  results
}

#' Strip backend bookkeeping attributes from a result list
#' @noRd
strip_backend_traces <- function(results) {
  attr(results, "dsprrr_traces") <- NULL
  attr(results, "dsprrr_error_conditions") <- NULL
  results
}

#' Preserve specialized Predict subclass forward semantics
#' @noRd
run_predict_forward <- function(
  module,
  inputs,
  .llm,
  .verbose,
  .return_format,
  .cache,
  .history = NULL
) {
  result <- if (is.null(.history)) {
    module$forward(inputs, .llm = .llm, trace = TRUE, .cache = .cache)
  } else {
    forward_args <- list(
      inputs,
      .llm = .llm,
      trace = TRUE,
      .cache = .cache,
      .history = .history
    )
    do.call(module$forward, forward_args)
  }
  if (.verbose && !is.null(result$metadata[[1]]$prompt)) {
    cli::cli_h3("Generated Prompt")
    cli::cli_code(result$metadata[[1]]$prompt)
  }

  if (.return_format == "simple") {
    result$output[[1]]
  } else {
    structure(
      list(
        output = result$output[[1]],
        chat = result$chat[[1]],
        metadata = result$metadata[[1]]
      ),
      class = "dsprrr_result"
    )
  }
}

#' Execute one Predict row through the same observable contract as a batch
#' @noRd
run_predict_scalar <- function(
  module,
  inputs,
  .llm,
  .verbose,
  .return_format,
  .cache
) {
  llm <- resolve_module_llm(module, .llm = .llm)
  item <- process_batch_item(
    input_set = inputs,
    module = module,
    llm = llm,
    index = 1L,
    .verbose = FALSE,
    .return_format = "structured",
    .cache = .cache,
    backend = "sequential",
    .capture_trace = TRUE
  )
  trace <- attr(item, "dsprrr_trace", exact = TRUE)
  error <- attr(item, "dsprrr_error_condition", exact = TRUE)
  commit_run_traces(module, list(trace))
  item <- strip_run_trace(item)
  # Scalar calls return the caller's Chat. The completed branch is needed only
  # for canonical trace reconstruction.
  item$chat <- llm

  if (!is.null(error)) {
    rlang::cnd_signal(error)
  }

  if (.verbose && !is.null(item$metadata$prompt)) {
    cli::cli_h3("Generated Prompt")
    cli::cli_code(item$metadata$prompt)
  }

  if (.return_format == "simple") {
    # Structured provider responses stay named so callers can address declared
    # output fields consistently across scalar and batch execution.
    item$output
  } else {
    structure(item, class = "dsprrr_result")
  }
}

#' Build a prompt from a module and inputs
#'
#' @noRd
build_prompt <- function(module, inputs) {
  prompt_parts <- character()

  # Add demonstrations if present
  if (length(module$demos) > 0) {
    demo_text <- format_demos(module$demos, module$signature)
    prompt_parts <- c(prompt_parts, demo_text, "")
  }

  # Add the main template with inputs
  if (nchar(module$template) > 0) {
    if (grepl("\\{\\{[^}]+\\}\\}", module$template)) {
      cli::cli_abort(
        c(
          "Predict templates use single-brace placeholders",
          "x" = "Found a double-brace placeholder in {.arg template}.",
          "i" = "Use one brace pair around each declared input name."
        ),
        class = "dsprrr_template_syntax_error"
      )
    }
    retry_fields <- attr(inputs, "dsprrr_retry_fields", exact = TRUE)
    transform <- glue::identity_transformer
    if (length(retry_fields) > 0L) {
      # Respect glue expressions such as {toupper(feedback)} as well as
      # simple placeholders. Evaluate each expression only once.
      transform <- function(text, envir) {
        value <- glue::identity_transformer(text, envir)
        retry_fields <<- setdiff(retry_fields, all.vars(parse(text = text)))
        value
      }
    }
    filled_template <- glue::glue_data(
      .x = inputs,
      module$template,
      .transformer = transform,
      .envir = parent.frame()
    )
    prompt_parts <- c(prompt_parts, filled_template)
    for (field in retry_fields) {
      prompt_parts <- c(prompt_parts, paste0(field, ": ", inputs[[field]]))
    }
  } else {
    # Auto-generate template from inputs
    input_text <- format_inputs(inputs, module$signature@inputs)
    prompt_parts <- c(prompt_parts, input_text)
  }

  paste(prompt_parts, collapse = "\n")
}

#' Format demonstrations for inclusion in prompt
#'
#' @noRd
format_demos <- function(demos, signature) {
  demo_lines <- character()
  output_names <- signature_output_field_names(signature@output_type)

  for (i in seq_along(demos)) {
    demo <- demos[[i]]
    demo_lines <- c(demo_lines, paste0("Example ", i, ":"))

    # Format inputs
    if (!is.null(demo$inputs)) {
      for (name in names(demo$inputs)) {
        demo_lines <- c(
          demo_lines,
          paste0(name, ": ", format_prompt_value(demo$inputs[[name]]))
        )
      }
    }

    # Format output
    if (!is.null(demo$output)) {
      demo_lines <- c(
        demo_lines,
        format_demo_output(demo$output, output_names)
      )
    }

    demo_lines <- c(demo_lines, "")
  }

  paste(demo_lines, collapse = "\n")
}

format_demo_output <- function(output, fields) {
  if (length(fields) == 1L && !identical(names(output), fields)) {
    output <- stats::setNames(list(output), fields)
  } else if (is.null(names(output)) && length(output) == length(fields)) {
    names(output) <- fields
  }

  # Preserve the entire value when the field mapping is ambiguous.
  if (
    length(names(output)) == 0L ||
      anyDuplicated(names(output)) > 0L ||
      !all(names(output) %in% fields)
  ) {
    return(paste0("Output: ", format_output(output)))
  }

  fields <- intersect(fields, names(output))
  values <- vapply(
    output[fields],
    \(value) paste(format_output(value), collapse = ", "),
    character(1)
  )
  paste0(fields, ": ", values)
}

#' Format inputs when no template is provided
#'
#' @noRd
format_inputs <- function(inputs, sig_inputs) {
  input_lines <- character()

  for (name in names(inputs)) {
    value <- format_prompt_value(inputs[[name]])
    # Find the corresponding signature input for description
    sig_input <- Find(function(x) x$name == name, sig_inputs)

    if (!is.null(sig_input) && !is.null(sig_input$description)) {
      input_lines <- c(input_lines, paste0("# ", sig_input$description))
    }

    input_lines <- c(input_lines, paste0(name, ": ", value))
  }

  paste(input_lines, collapse = "\n")
}

#' Format output for display
#'
#' @noRd
format_output <- function(output) {
  if (is.list(output)) {
    jsonlite::toJSON(output, auto_unbox = TRUE, pretty = FALSE)
  } else {
    as.character(output)
  }
}

#' Format a value for prompt rendering
#' @noRd
format_prompt_value <- function(value) {
  if (is_content_input(value)) {
    return(paste0("<", class(value)[1], ">"))
  }

  if (is.list(value) && !is.null(names(value))) {
    return(jsonlite::toJSON(value, auto_unbox = TRUE, pretty = FALSE))
  }

  paste(value, collapse = ", ")
}

#' Get default LLM configuration
#'
#' Checks module's stored Chat, then auto-detects from environment
#' variables using get_default_chat().
#'
#' @param module The module to get an LLM for
#' @return An ellmer Chat object
#' @noRd
get_default_llm <- function(module) {
  resolve_module_llm(module, create = TRUE)
}

#' Run a module on each row of a data frame
#'
#' @description
#' `run_dataset()` runs a module once per row of `data`, taking each input from
#' the column with the same name, and adds the outputs as a `result`
#' list-column. It works for every module type, including those that
#' [run()] only accepts one input at a time.
#'
#' @param module A module, such as one created with [module()] or
#'   [module_fn()].
#' @param data A data frame with one column per required signature input.
#'   Other columns (such as expected answers) are kept in the result but not
#'   sent to the module.
#' @param ... Only `.cache` is accepted here, with the same meaning as in
#'   [run()]. Any other dot-prefixed argument is an error.
#' @param .history Explicit continuation history is currently not supported
#'   for row-wise dataset execution and is rejected before any row runs.
#'
#' @details
#' For a [module()] predictor, every row gets its own copy of the chat,
#' including its initial history. A one-row dataset follows the same rule.
#'
#' A row that fails gets `NA` in `result` and a warning; with
#' `.return_format = "structured"` its error message is in `.error`. A
#' zero-row data frame returns a zero-row tibble with the same columns,
#' without calling the model.
#'
#' @return A tibble with the columns of `data` plus `result`, a list-column
#'   holding each row's output (a named list, as returned by [run()]). With
#'   `.return_format = "structured"`, it also has `.error` (`NA` for rows that
#'   succeeded), `.metadata` and `.chat`. Use [get_batch_metadata()] on the
#'   returned data frame for native ellmer wave timings. The row metadata
#'   records `NA` for latency when only the wave was measured.
#' @export
#' @family execution
#' @examples
#' # A function-backed module runs without a model
#' shout <- module_fn("text -> reply", function(text) toupper(text))
#' reviews <- data.frame(text = c("great", "broken"), stars = c(5, 1))
#' results <- run_dataset(shout, reviews)
#' results
#' results$result[[1]]$reply
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   classify <- module(signature("text -> sentiment"))
#'   run_dataset(
#'     classify,
#'     reviews,
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna"),
#'     .return_format = "structured"
#'   )
#' }
#' }
run_dataset <- function(module, ..., .history = NULL) {
  reject_explicit_history_entrypoint(.history, "run_dataset()")
  UseMethod("run_dataset")
}

#' @rdname run_dataset
#' @param .llm An ellmer Chat for all rows. See [run()] for how it is chosen
#'   when omitted.
#' @param .verbose If `TRUE`, print the rendered input section of each
#'   prompt.
#' @param .concurrency A policy from [concurrency_control()]. The default runs
#'   rows one after another.
#' @param .progress Show a progress bar. Default `TRUE`.
#' @param .return_format `"simple"` (the default) or `"structured"`.
#' @param .trace_context A named, JSON-compatible list copied into each row's
#'   metadata and traces. When omitted inside another dsprrr operation, the
#'   active context is inherited.
#' @export
run_dataset.Module <- function(
  module,
  data,
  .llm = NULL,
  .verbose = FALSE,
  .concurrency = NULL,
  .progress = TRUE,
  .return_format = c("simple", "structured"),
  ...,
  .trace_context = list(),
  .history = NULL
) {
  reject_explicit_history_entrypoint(.history, "run_dataset()")
  validate_runtime_dot_arguments(
    match.call(expand.dots = FALSE),
    allowed_names = ".cache"
  )
  invocation_trace_fields <- local_trace_context(
    module,
    .trace_context,
    supplied = !missing(.trace_context)
  )

  concurrency <- resolve_concurrency_control(.concurrency)
  .return_format <- rlang::arg_match(.return_format)
  dots <- list(...)
  if (".cache" %in% names(dots)) {
    validate_cache_arg(dots$.cache)
  }
  # Validate data
  if (!is.data.frame(data)) {
    cli::cli_abort(c(
      "{.arg data} must be a data frame or tibble",
      "x" = "Got {.cls {class(data)[1]}}",
      "i" = "Use {.code data.frame()} or {.code tibble::tibble()} to create one"
    ))
  }
  if (nrow(data) > 0L) {
    assert_native_reasoning_batch_supported(module)
  }

  # Get declared and required input names from signature
  sig_inputs <- module$signature@inputs
  if (length(sig_inputs) > 0) {
    declared_names <- vapply(sig_inputs, function(x) x$name, character(1))
    required <- vapply(
      sig_inputs,
      function(x) tryCatch(isTRUE(x$type@required), error = function(e) TRUE),
      logical(1)
    )
    # Inputs the module fills in itself (retrieved context, refine feedback)
    # are not expected as data columns.
    supplied <- if (is.function(module$supplied_inputs)) {
      module$supplied_inputs()
    } else {
      character()
    }
    required_names <- setdiff(declared_names[required], supplied)
    missing_cols <- setdiff(required_names, names(data))

    if (length(missing_cols) > 0) {
      available_cols <- names(data)

      # Build error message with "Did you mean?" suggestions
      msg <- c("{.arg data} missing required columns: {.field {missing_cols}}")

      # Check for typos in column names
      for (missing in missing_cols) {
        suggestion <- suggest_match(missing, available_cols)
        if (!is.null(suggestion)) {
          msg <- c(msg, "i" = suggestion)
        }
      }

      msg <- c(
        msg,
        "i" = "Signature expects: {.field {required_names}}",
        if (length(available_cols) > 0) {
          c("i" = "Data has: {.field {available_cols}}")
        }
      )

      cli::cli_abort(msg)
    }
  } else {
    declared_names <- character(0)
    required_names <- character(0)
  }

  if (nrow(data) == 0L) {
    data$result <- vector("list", 0L)
    if (.return_format == "structured") {
      data$.error <- character(0L)
      data$.metadata <- vector("list", 0L)
      data$.chat <- vector("list", 0L)
    }
    return(tibble::as_tibble(data))
  }

  # Extract input columns as list
  expected_fields <- module_expected_fields(module)
  provided_input_names <- intersect(
    c(declared_names, expected_fields),
    names(data)
  )
  if (length(provided_input_names) > 0) {
    input_args <- as.list(data[provided_input_names])
  } else {
    # Rows still represent distinct evaluation attempts for a zero-input
    # signature. Dataset-only columns (for example metric truth) are not module
    # inputs and must not be used to manufacture a vectorized call.
    input_args <- list()
  }

  # Run batch processing
  execution_args <- list(.concurrency = concurrency)
  specialized_predict <- inherits(module, "PredictModule") &&
    !identical(class(module)[1], "PredictModule")
  factory_interpreter_adapter <- inherits(module, "RLMModule") &&
    factory_interpreter_module(module)
  # Extract each list-column cell before run() treats it as one collection.
  collection_inputs <- any(
    provided_input_names %in% module_collection_fields(module)
  )
  scalar_row_adapter <- (specialized_predict ||
    collection_inputs ||
    length(expected_fields) > 0L ||
    inherits(module, "RLMModule") ||
    length(input_args) == 0L) &&
    !factory_interpreter_adapter

  results <- if (factory_interpreter_adapter) {
    runtime_chat <- resolve_dataset_row_chat(module, .llm)
    concurrency_runtime <- normalize_concurrency_runtime(
      concurrency,
      .llm = .llm,
      .chat = runtime_chat
    )
    concurrency_runtime <- normalize_factory_interpreter_batch_runtime(
      concurrency_runtime,
      explicit_llm = !is.null(.llm)
    )
    factory_rows <- run_factory_interpreter_batch(
      module = module,
      inputs = input_args,
      n = nrow(data),
      .llm = .llm,
      .progress = .progress,
      .return_format = .return_format,
      .concurrency = concurrency_runtime,
      .cache = dots$.cache %||% NULL
    )
    if (identical(.return_format, "simple") && nrow(data) == 1L) {
      row_trace_events <- attr(
        factory_rows,
        "dsprrr_row_trace_events",
        exact = TRUE
      )
      factory_rows <- factory_rows[[1L]]
      attr(factory_rows, "dsprrr_row_trace_events") <- row_trace_events
    }
    factory_rows
  } else if (scalar_row_adapter) {
    concurrent_request <- concurrency$backend %in%
      c("ellmer", "mirai") ||
      (identical(concurrency$backend, "auto") && concurrency$max_active > 1L)
    runtime_chat <- resolve_dataset_row_chat(module, .llm)
    concurrency_runtime <- NULL
    flex_concurrent <- concurrent_request && inherits(module, "FlexModule")
    if (flex_concurrent) {
      concurrency_runtime <- normalize_concurrency_runtime(
        concurrency,
        .llm = .llm,
        .chat = runtime_chat
      )
    }

    if (
      flex_concurrent &&
        !identical(concurrency_runtime$effective_backend, "sequential")
    ) {
      run_flex_dataset_batch(
        program = module,
        data = data,
        .llm = .llm,
        .verbose = .verbose,
        .progress = .progress,
        .return_format = .return_format,
        .concurrency = concurrency,
        .concurrency_runtime = concurrency_runtime,
        dots = dots
      )
    } else {
      unsupported_control <- is.finite(concurrency$max_errors) ||
        is.finite(concurrency$task_timeout) ||
        is.finite(concurrency$total_timeout) ||
        !isTRUE(concurrency$cancel)
      if (unsupported_control) {
        cli::cli_abort(
          c(
            "Scalar dataset row execution cannot enforce this concurrency control",
            "x" = "Finite error budgets, timeouts, and non-default cancellation are unsupported.",
            "i" = "Use the default sequential control with unlimited errors and timeouts."
          ),
          class = c(
            "dsprrr_batch_unsupported_module",
            "dsprrr_concurrency_unsupported_error"
          ),
          module_class = class(module)[1]
        )
      }
      if (concurrent_request) {
        cli::cli_abort(
          c(
            "Concurrent dataset execution is not supported for scalar row adapters",
            "x" = "{.cls {class(module)[1]}} requires the scalar row execution contract.",
            "i" = "Use sequential execution so every dataset row is isolated and observable."
          ),
          class = c(
            "dsprrr_batch_unsupported_module",
            "dsprrr_concurrency_unsupported_error"
          ),
          module_class = class(module)[1]
        )
      }

      concurrency_runtime <- concurrency_runtime %||%
        normalize_concurrency_runtime(
          concurrency,
          .llm = .llm,
          .chat = runtime_chat
        )
      if (!identical(concurrency_runtime$effective_backend, "sequential")) {
        cli::cli_abort(
          c(
            "Concurrent dataset execution is not supported for scalar row adapters",
            "x" = "{.cls {class(module)[1]}} requires the scalar row execution contract.",
            "i" = "Use sequential execution so every dataset row is isolated and observable."
          ),
          class = c(
            "dsprrr_batch_unsupported_module",
            "dsprrr_concurrency_unsupported_error"
          ),
          module_class = class(module)[1]
        )
      }

      run_scalar_dataset_rows(
        module = module,
        input_args = input_args,
        n = nrow(data),
        .runtime_chat = runtime_chat,
        .verbose = .verbose,
        .progress = .progress,
        .return_format = .return_format,
        .concurrency = concurrency,
        .concurrency_runtime = concurrency_runtime,
        dots = dots
      )
    }
  } else {
    # A single input takes run()'s scalar path, bypassing batch_chat_branches().
    if (nrow(data) == 1L && identical(class(module)[1], "PredictModule")) {
      chat <- .llm %||% module$chat %||% get_default_chat()
      .llm <- batch_chat_copy(chat, "row 1")
    }
    do.call(
      run,
      c(
        list(module = module),
        input_args,
        c(
          list(
            .llm = .llm,
            .verbose = .verbose,
            .progress = .progress,
            .return_format = .return_format
          ),
          execution_args
        ),
        dots # Pass through additional arguments like .cache
      )
    )
  }

  if (.return_format == "structured" && inherits(results, "dsprrr_result")) {
    results <- list(results)
  }

  row_trace_events <- attr(
    results,
    "dsprrr_row_trace_events",
    exact = TRUE
  )
  # This attribute is an evaluation-internal transport channel. Remove it from
  # the list before assigning dataset result columns so it cannot leak onto the
  # public list-column; restore it only on the returned data frame below.
  attr(results, "dsprrr_row_trace_events") <- NULL

  batch_metadata <- attr(
    results,
    "dsprrr_batch_metadata",
    exact = TRUE
  )
  attr(results, "dsprrr_batch_metadata") <- NULL

  error_conditions <- attr(
    results,
    "dsprrr_error_conditions",
    exact = TRUE
  )
  attr(results, "dsprrr_error_conditions") <- NULL
  if (is.null(error_conditions)) {
    error_conditions <- lapply(
      results,
      attr,
      which = "dsprrr_error_condition",
      exact = TRUE
    )
  }

  # Add results to data
  if (.return_format == "simple") {
    if (nrow(data) == 1L) {
      # A scalar `run()` returns one output record; store that record as the
      # single element of the dataset's result list-column.
      results <- list(results)
    } else if (length(results) != nrow(data)) {
      results <- list(results)
    }
    data$result <- results
  } else {
    # For structured format, extract outputs and add metadata columns
    data$result <- lapply(results, `[[`, "output")
    data$.error <- vapply(
      results,
      function(result) result$metadata$error %||% NA_character_,
      character(1)
    )
    data$.metadata <- lapply(results, `[[`, "metadata")
    data$.chat <- lapply(results, `[[`, "chat")
  }

  output <- trace_context_annotate_result(
    tibble::as_tibble(data),
    fields = invocation_trace_fields
  )
  if (!is.null(batch_metadata)) {
    attr(output, "dsprrr_batch_metadata") <- batch_metadata
  }
  attr(output, "dsprrr_error_conditions") <- error_conditions
  if (!is.null(row_trace_events)) {
    attr(output, "dsprrr_row_trace_events") <- lapply(
      row_trace_events,
      trace_context_annotate_events,
      fields = invocation_trace_fields
    )
  }
  output
}

#' Resolve one optional Chat for isolated scalar dataset rows
#' @noRd
resolve_dataset_row_chat <- function(module, .llm) {
  runtime_chat <- .llm %||% module$chat
  if (!is.null(runtime_chat)) {
    return(runtime_chat)
  }
  if (
    inherits(module, "FlexModule") &&
      identical(flex_predictor_call_count(module), 0L)
  ) {
    return(NULL)
  }

  provider_env_available <- any(nzchar(Sys.getenv(c(
    "OPENAI_API_KEY",
    "ANTHROPIC_API_KEY",
    "GOOGLE_API_KEY"
  ))))
  get_default_chat(create = provider_env_available)
}

#' Execute dataset attempts through an isolated scalar row contract
#' @noRd
run_scalar_dataset_rows <- function(
  module,
  input_args,
  n,
  .runtime_chat,
  .verbose,
  .progress,
  .return_format,
  .concurrency,
  .concurrency_runtime,
  dots
) {
  results <- vector("list", n)
  row_trace_events <- vector("list", n)
  row_llms <- if (is.null(.runtime_chat)) {
    rep(list(NULL), n)
  } else if (inherits(module, "RLMModule")) {
    # RLMModule creates and clears a fresh action Chat inside each forward()
    # call, so the dataset layer does not create another branch here.
    rep(list(.runtime_chat), n)
  } else {
    batch_chat_branches(.runtime_chat, n)
  }
  progress_id <- NULL
  if (.progress && n > 1L) {
    progress_id <- cli::cli_progress_bar(
      format = "Processing {cli::pb_current}/{cli::pb_total} | {cli::pb_percent} | ETA: {cli::pb_eta}",
      total = n,
      clear = FALSE
    )
  }

  for (i in seq_len(n)) {
    row_inputs <- lapply(input_args, `[[`, i)
    trace_count_before <- evaluation_trace_cursor(module)
    history_generation_before <- prompt_history_generation()
    row_result <- tryCatch(
      do.call(
        run,
        c(
          list(module = module),
          row_inputs,
          list(
            .llm = row_llms[[i]],
            .verbose = .verbose,
            .concurrency = .concurrency,
            .progress = FALSE,
            .return_format = .return_format
          ),
          dots
        )
      ),
      error = function(error) {
        cli::cli_warn(
          "Failed to process item {i}: {run_error_message(error)}"
        )
        create_error_result(
          error = error,
          index = i,
          prompt = "",
          instructions = module$signature@instructions %||% "",
          llm = row_llms[[i]],
          .return_format = .return_format
        )
      }
    )
    results[i] <- list(row_result)
    reconcile_dataset_row_observability(
      module = module,
      trace_count_before = trace_count_before,
      history_generation_before = history_generation_before,
      row_index = i,
      runtime = .concurrency_runtime
    )
    row_trace_events[[i]] <- new_evaluation_trace_events(
      module,
      trace_count_before
    )
    results[i] <- list(annotate_concurrency_result(
      results[[i]],
      .concurrency_runtime,
      .return_format
    ))
    if (identical(.return_format, "structured")) {
      results[[i]]$metadata$batch_index <- i
    } else {
      results[i] <- list(strip_run_trace(results[[i]]))
    }

    if (!is.null(progress_id)) {
      cli::cli_progress_update(id = progress_id)
    }
  }

  if (!is.null(progress_id)) {
    cli::cli_progress_done(id = progress_id)
  }
  attr(results, "dsprrr_row_trace_events") <- row_trace_events
  if (identical(.return_format, "simple") && n == 1L) {
    results[[1]]
  } else {
    results
  }
}

#' Reconcile an already-committed scalar trace with its dataset row contract
#' @noRd
reconcile_dataset_row_observability <- function(
  module,
  trace_count_before,
  history_generation_before,
  row_index,
  runtime
) {
  fields <- concurrency_metadata(runtime)
  fields$backend <- runtime$effective_backend
  fields$batch_index <- as.integer(row_index)

  traces <- module$state$traces %||% list()
  trace_indices <- evaluation_trace_indices(module, trace_count_before)
  patched_traces <- vector("list", length(trace_indices))
  for (offset in seq_along(trace_indices)) {
    index <- trace_indices[[offset]]
    trace <- traces[[index]]
    trace$metadata <- trace$metadata %||% list()
    trace$metadata[names(fields)] <- fields
    traces[[index]] <- trace
    patched_traces[[offset]] <- trace
  }
  module$state$traces <- traces

  history_store <- active_prompt_history_store()
  history <- history_store$prompt_history %||% list()
  history_count_after <- length(history)
  successful_appends <- prompt_history_generation_delta(
    history_generation_before,
    prompt_history_generation(history_store)
  )
  history_added <- min(successful_appends, as.numeric(history_count_after))
  if (history_added > 0L) {
    history_indices <- seq.int(
      history_count_after - history_added + 1L,
      history_count_after
    )
    trace_offset <- max(0L, length(patched_traces) - length(history_indices))
    for (offset in seq_along(history_indices)) {
      index <- history_indices[[offset]]
      entry <- history[[index]]
      patched_index <- trace_offset + offset
      metadata <- if (patched_index <= length(patched_traces)) {
        patched_traces[[patched_index]]$metadata
      } else {
        entry$metadata %||% list()
      }
      metadata[names(fields)] <- fields
      entry$metadata <- metadata
      history[[index]] <- entry
    }
    history_store$prompt_history <- history
  }

  invisible(module)
}

# Internal: Show prompt preview before LLM call
show_prompt_preview <- function(module) {
  cli::cli_h3("Prompt Preview")

  # Show instructions
  instructions <- module$signature@instructions
  if (nzchar(instructions)) {
    cli::cli_text("{.emph Instructions:}")
    # Truncate if very long
    if (nchar(instructions) > 200) {
      instructions <- paste0(substr(instructions, 1, 200), "...")
    }
    cli::cat_line(instructions)
    cli::cat_line()
  }

  # Show input fields expected
  input_names <- vapply(
    module$signature@inputs,
    function(x) x$name,
    character(1)
  )
  if (length(input_names) > 0) {
    cli::cli_text("{.emph Input fields:} {.field {input_names}}")
  }

  # Show output type
  output_type <- module$signature@output_type
  cli::cli_text("{.emph Output type:} {.cls {class(output_type)[1]}}")

  # Show if module has demos
  if (inherits(module, "PredictModule") && length(module$demos) > 0) {
    cli::cli_text("{.emph Demos:} {length(module$demos)} example{?s}")
  }

  cli::cat_line()
}

#' Print method for dsprrr_batch_result
#' @param x A dsprrr_batch_result object
#' @param ... Additional arguments (unused)
#' @noRd
#' @export
print.dsprrr_batch_result <- function(x, ...) {
  n <- length(x)

  cli::cli_h3("DSPrrr Batch Results")
  cli::cli_text("{.field Items}: {n}")

  # Count successes vs errors
  n_errors <- sum(vapply(
    x,
    function(item) {
      # Errors from create_error_result() are stored in metadata$error with
      # output = NA; also tolerate other shapes defensively.
      run_error_present(item$metadata$error) ||
        isTRUE(item$error) ||
        inherits(item$output, "error")
    },
    logical(1)
  ))

  if (n_errors > 0) {
    cli::cli_alert_warning("{.field Errors}: {n_errors} of {n} items")
  } else {
    cli::cli_alert_success("All items completed successfully")
  }

  # Show first few results
  if (n > 0 && n <= 3) {
    cli::cli_text("{.field Outputs}:")
    for (i in seq_len(n)) {
      output <- x[[i]]$output
      if (is.character(output)) {
        cli::cli_text(
          "  [{i}] {substr(output, 1, 50)}{if (nchar(output) > 50) '...' else ''}"
        )
      } else if (is.list(output)) {
        cli::cli_text("  [{i}] <list> with {length(output)} elements")
      } else {
        cli::cli_text("  [{i}] <{class(output)[1]}>")
      }
    }
  } else if (n > 3) {
    cli::cli_text("{.field First 3 outputs}:")
    for (i in 1:3) {
      output <- x[[i]]$output
      if (is.character(output)) {
        cli::cli_text(
          "  [{i}] {substr(output, 1, 50)}{if (nchar(output) > 50) '...' else ''}"
        )
      } else if (is.list(output)) {
        cli::cli_text("  [{i}] <list> with {length(output)} elements")
      } else {
        cli::cli_text("  [{i}] <{class(output)[1]}>")
      }
    }
    cli::cli_text("  ... and {n - 3} more")
  }

  invisible(x)
}
