#' Recursive Language Model (RLM) module
#'
#' @description
#' A module that explores its inputs with model-written R code. Documented
#' with [rlm_module()].
#'
#' @name module-rlm
#' @noRd
NULL

#' Create an RLM module that explores its inputs with R code
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' `rlm_module()` creates a recursive language model (RLM) module for inputs
#' whose useful evidence is too large, irregular or unpredictable to fit in one
#' prompt. The inputs stay in an R session. In each step the model writes R
#' code to inspect them, the runner executes it, and the model decides what to
#' look at next, until it submits an answer. [rlm()] runs a one-off
#' investigation.
#'
#' Use RLM when the inspection path is not known in advance. Use ordinary R
#' once that path is stable, or [flex()] when labeled examples should discover
#' a reusable implementation.
#'
#' @details
#' ## What the generated code can use
#'
#' Each input is available under `.context`. Besides ordinary R, the code can
#' call:
#'
#' * `SUBMIT(...)` to finish with the output values, by position or by name.
#' * `peek_chars(var, start, end)` to look at character positions in a logical
#'   document. Ranges are one-based and inclusive, and character vectors are
#'   joined with a line feed.
#' * `peek_lines(var, start, end)` to look at complete lines in a logical
#'   document. Ranges are one-based and inclusive, and character vectors are
#'   joined with a line feed.
#' * `peek(var, start, end)` for the legacy scalar-string or vector-element
#'   behavior.
#' * `search(var, pattern)` to find matching strings. Set `locations = TRUE`
#'   to get a data frame with `match`, one-based `line`, one-based inclusive
#'   character positions `start` and `end`, and a zero-based UTF-8
#'   `byte_offset`. A zero-width match has `end = start - 1`.
#' * `llm_query(query, context_slice)` and
#'   `llm_query_batched(queries, slices)` to ask a model a sub-question and
#'   get the answer back as a value. These count against `max_llm_calls`.
#' * The functions supplied in `tools`.
#'
#' A query slice may be a text string or an ordered list of records such as
#' `list(list(type = "text", text = "..."), list(type = "image_url",
#' url = "https://example.com/image.png", detail = "auto"))`. Inline images use
#' `type = "image_base64"`, an image MIME type, and base64 data up to 524,288
#' bytes. Image URLs must use HTTPS, omit user info, and be at most 2,048 bytes;
#' local paths and PDF records are unsupported. The managed
#' `mcp_repl_runner()` control frame defaults to 3,000 bytes, so inline data
#' must also fit that transport limit. These JSON-native records work without
#' ellmer in the guest process.
#'
#' Sub-queries and tools run in the host R process, not in the runner: the
#' generated code pauses, dsprrr handles the request, and the code is replayed
#' with the response. Variables persist across steps within one call, so the
#' runner's `policy()` must declare `persistent = TRUE`. Invalid submissions
#' become errors that the model can repair. If no valid submission is made in
#' `max_iterations` steps, the `extract` predictor makes one final typed
#' attempt.
#'
#' RLM checks string, number, integer, boolean, enum, array and object
#' outputs. Opaque `TypeJsonSchema` outputs are rejected when the module is
#' created, because they cannot be checked in the repair loop.
#'
#' `reasoning_mode` changes the action predictor, not the declared final
#' output. `"rationale"` uses `reasoning` and `code` action
#' fields. `"native"` requests code only and records provider-supplied
#' `ContentThinking` blocks in `get_metadata()` when they are present; the
#' structured metadata also has `native_reasoning_action_indices`, aligned
#' with those blocks. `"plan"` records a concise explicit `plan` with each
#' action. Retrieve native metadata from structured scalar [run()] results.
#' Batch, asynchronous and streaming paths reject native RLMs before execution.
#' A custom `generate_action` module must accept one required string `state`
#' input and return required string fields for the selected mode. Native custom
#' actions also set `config$reasoning_mode = "native"` so provider thinking is
#' captured using the same current-turn contract. The constructor validates
#' these contracts without rewriting the supplied module.
#'
#' ## Runners
#'
#' Supply exactly one of `runner` and `interpreter_factory`. For model-written
#' code, prefer a factory that returns a fresh sandboxed [mcp_repl_runner()].
#' That transport is bounded and works best for compact, JSON-compatible
#' inputs; its default sandbox disables network access but allows writes in
#' the workspace. It needs the suggested mcptools package and Posit's
#' `mcp-repl` executable. For large data frames or other rich R objects,
#' `r_code_runner(persistent = TRUE)` can stage the inputs once, but it runs
#' with your permissions, so use it for trusted input only. `tools` always run
#' in the host process with your permissions.
#'
#' A `runner` you supply is reused and never shut down by dsprrr; a runner from
#' `interpreter_factory` belongs to one call and is shut down when it ends.
#' [run_async()] and isolated [run_dataset()] execution work with a factory;
#' token streaming is unavailable. A direct [run()] call stages each input as
#' one variable, whatever its length. For several investigations, use
#' [run_dataset()] with list-columns for data frames, vectors, lists or other
#' rich values.
#'
#' ## Explicit conversation history
#'
#' A scalar synchronous [run()] can continue an RLM conversation by supplying
#' `.history = conversation_history()` or a history returned by [get_history()].
#' Set `.return_format = "structured"` to retain the next history in result
#' metadata. Every explicit-history call requires `interpreter_factory`; dsprrr
#' starts and shuts down one invocation-owned runner for each call. The factory
#' must return a fresh persistent interpreter. Previous task previews, observed
#' code and output are rendered into both action and fallback prompts as
#' bounded textual evidence. Previous variables and staged objects are not
#' restored, and historical code is not replayed. Context values in the record
#' are the bounded previews that were visible to the model. Histories are
#' sensitive, and a call fails explicitly if appending would exceed the
#' documented portable-history limits. ReAct and RLM histories cannot be mixed;
#' batch, dataset, asynchronous and streaming entrypoints reject explicit
#' history.
#'
#' ## Optimization and traces
#'
#' The `generate_action` and `extract` predictors appear in [named_modules()],
#' so [GEPA()] can tune them and [MIPROv2()] can tune their instructions (with
#' `max_bootstrapped_demos = 0L`). [BootstrapFewShot()] and [LabeledFewShot()]
#' reject programs that contain an RLM.
#'
#' The model sees at most `max_output_chars` characters of each execution
#' result, as a head-and-tail excerpt, and that view is kept in the returned
#' trajectory. Traces keep hashes and sizes of the inputs, not their values.
#' Structured metadata counts action, recursive and extraction calls
#' separately from verified provider calls. A cache hit counts as zero provider
#' calls, and totals are `NA` when any provider turn cannot be verified.
#'
#' @param signature A [signature()] object or a signature string. Outputs must
#'   use explicit string, number, integer, boolean, enum, array or object
#'   types.
#' @param runner A persistent code runner you own, such as
#'   `r_code_runner(persistent = TRUE)`. Its policy must declare
#'   `persistent = TRUE`, and it must not be used by two calls at the same
#'   time.
#' @param interpreter_factory A function with no arguments that returns a
#'   fresh persistent runner for each call, such as
#'   `function() mcp_repl_runner()`.
#' @param max_iterations Integer maximum number of code steps before the
#'   fallback extraction (default `20L`).
#' @param max_llm_calls Integer maximum number of sub-queries (default `50L`).
#'   Use `0L` to disable them.
#' @param max_output_chars Maximum number of characters of each execution
#'   result shown to the model (default `10000L`).
#' @param reasoning_mode How the action predictor handles reasoning:
#'   `"rationale"` (the default) returns a short `reasoning` field,
#'   `"native"` asks for code only and exposes provider-supplied thinking
#'   blocks in structured result metadata when available, and `"plan"` returns
#'   a concise explicit `plan` with the code. Native thinking is not synthesized
#'   when the provider does not return it.
#' @param sub_lm Optional ellmer Chat for sub-queries. `NULL` uses the chat of
#'   the call.
#' @param verbose Whether to print progress (default `FALSE`).
#' @param tools Named list of R functions or ellmer tools that the generated
#'   code can call. They run in the host process with your permissions. The
#'   generated code sends a request that dsprrr checks before calling the
#'   function; arguments are limited to JSON-compatible values (logical,
#'   integer, double, character, `NULL` and nested lists), and one step may
#'   make at most 1,000 tool calls. Tool definitions guide the model, but the
#'   function must still check its arguments.
#' @param config Optional module configuration, such as runtime settings.
#' @param chat Optional ellmer Chat stored on the module.
#' @param generate_action Optional replacement for the predictor that writes
#'   the code (advanced).
#' @param extract Optional replacement for the fallback extraction predictor
#'   (advanced).
#' @param ... Must be empty.
#'
#' @return An RLM module.
#'
#' @export
#' @family program constructors
#' @family code execution
#' @examplesIf rlang::is_installed("callr")
#' # Trusted input only: r_code_runner() runs with your permissions
#' runner <- r_code_runner(persistent = TRUE)
#' analyst <- rlm_module("document, question -> answer", runner = runner)
#' analyst
#' runner$shutdown()
#'
#' \donttest{
#' if (
#'   nzchar(Sys.getenv("OPENAI_API_KEY")) &&
#'     rlang::is_installed("mcptools") &&
#'     nzchar(Sys.which("mcp-repl"))
#' ) {
#'   # A fresh sandboxed session for each call
#'   analyst <- rlm_module(
#'     "document, question -> answer",
#'     interpreter_factory = function() mcp_repl_runner(timeout = 30)
#'   )
#'   run(
#'     analyst,
#'     document = "Owner: team-a\nObligation: rotate keys quarterly",
#'     question = "Which obligations have no owner?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#' }
#' }
rlm_module <- function(
  signature,
  runner = NULL,
  interpreter_factory = NULL,
  max_iterations = 20L,
  max_llm_calls = 50L,
  max_output_chars = 10000L,
  sub_lm = NULL,
  verbose = FALSE,
  tools = list(),
  config = list(),
  chat = NULL,
  generate_action = NULL,
  extract = NULL,
  reasoning_mode = c("rationale", "native", "plan"),
  ...
) {
  reject_partial_argument_matches(sys.call(), sys.function())
  reject_constructor_arguments("rlm_module", ...)

  binding <- normalize_code_runner_binding(
    runner = runner,
    interpreter_factory = interpreter_factory,
    module_name = "RLM"
  )

  # Parse signature if string
  if (is.character(signature)) {
    signature <- signature(signature)
  }

  reasoning <- normalize_rlm_reasoning_config(reasoning_mode, config)
  reasoning_mode <- reasoning$mode
  config <- reasoning$config

  if (!S7::S7_inherits(signature, Signature)) {
    cli::cli_abort(c(
      "signature must be a Signature object or string notation",
      "x" = "You provided: {.cls {class(signature)[1]}}"
    ))
  }

  # Validate before coercion so fractional, vector, infinite, and out-of-range
  # values cannot be silently truncated or converted to NA.
  max_iterations <- normalize_rlm_bound(
    max_iterations,
    "max_iterations",
    minimum = 1L
  )
  max_llm_calls <- normalize_rlm_bound(
    max_llm_calls,
    "max_llm_calls",
    minimum = 0L
  )
  max_output_chars <- normalize_rlm_bound(
    max_output_chars,
    "max_output_chars",
    minimum = 1L
  )

  if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
    cli::cli_abort(
      "{.arg verbose} must be TRUE or FALSE",
      class = "dsprrr_rlm_argument_error"
    )
  }

  validate_rlm_sub_lm(sub_lm)

  validate_rlm_tools(tools)

  mod <- RLMModule$new(
    signature = signature,
    reasoning_mode = reasoning_mode,
    runner = binding$runner,
    interpreter_factory = binding$interpreter_factory,
    max_iterations = max_iterations,
    max_llm_calls = max_llm_calls,
    max_output_chars = max_output_chars,
    sub_lm = sub_lm,
    verbose = verbose,
    tools = tools,
    config = config,
    chat = chat,
    generate_action = generate_action,
    extract = extract
  )
  stamp_module_kind(mod, "rlm")
}


normalize_rlm_reasoning_config <- function(reasoning_mode, config) {
  choices <- c("rationale", "native", "plan")
  mode <- if (identical(reasoning_mode, choices)) {
    "rationale"
  } else {
    validate_rlm_reasoning_mode(reasoning_mode)
  }
  config <- normalize_module_config(config)
  if (!is.null(config$reasoning_mode)) {
    configured_mode <- validate_rlm_reasoning_mode(
      config$reasoning_mode,
      arg = "config$reasoning_mode"
    )
    if (!identical(configured_mode, mode)) {
      cli::cli_abort(
        c(
          "Conflicting RLM reasoning modes",
          "x" = "{.arg reasoning_mode} is {.val {mode}}, but `config$reasoning_mode` is {.val {configured_mode}}."
        ),
        class = "dsprrr_reasoning_mode_error"
      )
    }
  }
  config$reasoning_mode <- mode
  list(mode = mode, config = config)
}


validate_rlm_reasoning_mode <- function(mode, arg = "reasoning_mode") {
  choices <- c("rationale", "native", "plan")
  valid <- is.character(mode) &&
    length(mode) == 1L &&
    !is.na(mode) &&
    mode %in% choices
  if (!valid) {
    message <- if (identical(arg, "reasoning_mode")) {
      "{.arg reasoning_mode} must be one of {.val {choices}}."
    } else {
      "{.code config$reasoning_mode} must be one of {.val {choices}}."
    }
    cli::cli_abort(
      c(
        "Invalid RLM reasoning mode",
        "x" = message
      ),
      class = "dsprrr_reasoning_mode_error"
    )
  }
  mode
}


validate_rlm_sub_lm <- function(sub_lm) {
  if (is.null(sub_lm)) {
    return(invisible(sub_lm))
  }
  if (!is_ellmer_chat(sub_lm)) {
    cli::cli_abort(
      "{.arg sub_lm} must be an ellmer Chat R6 object",
      class = "dsprrr_rlm_sub_lm_error"
    )
  }
  invisible(sub_lm)
}


validate_rlm_output_type <- function(type) {
  if (rlm_type_contains_json_schema(type)) {
    cli::cli_abort(
      c(
        "RLM cannot strictly validate opaque TypeJsonSchema outputs",
        "i" = paste(
          "Use ellmer type_string(), type_number(), type_integer(),",
          "type_boolean(), type_enum(), type_array(), or type_object()."
        )
      ),
      class = c(
        "dsprrr_rlm_json_schema_unsupported",
        "dsprrr_rlm_signature_error"
      )
    )
  }
  invisible(type)
}


clone_rlm_chat <- function(chat) {
  clone_ellmer_chat(chat, arg = "sub_lm", reset_turns = TRUE)
}


rlm_chat_prompt <- function(chat, prompt) {
  content <- if (is.list(prompt)) prompt else list(prompt)
  do.call(chat$chat, content)
}

rlm_chat_prompt_async <- function(chat, prompt) {
  chat_async <- tryCatch(chat[["chat_async"]], error = function(e) NULL)
  if (!is.function(chat_async)) {
    return(promises::promise_resolve(rlm_chat_prompt(chat, prompt)))
  }
  content <- if (is.list(prompt)) prompt else list(prompt)
  res <- do.call(chat_async, content)
  if (inherits(res, "promise")) res else promises::promise_resolve(res)
}


new_rlm_action_module <- function(reasoning_mode = "rationale") {
  reasoning_mode <- validate_rlm_reasoning_mode(reasoning_mode)
  properties <- switch(
    reasoning_mode,
    rationale = list(
      reasoning = ellmer::type_string(
        description = "Brief rationale for the next operation"
      ),
      code = ellmer::type_string(
        description = "One non-empty R expression or block to execute"
      )
    ),
    native = list(
      code = ellmer::type_string(
        description = "One non-empty R expression or block to execute"
      )
    ),
    plan = list(
      plan = ellmer::type_string(
        description = "A concise high-level plan for this operation"
      ),
      code = ellmer::type_string(
        description = "One non-empty R expression or block to execute"
      )
    )
  )
  config <- if (identical(reasoning_mode, "native")) {
    list(reasoning_mode = "native")
  } else {
    list()
  }
  action_instructions <- c(
    "Choose the next useful R operation for an iterative investigation.",
    "Use the supplied state as the complete source of task and trajectory context."
  )
  instruction_suffix <- switch(
    reasoning_mode,
    rationale = NULL,
    native = "Return code only; provider reasoning is recorded as metadata when available.",
    plan = "Include a concise high-level plan with the code."
  )
  if (!is.null(instruction_suffix)) {
    action_instructions <- c(action_instructions, instruction_suffix)
  }

  PredictModule$new(
    signature = signature(
      inputs = list(input(
        "state",
        type = ellmer::type_string(),
        description = "RLM task, available variables, and prior REPL trajectory"
      )),
      output_type = do.call(ellmer::type_object, properties),
      instructions = paste(action_instructions, collapse = " ")
    ),
    config = config
  )
}


new_rlm_extract_module <- function(output_type) {
  PredictModule$new(
    signature = signature(
      inputs = list(input(
        "state",
        type = ellmer::type_string(),
        description = "Original task and bounded RLM trajectory"
      )),
      output_type = output_type,
      instructions = paste(
        "Return the best supported typed answer from the trajectory.",
        "Do not invent evidence that the RLM did not observe."
      )
    )
  )
}


rlm_predictor_abort <- function(predictor, message, class) {
  cli::cli_abort(
    c(
      "RLM {.field {predictor}} predictor has an incompatible signature",
      "x" = message
    ),
    class = c(
      class,
      "dsprrr_rlm_predictor_contract_error",
      "dsprrr_rlm_predictor_error"
    ),
    predictor = predictor
  )
}


rlm_predictor_type_contract <- function(type) {
  required <- tryCatch(isTRUE(type@required), error = function(error) NULL)
  if (is.null(required)) {
    return(NULL)
  }

  if (inherits(type, "ellmer::TypeIgnore")) {
    return(list(kind = "ignore", required = required))
  }
  if (inherits(type, "ellmer::TypeJsonSchema")) {
    return(list(
      kind = "json_schema",
      json = type@json,
      required = required
    ))
  }
  if (inherits(type, "ellmer::TypeBasic")) {
    return(list(
      kind = "basic",
      type = type@type,
      required = required
    ))
  }
  if (inherits(type, "ellmer::TypeEnum")) {
    return(list(
      kind = "enum",
      values = type@values,
      required = required
    ))
  }
  if (inherits(type, "ellmer::TypeArray")) {
    items <- rlm_predictor_type_contract(type@items)
    if (is.null(items)) {
      return(NULL)
    }
    return(list(
      kind = "array",
      items = items,
      required = required
    ))
  }
  if (inherits(type, "ellmer::TypeObject")) {
    properties <- lapply(type@properties, rlm_predictor_type_contract)
    if (any(vapply(properties, is.null, logical(1)))) {
      return(NULL)
    }
    return(list(
      kind = "object",
      properties = properties,
      required = required,
      additional_properties = isTRUE(type@additional_properties)
    ))
  }
  NULL
}


rlm_predictor_required_string <- function(type) {
  inherits(type, "ellmer::TypeBasic") &&
    identical(type@type, "string") &&
    isTRUE(type@required)
}


validate_rlm_predictor_state_input <- function(signature, predictor, class) {
  input_names <- vapply(signature@inputs, `[[`, character(1), "name")
  valid <- length(signature@inputs) == 1L &&
    identical(input_names, "state") &&
    rlm_predictor_required_string(signature@inputs[[1L]]$type)
  if (!valid) {
    rlm_predictor_abort(
      predictor,
      "It must accept exactly one required string input named {.field state}.",
      class
    )
  }
  invisible(signature)
}


validate_rlm_action_predictor <- function(module, reasoning_mode) {
  predictor <- "generate_action"
  class <- "dsprrr_rlm_generate_action_contract_error"
  signature <- tryCatch(module$signature, error = function(error) NULL)
  if (!S7::S7_inherits(signature, Signature)) {
    rlm_predictor_abort(
      predictor,
      "It must expose a dsprrr Signature.",
      class
    )
  }
  validate_rlm_predictor_state_input(signature, predictor, class)

  output_type <- signature@output_type
  expected_fields <- switch(
    reasoning_mode,
    rationale = c("reasoning", "code"),
    native = "code",
    plan = c("plan", "code")
  )
  valid <- inherits(output_type, "ellmer::TypeObject") &&
    isTRUE(output_type@required) &&
    all(expected_fields %in% names(output_type@properties)) &&
    all(vapply(
      output_type@properties[expected_fields],
      rlm_predictor_required_string,
      logical(1)
    ))
  if (identical(reasoning_mode, "rationale")) {
    valid <- valid &&
      !isTRUE(output_type@additional_properties) &&
      identical(names(output_type@properties), expected_fields) &&
      all(vapply(
        output_type@properties,
        rlm_predictor_required_string,
        logical(1)
      ))
  } else {
    valid <- valid && !"reasoning" %in% names(output_type@properties)
  }
  if (!valid) {
    expected_description <- switch(
      reasoning_mode,
      rationale = "exactly the required string fields {.field reasoning} and {.field code}",
      native = "a required string {.field code} field and no {.field reasoning} output field",
      plan = "required string {.field plan} and {.field code} fields"
    )
    rlm_predictor_abort(
      predictor,
      paste("It must return", expected_description, "."),
      class
    )
  }
  configured_mode <- module_reasoning_mode(module)
  if (
    (!is.null(configured_mode) &&
      !identical(configured_mode, reasoning_mode)) ||
      (identical(reasoning_mode, "native") &&
        !identical(configured_mode, "native"))
  ) {
    expected_mode <- if (identical(reasoning_mode, "native")) {
      "{.val native} so provider thinking metadata is captured"
    } else {
      "absent or {.val {reasoning_mode}}"
    }
    rlm_predictor_abort(
      predictor,
      paste0("Its configured reasoning mode must be ", expected_mode, "."),
      class
    )
  }
  invisible(module)
}


validate_rlm_extract_predictor <- function(module, output_type) {
  predictor <- "extract"
  class <- "dsprrr_rlm_extract_contract_error"
  signature <- tryCatch(module$signature, error = function(error) NULL)
  if (!S7::S7_inherits(signature, Signature)) {
    rlm_predictor_abort(
      predictor,
      "It must expose a dsprrr Signature.",
      class
    )
  }
  validate_rlm_predictor_state_input(signature, predictor, class)

  actual <- rlm_predictor_type_contract(signature@output_type)
  expected <- rlm_predictor_type_contract(output_type)
  if (is.null(actual) || is.null(expected) || !identical(actual, expected)) {
    rlm_predictor_abort(
      predictor,
      paste(
        "Its output type must equal the RLM output type, including field",
        "structure and required flags. Descriptions may differ."
      ),
      class
    )
  }
  invisible(module)
}


validate_rlm_predictor_children <- function(
  children,
  output_type,
  reasoning_mode = "rationale"
) {
  if (
    !is.list(children) ||
      !identical(names(children), c("generate_action", "extract")) ||
      !inherits(children$generate_action, "Module") ||
      !inherits(children$extract, "Module")
  ) {
    cli::cli_abort(
      "RLM graph children must be named generate_action and extract modules",
      class = c(
        "dsprrr_rlm_predictor_structure_error",
        "dsprrr_rlm_predictor_error"
      )
    )
  }
  validate_rlm_action_predictor(children$generate_action, reasoning_mode)
  validate_rlm_extract_predictor(children$extract, output_type)
  invisible(children)
}


rlm_reserved_tool_names <- function() {
  c(
    ".context",
    "SUBMIT",
    "print",
    "peek",
    "peek_chars",
    "peek_lines",
    "search",
    "llm_query",
    "llm_query_batched"
  )
}

normalize_rlm_bound <- function(value, name, minimum) {
  message <- switch(
    name,
    max_iterations = "max_iterations must be at least 1",
    max_llm_calls = "max_llm_calls must be non-negative",
    max_output_chars = "max_output_chars must be a positive integer",
    paste0(name, " is outside its supported integer range")
  )
  validate_integer_bound(
    value,
    arg = name,
    min = minimum,
    message = message,
    class = "dsprrr_rlm_bounds_error"
  )
}

validate_rlm_tools <- function(tools) {
  if (!is.list(tools)) {
    cli::cli_abort(
      c(
        "tools must be a named list of functions",
        "x" = "You provided: {.cls {class(tools)[1]}}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }
  if (length(tools) == 0L) {
    return(invisible(tools))
  }

  tool_names <- names(tools)
  if (is.null(tool_names)) {
    cli::cli_abort(
      c(
        "tools must be a named list",
        "i" = "Example: {.code tools = list(my_tool = function(...) ...)}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }
  if (
    anyNA(tool_names) ||
      !all(nzchar(tool_names))
  ) {
    cli::cli_abort(
      c(
        "tools must have non-empty, non-missing names",
        "i" = "Example: {.code tools = list(my_tool = function(...) ...)}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }
  if (anyDuplicated(tool_names)) {
    duplicates <- unique(tool_names[duplicated(tool_names)])
    cli::cli_abort(
      c(
        "Tool names must be unique",
        "x" = "Duplicate name{?s}: {.val {duplicates}}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }

  non_functions <- vapply(tools, Negate(is.function), logical(1))
  if (any(non_functions)) {
    bad_names <- tool_names[non_functions]
    cli::cli_abort(
      c(
        "All tools must be functions",
        "x" = "Non-function tool{?s}: {.val {bad_names}}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }

  invalid_names <- tool_names[
    make.names(tool_names) != tool_names |
      tool_names == "..." |
      grepl("^\\.\\.[0-9]+$", tool_names)
  ]
  if (length(invalid_names) > 0L) {
    cli::cli_abort(
      c(
        "Tool names must be valid R identifiers",
        "x" = "Invalid name{?s}: {.val {invalid_names}}",
        "i" = "Names cannot use ellipsis pronouns such as ... or ..1."
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }

  collisions <- intersect(tool_names, rlm_reserved_tool_names())
  if (length(collisions) > 0L) {
    cli::cli_abort(
      c(
        "Tool names conflict with built-in RLM tools",
        "x" = "Reserved name{?s}: {.val {collisions}}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }

  internal_collisions <- tool_names[grepl("^\\.rlm_", tool_names)]
  if (length(internal_collisions) > 0L) {
    cli::cli_abort(
      c(
        "Tool names conflict with internal RLM bindings",
        "x" = "Internal name{?s}: {.val {internal_collisions}}"
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }

  base_collisions <- intersect(tool_names, ls(baseenv(), all.names = TRUE))
  if (length(base_collisions) > 0L) {
    cli::cli_abort(
      c(
        "Tool names must not mask base R functions",
        "x" = "Base name{?s}: {.val {base_collisions}}",
        "i" = "Use a domain-specific tool name instead."
      ),
      class = "dsprrr_rlm_tools_error"
    )
  }

  invisible(tools)
}


format_rlm_tool_contract <- function(tool, name) {
  description <- NULL
  argument_text <- NULL

  if (inherits(tool, "ellmer::ToolDef")) {
    description <- tool@description
    properties <- tool@arguments@properties
    if (length(properties) > 0L) {
      argument_text <- vapply(
        names(properties),
        function(argument) {
          spec <- properties[[argument]]
          required <- if (isTRUE(spec@required)) "" else " = NULL"
          paste0(argument, ": ", format_ellmer_type(spec), required)
        },
        character(1)
      )
    }
  }

  if (is.null(argument_text)) {
    fmls <- formals(tool)
    if (!is.null(fmls)) {
      missing_defaults <- vapply(fmls, rlang::is_missing, logical(1))
      argument_text <- vapply(
        names(fmls),
        function(argument) {
          if (isTRUE(missing_defaults[[argument]])) {
            argument
          } else {
            paste0(argument, " = <default>")
          }
        },
        character(1)
      )
    }
    description <- attr(tool, "description", exact = TRUE) %||% description
  }

  signature_text <- paste0(
    name,
    "(",
    paste(argument_text %||% character(), collapse = ", "),
    ")"
  )
  if (
    is.character(description) &&
      length(description) == 1L &&
      !is.na(description) &&
      nzchar(description)
  ) {
    paste0("- `", signature_text, "`: ", description)
  } else {
    paste0("- `", signature_text, "`: User-defined host tool")
  }
}

normalize_rlm_sub_lm_text <- function(response) {
  text <- if (is.character(response)) {
    response
  } else if (inherits(response, "S7_object")) {
    tryCatch(response@text, error = function(e) NULL)
  } else if (is.list(response) && !is.null(response$text)) {
    response$text
  } else {
    NULL
  }
  if (
    !is.character(text) ||
      length(text) != 1L ||
      is.na(text) ||
      !nzchar(text)
  ) {
    cli::cli_abort(
      c(
        "Recursive sub-LM returned an invalid response",
        "i" = "Expected one non-empty text response, got {.cls {class(response)[1]}}."
      ),
      class = "dsprrr_rlm_sub_lm_response_error"
    )
  }
  as.character(text)
}


is_rlm_provider_error <- function(error) {
  inherits(
    error,
    c(
      "httr2_error",
      "httr2_failure",
      "ellmer_error",
      "ellmer::LMError",
      "dsprrr_rlm_provider_error"
    )
  )
}


#' RLM Module R6 Class
#'
#' @description
#' R6 class implementing the Recursive Language Model pattern: LLM-driven
#' REPL exploration of context with programmatic tools.
#'
#' @keywords internal
#' @noRd
RLMModule <- R6::R6Class(
  "RLMModule",
  inherit = Module,
  public = list(
    #' @field runner Code runner for code execution
    runner = NULL,

    #' @field interpreter_factory Factory for an invocation-owned code runner
    interpreter_factory = NULL,

    #' @field max_iterations Maximum REPL iterations before fallback
    max_iterations = NULL,

    #' @field max_llm_calls Maximum recursive LLM calls
    max_llm_calls = NULL,

    #' @field max_output_chars Maximum output size per execution
    max_output_chars = NULL,

    #' @field sub_lm Optional LLM for recursive queries
    sub_lm = NULL,

    #' @field verbose Whether to print execution progress
    verbose = NULL,

    #' @field tools User-defined REPL tools
    tools = NULL,

    #' @field generate_action Optimizable predictor for the next R operation
    generate_action = NULL,

    #' @field extract Optimizable predictor for typed fallback extraction
    extract = NULL,

    #' @description
    #' Initialize an RLMModule
    #'
    #' @param signature Signature object defining inputs/outputs
    #' @param runner Code runner for code execution
    #' @param max_iterations Maximum REPL iterations
    #' @param max_llm_calls Maximum recursive LLM calls
    #' @param max_output_chars Maximum output size
    #' @param reasoning_mode How the action predictor handles reasoning
    #' @param sub_lm Optional LLM for recursive queries
    #' @param verbose Whether to print progress
    #' @param tools User-defined tools
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    #' @param interpreter_factory Optional zero-argument invocation-owned runner
    #'   factory. Supply exactly one of this and `runner`.
    initialize = function(
      signature,
      runner = NULL,
      max_iterations = 20L,
      max_llm_calls = 50L,
      max_output_chars = 10000L,
      sub_lm = NULL,
      verbose = FALSE,
      tools = list(),
      config = list(),
      chat = NULL,
      interpreter_factory = NULL,
      generate_action = NULL,
      extract = NULL,
      reasoning_mode = c("rationale", "native", "plan")
    ) {
      reasoning <- normalize_rlm_reasoning_config(reasoning_mode, config)
      reasoning_mode <- reasoning$mode
      config <- reasoning$config

      binding <- normalize_code_runner_binding(
        runner = runner,
        interpreter_factory = interpreter_factory,
        module_name = "RLM"
      )
      if (!S7::S7_inherits(signature, Signature)) {
        cli::cli_abort(
          "{.arg signature} must be a Signature object",
          class = "dsprrr_rlm_signature_error"
        )
      }
      validate_rlm_output_type(signature@output_type)
      signature_inputs <- vapply(
        signature@inputs,
        function(input) input$name,
        character(1)
      )
      if (anyDuplicated(signature_inputs)) {
        duplicates <- unique(signature_inputs[duplicated(signature_inputs)])
        cli::cli_abort(
          c(
            "RLM signature input names must be unique",
            "x" = "Duplicate name{?s}: {.field {duplicates}}"
          ),
          class = "dsprrr_rlm_signature_error"
        )
      }
      reserved_replay_fields <- c(
        rlm_control_replay_field(),
        rlm_host_tool_replay_field(),
        rlm_query_replay_field()
      )
      if (any(reserved_replay_fields %in% signature_inputs)) {
        reserved <- intersect(reserved_replay_fields, signature_inputs)
        cli::cli_abort(
          "RLM signature input {.field {reserved}} is reserved for bridge replay",
          class = "dsprrr_rlm_signature_error"
        )
      }
      validate_rlm_tools(tools)
      max_iterations <- normalize_rlm_bound(
        max_iterations,
        "max_iterations",
        minimum = 1L
      )
      max_llm_calls <- normalize_rlm_bound(
        max_llm_calls,
        "max_llm_calls",
        minimum = 0L
      )
      max_output_chars <- normalize_rlm_bound(
        max_output_chars,
        "max_output_chars",
        minimum = 1L
      )
      if (!is.logical(verbose) || length(verbose) != 1L || is.na(verbose)) {
        cli::cli_abort(
          "{.arg verbose} must be TRUE or FALSE",
          class = "dsprrr_rlm_argument_error"
        )
      }
      validate_rlm_sub_lm(sub_lm)
      generate_action <- generate_action %||%
        new_rlm_action_module(
          reasoning_mode
        )
      extract <- extract %||% new_rlm_extract_module(signature@output_type)
      validate_rlm_predictor_children(
        list(generate_action = generate_action, extract = extract),
        signature@output_type,
        reasoning_mode = reasoning_mode
      )
      super$initialize(
        signature = signature,
        config = config,
        chat = chat
      )

      self$runner <- binding$runner
      self$interpreter_factory <- binding$interpreter_factory
      self$max_iterations <- max_iterations
      self$max_llm_calls <- max_llm_calls
      self$max_output_chars <- max_output_chars
      self$sub_lm <- sub_lm
      self$verbose <- verbose
      self$tools <- tools
      self$generate_action <- generate_action
      self$extract <- extract

      # Store REPL history per execution
      self$state$repl_history <- list()
      self$state$trace_sequence <- 0
    },

    #' @description
    #' Execute the RLM workflow
    #'
    #' @param batch Named list or data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Logical or `NULL`. Per-call structured-response cache control
    #' @param ... Additional arguments
    #' @return Tibble with output, chat, metadata columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      .history = NULL,
      ...
    ) {
      prepared <- rlm_prepare_invocation_phase(
        module = self,
        batch = batch,
        .llm = .llm,
        .cache = .cache,
        .history = .history
      )
      with_code_runner_lease(
        self$runner,
        self$interpreter_factory,
        "RLM",
        function(runner, lease) {
          start_time <- Sys.time()
          session <- rlm_prepare_runner(runner, lease, prepared$inputs)
          session_state_id <- paste0(".dsprrr_rlm_state_", rlm_control_nonce())
          if (!isTRUE(lease$owned)) {
            on.exit(
              private$cleanup_invocation_state(runner, session_state_id),
              add = TRUE
            )
          }
          operations <- list(
            describe_context = private$describe_context,
            build_system_prompt = private$build_system_prompt,
            build_iteration_prompt = private$build_iteration_prompt,
            get_code_response = private$get_code_response,
            execute_with_rlm_tools = private$execute_with_rlm_tools,
            compact_action_metadata = private$compact_action_metadata,
            extract_fallback = private$extract_fallback,
            build_output = private$build_output,
            summarize_action_usage = private$summarize_action_usage,
            metadata_provider_calls = private$metadata_provider_calls,
            summarize_provider_calls = private$summarize_provider_calls,
            sum_provider_call_counts = private$sum_provider_call_counts,
            summarize_trace_inputs = private$summarize_trace_inputs,
            append_bounded_trace = private$append_bounded_trace,
            rlm_model_name = private$rlm_model_name,
            aggregate_native_reasoning = private$aggregate_native_reasoning
          )
          execution <- rlm_execute_invocation_phase(
            module = self,
            prepared = prepared,
            runner = runner,
            lease = lease,
            operations = operations,
            session = session,
            session_state_id = session_state_id,
            start_time = start_time,
            trace = trace
          )
          rlm_finalize_invocation_phase(
            module = self,
            prepared = prepared,
            execution = execution,
            operations = operations,
            trace = trace
          )
        }
      )
    },

    #' @description
    #' Execute the RLM workflow asynchronously using native promises
    #'
    #' @param batch Named list or data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Logical or `NULL`. Per-call structured-response cache control
    #' @param .history Optional portable RLM conversation history
    #' @param ... Additional arguments
    #' @return A promise resolving to a tibble with output, chat, metadata columns
    forward_async = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      .history = NULL,
      ...
    ) {
      rlang::check_installed("promises", reason = "for asynchronous execution")
      dots <- list(...)
      trace_fields <- dots$.trace_fields %||% NULL
      prepared <- rlm_prepare_invocation_phase(
        module = self,
        batch = batch,
        .llm = .llm,
        .cache = .cache,
        .history = .history
      )
      if (
        inherits(self$generate_action, "PredictModule") ||
          inherits(self$extract, "PredictModule")
      ) {
        assert_async_chat_method_supported(prepared$base_llm)
      }
      lease <- acquire_code_runner(
        self$runner,
        self$interpreter_factory,
        "RLM"
      )
      lease_closed <- new.env(parent = emptyenv())
      lease_closed$done <- FALSE
      session_state_id <- paste0(".dsprrr_rlm_state_", rlm_control_nonce())

      teardown <- function(strict = TRUE) {
        if (isTRUE(lease_closed$done)) {
          return(invisible(NULL))
        }
        lease_closed$done <- TRUE
        if (!isTRUE(lease$owned)) {
          private$cleanup_invocation_state(lease$runner, session_state_id)
        }
        close_error <- close_code_runner_lease(lease)
        if (isTRUE(strict) && inherits(close_error, "condition")) {
          cli::cli_abort(
            "RLM could not shut down its invocation-owned interpreter",
            parent = close_error,
            class = "dsprrr_interpreter_close_error"
          )
        }
        close_error
      }

      handed_to_promise <- FALSE
      on.exit(
        if (!handed_to_promise) {
          tryCatch(teardown(strict = FALSE), error = function(e) NULL)
        },
        add = TRUE
      )

      start_time <- Sys.time()
      session <- rlm_prepare_runner(lease$runner, lease, prepared$inputs)
      operations <- list(
        describe_context = private$describe_context,
        build_system_prompt = private$build_system_prompt,
        build_iteration_prompt = private$build_iteration_prompt,
        get_code_response_async = private$get_code_response_async,
        execute_with_rlm_tools = private$execute_with_rlm_tools,
        execute_with_rlm_tools_async = private$execute_with_rlm_tools_async,
        compact_action_metadata = private$compact_action_metadata,
        extract_fallback_async = private$extract_fallback_async,
        build_output = private$build_output,
        summarize_action_usage = private$summarize_action_usage,
        metadata_provider_calls = private$metadata_provider_calls,
        summarize_provider_calls = private$summarize_provider_calls,
        sum_provider_call_counts = private$sum_provider_call_counts,
        summarize_trace_inputs = private$summarize_trace_inputs,
        append_bounded_trace = private$append_bounded_trace,
        rlm_model_name = private$rlm_model_name,
        aggregate_native_reasoning = private$aggregate_native_reasoning
      )

      exec_promise <- rlm_execute_invocation_phase_async(
        module = self,
        prepared = prepared,
        runner = lease$runner,
        lease = lease,
        operations = operations,
        session = session,
        session_state_id = session_state_id,
        start_time = start_time,
        trace = trace
      )

      result_promise <- promises::then(
        exec_promise,
        onFulfilled = function(execution) {
          finalized_ok <- FALSE
          on.exit(
            if (!finalized_ok) {
              tryCatch(teardown(strict = FALSE), error = function(e) NULL)
            },
            add = TRUE
          )
          res <- tryCatch(
            rlm_finalize_invocation_phase(
              module = self,
              prepared = prepared,
              execution = execution,
              operations = operations,
              trace = trace,
              backend = "async",
              trace_fields = trace_fields
            ),
            error = function(error) {
              close_error <- tryCatch(
                teardown(strict = FALSE),
                error = identity
              )
              if (inherits(close_error, "condition")) {
                attr(error, "dsprrr_interpreter_close_error") <- close_error
              }
              resignal_condition(error)
            }
          )
          teardown(strict = TRUE)
          finalized_ok <- TRUE
          res
        },
        onRejected = function(error) {
          close_error <- tryCatch(
            teardown(strict = FALSE),
            error = identity
          )
          if (inherits(close_error, "condition")) {
            attr(error, "dsprrr_interpreter_close_error") <- close_error
          }
          resignal_condition(error)
        }
      )
      handed_to_promise <- TRUE
      result_promise
    },

    #' @description
    #' Get REPL history for inspection
    #' @return List of REPL execution records
    get_repl_history = function() {
      self$state$repl_history
    },

    #' @description
    #' Create a fresh copy of this module
    #' @return New RLMModule with same settings
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        RLMModule$new(
          signature = self$signature,
          reasoning_mode = module_reasoning_mode(self),
          runner = self$runner,
          interpreter_factory = self$interpreter_factory,
          max_iterations = self$max_iterations,
          max_llm_calls = self$max_llm_calls,
          max_output_chars = self$max_output_chars,
          sub_lm = self$sub_lm,
          verbose = self$verbose,
          tools = self$tools,
          config = self$config,
          chat = self$chat,
          generate_action = self$generate_action$reset_copy(),
          extract = self$extract$reset_copy()
        )
      )
    },

    #' @description
    #' Create a deep copy while preserving the configured runtime source
    #' @return New RLMModule with copied state
    deepcopy = function() {
      copied <- RLMModule$new(
        signature = self$signature,
        reasoning_mode = module_reasoning_mode(self),
        runner = self$runner,
        max_iterations = self$max_iterations,
        max_llm_calls = self$max_llm_calls,
        max_output_chars = self$max_output_chars,
        sub_lm = self$sub_lm,
        verbose = self$verbose,
        tools = self$tools,
        config = lapply(self$config, identity),
        chat = self$chat,
        interpreter_factory = self$interpreter_factory,
        generate_action = self$generate_action$deepcopy(),
        extract = self$extract$deepcopy()
      )
      copied$state <- lapply(self$state, identity)
      artifact_copy_runtime(self, copied)
    },

    #' @description
    #' Expose the action and extraction predictors to graph optimizers
    #' @return Named list of child modules
    graph_children = function() {
      list(
        generate_action = self$generate_action,
        extract = self$extract
      )
    },

    #' @description
    #' Replace the action and extraction predictors
    #' @param children Named child-module list
    #' @return The module, invisibly
    set_graph_children = function(children) {
      self$validate_graph_children(children)
      self$generate_action <- children$generate_action
      self$extract <- children$extract
      invisible(self)
    },

    #' @description
    #' Validate replacement RLM predictor children
    #' @param children Named child-module list
    #' @return The children, invisibly
    validate_graph_children = function(children) {
      validate_rlm_predictor_children(
        children,
        self$signature@output_type,
        reasoning_mode = module_reasoning_mode(self)
      )
    },

    #' @description
    #' Print method for RLMModule
    print = function() {
      # Format signature
      input_names <- vapply(
        self$signature@inputs,
        function(x) x$name,
        character(1)
      )
      sig_str <- paste0(
        paste(input_names, collapse = ", "),
        " -> ",
        private$get_output_names()
      )

      cli::cli_h3("RLMModule")
      cli::cli_bullets(c(
        "*" = "Signature: {sig_str}",
        "*" = "Max iterations: {.val {self$max_iterations}}",
        "*" = "Max LLM calls: {.val {self$max_llm_calls}}",
        "*" = "Runner: {code_runner_binding_label(self$runner, self$interpreter_factory)}",
        "*" = "Recursive queries: {.val {if (self$max_llm_calls == 0L) 'disabled' else if (is.null(self$sub_lm)) 'outer LM' else 'separate sub-LM'}}",
        "*" = "Custom tools: {.val {length(self$tools)}}"
      ))
      invisible(self)
    }
  ),

  private = list(
    #' Remove invocation-private state from a reusable caller-owned runner
    cleanup_invocation_state = function(runner, session_state_id) {
      state_name <- encodeString(session_state_id, quote = "\"")
      cleanup_code <- paste0(
        "base::local({\n",
        "  .root <- base::parent.env(base::environment())\n",
        "  if (base::exists(",
        state_name,
        ", envir = .root, inherits = FALSE)) {\n",
        "    base::rm(list = ",
        state_name,
        ", envir = .root)\n",
        "  }\n",
        "  base::invisible(TRUE)\n",
        "})"
      )

      cleanup_error <- tryCatch(
        {
          result <- runner$execute(cleanup_code, context = list())
          if (!isTRUE(result$success)) {
            stop(result$error %||% "runner rejected invocation cleanup")
          }
          release_context <- tryCatch(
            runner[["release_context"]],
            error = function(e) NULL
          )
          if (is.function(release_context)) {
            release_context()
          }
          NULL
        },
        interrupt = function(e) e,
        error = function(e) e
      )
      if (inherits(cleanup_error, "condition")) {
        cli::cli_warn(
          c(
            "RLM could not fully clear its caller-owned interpreter state",
            "x" = conditionMessage(cleanup_error),
            "i" = "Reset or shut down the runner before reusing it."
          ),
          class = "dsprrr_rlm_cleanup_warning"
        )
      }
      invisible(NULL)
    },

    #' Get output field names from signature for display
    get_output_names = function() {
      paste(private$get_output_field_names(), collapse = ", ")
    },

    #' Get output field specs from signature
    get_output_specs = function() {
      output_type <- self$signature@output_type
      if (S7::prop_exists(output_type, "properties")) {
        props <- output_type@properties
        props <- props[
          !vapply(
            props,
            inherits,
            logical(1),
            what = "ellmer::TypeIgnore"
          )
        ]
        return(props)
      }
      if (inherits(output_type, "ellmer::TypeIgnore")) {
        return(list())
      }
      list(answer = output_type)
    },

    #' Get required output field names from signature
    get_required_output_field_names = function() {
      specs <- private$get_output_specs()
      names(specs)[vapply(
        specs,
        function(spec) {
          tryCatch(isTRUE(spec@required), error = function(e) TRUE)
        },
        logical(1)
      )]
    },

    #' Get output field names from signature
    get_output_field_names = function() {
      names(private$get_output_specs())
    },

    #' Preview one context value without embedding the full object
    preview_context_value = function(value) {
      text <- if (is.character(value) && length(value) == 1L) {
        value
      } else {
        paste(
          utils::capture.output(utils::str(value, max.level = 1L)),
          collapse = " "
        )
      }
      rlm_format_excerpt(text, max_chars = 1000L)
    },

    #' Describe context variables for the system prompt
    describe_context = function(inputs) {
      if (length(inputs) == 0) {
        return("No context variables available.")
      }

      descriptions <- vapply(
        names(inputs),
        function(name) {
          val <- inputs[[name]]
          input_index <- match(
            name,
            vapply(
              self$signature@inputs,
              function(spec) spec$name,
              character(1)
            )
          )
          input_spec <- self$signature@inputs[[input_index]]
          type_str <- class(val)[1]
          size_str <- if (is.character(val)) {
            total_chars <- sum(nchar(val))
            paste0(total_chars, " characters")
          } else if (is.data.frame(val)) {
            paste0(nrow(val), " rows x ", ncol(val), " cols")
          } else if (is.list(val) || is.vector(val)) {
            paste0(length(val), " elements")
          } else {
            "1 object"
          }

          preview <- private$preview_context_value(val)
          declared <- format_ellmer_type(input_spec$type, verbose = TRUE)
          description <- input_spec$description %||% ""

          paste0(
            "- `.context$",
            name,
            "` (",
            type_str,
            ", ",
            size_str,
            "; declared ",
            declared,
            ")",
            if (nzchar(description)) paste0(" - ", description) else "",
            "\n",
            "  Preview: ",
            preview
          )
        },
        character(1)
      )

      paste(descriptions, collapse = "\n\n")
    },

    #' Build the system prompt for RLM
    build_system_prompt = function(
      context_desc,
      has_sub_lm = TRUE,
      prior_context = ""
    ) {
      output_fields <- private$get_output_field_names()
      output_specs <- private$get_output_specs()
      required_fields <- private$get_required_output_field_names()
      submit_usage <- if (length(required_fields) == 0L) {
        "SUBMIT()"
      } else {
        paste0(
          "SUBMIT(",
          paste0(required_fields, " = ...", collapse = ", "),
          ")"
        )
      }

      # Build tool descriptions
      tool_desc <- c(
        paste0(
          "- `",
          submit_usage,
          "`: Submit final output field values and terminate"
        ),
        paste0(
          "- `peek_chars(var, start = 1, end = 1000)`: View character positions",
          " in the logical document (one-based, inclusive; character vectors",
          " join with LF)"
        ),
        paste0(
          "- `peek_lines(var, start = 1, end = 100)`: View complete lines",
          " in the logical document (one-based, inclusive; character vectors",
          " join with LF)"
        ),
        paste0(
          "- `peek(var, start = 1, end = 1000)`: Legacy helper; it views",
          " characters for scalar strings and elements for vectors"
        ),
        paste(
          "- `search(var, pattern, ignore_case = FALSE)`: Regex matches.",
          "Set locations = TRUE for a table with match, line, start, end",
          "(1-based lines and inclusive character positions) and byte_offset",
          "(0-based UTF-8). Use line with peek_lines() or start/end with peek_chars()."
        )
      )

      if (has_sub_lm) {
        tool_desc <- c(
          tool_desc,
          "- `llm_query(query, context_slice = NULL)`: Ask a sub-question to another LLM",
          "- `llm_query_batched(queries, slices = NULL)`: Batch multiple sub-questions",
          paste0(
            "  A slice may be text or an ordered list of records: ",
            "list(list(type = 'text', text = '...'), ",
            "list(type = 'image_url', url = 'https://...', detail = 'auto'))."
          ),
          paste0(
            "  Inline images use ",
            "list(type = 'image_base64', mime_type = 'image/png', data = '...') ",
            "with at most 524288 base64 bytes. Image URLs must use HTTPS, omit ",
            "user info, and be no more than 2048 bytes; ",
            "local paths and PDF records are unsupported."
          ),
          paste0(
            "  The managed mcp-repl runner defaults to a 3000-byte control-frame ",
            "limit and rejects larger requests."
          )
        )
      }

      if (length(self$tools) > 0) {
        tool_desc <- c(
          tool_desc,
          vapply(
            names(self$tools),
            function(name) format_rlm_tool_contract(self$tools[[name]], name),
            character(1)
          )
        )
      }

      output_contract <- vapply(
        names(output_specs),
        function(name) {
          spec <- output_specs[[name]]
          description <- spec@description %||% ""
          paste0(
            "- `",
            name,
            "`: ",
            format_ellmer_type(spec, verbose = TRUE),
            if (!name %in% required_fields) " (optional)" else "",
            if (nzchar(description)) paste0(" - ", description) else ""
          )
        },
        character(1)
      )

      task_instructions <- self$signature@instructions %||% ""
      if (!nzchar(task_instructions)) {
        task_instructions <- "Answer the declared task using only supported evidence."
      }
      prior_section <- if (nzchar(prior_context)) {
        paste0(
          "## Prior RLM Invocation History\n",
          prior_context,
          "\n\n"
        )
      } else {
        ""
      }

      response_format <- switch(
        module_reasoning_mode(self),
        rationale = paste(
          '- "reasoning": Your thought process for this step',
          '- "code": R code to execute (single string)',
          sep = "\n"
        ),
        native = '- "code": R code to execute (single string)',
        plan = paste(
          '- "plan": A concise high-level plan for this operation',
          '- "code": R code to execute (single string)',
          sep = "\n"
        )
      )

      glue::glue(
        "
You are working in an R REPL environment. Your goal is to answer the query by
writing R code to explore and analyze the provided context.

## Task
{task_instructions}

{prior_section}## Available Variables
{context_desc}

## Declared Output
{paste(output_contract, collapse = '
')}

## Available Functions
{paste(tool_desc, collapse = '
')}

## Rules
1. Explore the context programmatically - don't ask to see all content at once
2. Use peek_chars() for bounded character windows and peek_lines() for bounded
   line windows; use legacy peek() only when its scalar/vector behavior is
   intended
3. Use search() to find specific patterns
4. Break complex queries into smaller sub-questions{if (has_sub_lm) ' using llm_query(); it returns a value you can assign and combine' else ''}
5. Call {submit_usage} when you have the final answer
6. You have {self$max_iterations} iterations{if (has_sub_lm) paste0(' and ', self$max_llm_calls, ' LLM calls') else ''}
7. Submitted values must satisfy the declared output types; invalid submissions are returned as repairable errors
8. Keep work before llm_query(), host-tool calls, and SUBMIT() read-only because bridge replay can repeat direct external side effects

## Response Format
Return JSON with:
{response_format}

The code's output will be shown to you. Continue until you call SUBMIT().
"
      )
    },

    #' Render the mode-specific annotation retained for one RLM action
    format_action_annotation = function(action) {
      mode <- module_reasoning_mode(self)
      field <- switch(
        mode,
        rationale = "reasoning",
        native = NULL,
        plan = "plan"
      )
      if (is.null(field) || !field %in% names(action)) {
        return("")
      }
      label <- if (identical(mode, "plan")) "Plan" else "Reasoning"
      value <- action[[field]]
      if (is.null(value)) {
        value <- ""
      }
      paste0(label, ": ", paste(as.character(value), collapse = " "))
    },

    #' Build prompt for a specific iteration
    build_iteration_prompt = function(system_prompt, history, iter) {
      if (iter == 1) {
        # First iteration - just system prompt
        return(system_prompt)
      }

      # Build history context
      history_parts <- vapply(
        history,
        function(h) {
          annotation <- private$format_action_annotation(h)
          glue::glue(
            "
## Iteration {h$iteration}
{annotation}

Code:
```r
{h$code}
```

{if (h$success) 'Output:' else 'Error:'}
{rlm_format_excerpt(h$output, self$max_output_chars)}
{if (h$is_final) '(SUBMIT was called)' else ''}
"
          )
        },
        character(1)
      )

      paste0(
        system_prompt,
        "\n\n## Previous Iterations\n",
        paste(history_parts, collapse = "\n"),
        "\n\n## Next Step\nContinue exploring or call SUBMIT() with your answer."
      )
    },

    #' Validate and normalize a generate_action response
    validate_action_response = function(
      result,
      raw_metadata,
      chat,
      action_llm
    ) {
      reasoning_mode <- module_reasoning_mode(self)
      valid_code <- is.character(result$code) &&
        length(result$code) == 1L &&
        !is.na(result$code) &&
        nzchar(trimws(result$code))
      if (!valid_code) {
        cli::cli_abort(
          c(
            "LLM returned invalid response",
            "i" = "{.field code} must be one non-empty R source string."
          ),
          class = "dsprrr_rlm_action_error"
        )
      }
      if (identical(reasoning_mode, "plan")) {
        valid_plan <- is.character(result$plan) &&
          length(result$plan) == 1L &&
          !is.na(result$plan) &&
          nzchar(trimws(result$plan))
        if (!valid_plan) {
          cli::cli_abort(
            c(
              "LLM returned an invalid RLM action",
              "i" = "{.field plan} must be one non-empty string."
            ),
            class = "dsprrr_rlm_action_error"
          )
        }
      }
      metadata <- private$normalize_predictor_metadata(
        self$generate_action,
        raw_metadata %||% list()
      )
      if (identical(reasoning_mode, "native")) {
        native_reasoning <- metadata$native_reasoning
        if (
          !is.null(native_reasoning) &&
            (!is.list(native_reasoning) ||
              !all(vapply(
                native_reasoning,
                inherits,
                logical(1),
                "ellmer::ContentThinking"
              )))
        ) {
          cli::cli_abort(
            c(
              "Native RLM action metadata is incompatible",
              "x" = "{.field native_reasoning} must be a list of ellmer ContentThinking objects or NULL."
            ),
            class = "dsprrr_rlm_action_metadata_error"
          )
        }
      }

      response <- list()
      if (identical(reasoning_mode, "rationale")) {
        response$reasoning <- result$reasoning %||% ""
      } else if (identical(reasoning_mode, "plan")) {
        response$plan <- result$plan %||% ""
      }
      response$code <- strip_rlm_code_fences(result$code)
      response$metadata <- metadata
      response$chat <- chat %||% action_llm
      response
    },

    #' Get code response from LLM
    get_code_response = function(
      llm,
      prompt,
      trace = TRUE,
      .cache = NULL
    ) {
      action_llm <- clone_rlm_chat(llm)
      action_result <- tryCatch(
        self$generate_action$forward(
          list(state = prompt),
          .llm = action_llm,
          trace = FALSE,
          .cache = .cache
        ),
        error = function(e) {
          cli::cli_abort(
            c(
              "Failed to get code from LLM",
              "x" = "Error: {e$message}"
            ),
            class = "dsprrr_rlm_action_error",
            parent = e
          )
        }
      )
      private$validate_action_response(
        result = action_result$output[[1L]],
        raw_metadata = action_result$metadata[[1L]],
        chat = action_result$chat[[1L]],
        action_llm = action_llm
      )
    },

    #' Get code response asynchronously via native chat_structured_async
    get_code_response_async = function(
      llm,
      prompt,
      trace = TRUE,
      .cache = NULL
    ) {
      action_llm <- clone_rlm_chat(llm)
      pred_promise <- tryCatch(
        rlm_predictor_forward_async(
          predictor = self$generate_action,
          inputs = list(state = prompt),
          llm = action_llm,
          .cache = .cache
        ),
        error = function(e) {
          promises::promise_reject(rlang::error_cnd(
            class = "dsprrr_rlm_action_error",
            message = paste0(
              "Failed to get code from LLM: ",
              conditionMessage(e)
            ),
            parent = e
          ))
        }
      )
      promises::then(
        pred_promise,
        onFulfilled = function(action_res) {
          private$validate_action_response(
            result = action_res$output,
            raw_metadata = action_res$metadata,
            chat = action_res$chat,
            action_llm = action_llm
          )
        },
        onRejected = function(e) {
          if (inherits(e, "dsprrr_rlm_action_error")) {
            resignal_condition(e)
          }
          cli::cli_abort(
            c(
              "Failed to get code from LLM",
              "x" = "Error: {conditionMessage(e)}"
            ),
            class = "dsprrr_rlm_action_error",
            parent = e
          )
        }
      )
    },

    #' Execute code with RLM tools injected
    execute_with_rlm_tools = function(
      code,
      inputs,
      call_counter,
      runner,
      runner_policy,
      sub_lm,
      context_prepared = FALSE,
      session_state_id
    ) {
      code <- strip_rlm_code_fences(code)
      control_nonce <- rlm_control_nonce()

      # Build RLM prelude that defines tools
      rlm_prelude <- create_rlm_prelude(
        max_llm_calls = self$max_llm_calls,
        has_sub_lm = self$max_llm_calls > 0L,
        custom_tools = self$tools,
        output_fields = private$get_output_field_names(),
        required_output_fields = private$get_required_output_field_names(),
        control_nonce = control_nonce,
        control_frame_limit = runner_policy$rlm_control_frame_limit %||% Inf
      )

      state_name <- encodeString(session_state_id, quote = "\"")
      user_code <- encodeString(code, quote = "\"")
      # The managed REPL has a tight request limit. Remove full-line
      # comments and indentation from the generated helpers only. The
      # action and context travel separately and must remain unchanged.
      if (is.finite(runner_policy$rlm_control_frame_limit %||% Inf)) {
        rlm_prelude <- gsub(
          "(?m)^[ \t]*(?:#[^\n]*)?",
          "",
          rlm_prelude,
          perl = TRUE
        )
      }
      prelude_code <- encodeString(rlm_prelude, quote = "\"")

      # Each bridge replay starts from the same RLM assignment state. Ordinary
      # bindings are committed only after the complete block succeeds. Direct
      # external effects are not transactional and can repeat. A non-local
      # restart suspends query, tool, and final controls, so guest tryCatch()
      # cannot continue past a privileged boundary.
      combined_code <- paste0(
        "base::local({\n",
        "  # Replay-isolated RLM user-code bindings\n",
        "  .rlm_root <- base::parent.env(base::environment())\n",
        "  .rlm_state_name <- ",
        state_name,
        "\n",
        "  if (!base::exists(.rlm_state_name, envir = .rlm_root, inherits = FALSE)) {\n",
        "    base::assign(.rlm_state_name, base::new.env(parent = .rlm_root), envir = .rlm_root)\n",
        "  }\n",
        "  .rlm_state <- base::get(.rlm_state_name, envir = .rlm_root, inherits = FALSE)\n",
        "  .rlm_tx <- base::new.env(parent = .rlm_state)\n",
        "  .rlm_tx$.context <- .context\n",
        "  base::eval(base::parse(text = ",
        prelude_code,
        "), envir = .rlm_tx)\n",
        "  .rlm_injected_names <- base::ls(.rlm_tx, all.names = TRUE)\n",
        "  .rlm_step <- base::withRestarts(\n",
        "    {\n",
        "      .rlm_value <- base::eval(base::parse(text = ",
        user_code,
        "), envir = .rlm_tx)\n",
        "      base::list(control = FALSE, value = .rlm_value)\n",
        "    },\n",
        "    .dsprrr_rlm_control = function(frame) {\n",
        "      base::list(control = TRUE, value = frame)\n",
        "    }\n",
        "  )\n",
        "  if (base::isTRUE(.rlm_step$control)) {\n",
        "    .rlm_step$value\n",
        "  } else {\n",
        "    .rlm_names <- base::setdiff(\n",
        "      base::ls(.rlm_tx, all.names = TRUE),\n",
        "      base::c('.context', .rlm_injected_names)\n",
        "    )\n",
        "    for (.rlm_name in .rlm_names) {\n",
        "      base::assign(.rlm_name, base::get(.rlm_name, envir = .rlm_tx, inherits = FALSE), envir = .rlm_state)\n",
        "    }\n",
        "    .rlm_step$value\n",
        "  }\n",
        "})\n"
      )

      # Execute with inputs as context
      control_replay <- list()
      control_max_bytes <- runner_policy$rlm_control_frame_limit %||% NULL
      repeat {
        execution_context <- if (isTRUE(context_prepared)) list() else inputs
        execution_context[[rlm_control_replay_field()]] <- control_replay
        result <- execute_code_runner(
          runner,
          combined_code,
          context = execution_context,
          .control_nonce = control_nonce,
          .control_max_bytes = control_max_bytes
        )

        control_value <- NULL
        control_size_error <- NULL
        for (candidate in list(
          result$result,
          result$stdout,
          result$stderr,
          result$error
        )) {
          if (!isTRUE(result$success) && !is.character(candidate)) {
            next
          }
          decoded <- tryCatch(
            decode_rlm_control(
              candidate,
              control_nonce,
              max_bytes = control_max_bytes
            ),
            dsprrr_rlm_control_frame_size_error = identity
          )
          if (inherits(decoded, "dsprrr_rlm_control_frame_size_error")) {
            control_size_error <- decoded
            break
          }
          if (!is.null(decoded)) {
            control_value <- decoded
            break
          }
        }
        if (!is.null(control_size_error)) {
          message <- conditionMessage(control_size_error)
          return(list(
            success = FALSE,
            is_final = FALSE,
            final_value = NULL,
            formatted_output = paste0("Error: ", message),
            error = message,
            raw_result = result
          ))
        }
        if (
          !is_rlm_host_tool_request(control_value) &&
            !is_rlm_query_request(control_value)
        ) {
          if (is_rlm_final(control_value)) {
            control_index <- attr(
              control_value,
              "rlm_control_index",
              exact = TRUE
            )
            if (!identical(control_index, length(control_replay) + 1L)) {
              cli::cli_abort(
                "RLM final control diverged from the recorded replay sequence",
                class = "dsprrr_rlm_control_error"
              )
            }
          }
          break
        }

        if (!identical(control_value$index, length(control_replay) + 1L)) {
          cli::cli_abort(
            "RLM controls were returned out of replay order",
            class = "dsprrr_rlm_control_error"
          )
        }

        if (is_rlm_query_request(control_value)) {
          request <- control_value
          query_outcome <- private$process_rlm_query(
            request,
            call_counter,
            sub_lm
          )
          control_replay[[length(control_replay) + 1L]] <- list(
            kind = "query",
            request = unclass(request),
            success = query_outcome$success,
            value = query_outcome$value,
            error = query_outcome$error
          )
          next
        }

        tool_calls <- sum(vapply(
          control_replay,
          function(record) identical(record$kind, "host_tool"),
          logical(1)
        ))
        if (tool_calls >= 1000L) {
          cli::cli_abort(
            "RLM exceeded the per-iteration host-tool bridge limit",
            class = "dsprrr_rlm_host_tool_limit_error"
          )
        }
        request <- control_value
        if (!request$name %in% names(self$tools)) {
          cli::cli_abort(
            "RLM requested unknown host tool {.val {request$name}}",
            class = "dsprrr_rlm_host_tool_protocol_error"
          )
        }
        tool_outcome <- tryCatch(
          list(
            success = TRUE,
            value = lifecycle_with_span(
              component_kind = "tool",
              component_name = request$name,
              expr = do.call(self$tools[[request$name]], request$arguments),
              attributes = list(
                tool_name = request$name,
                rlm_host_tool = TRUE
              ),
              payload = list(arguments = request$arguments),
              on_end = function(val) list(payload = list(result = val))
            ),
            error = NULL
          ),
          interrupt = function(condition) resignal_condition(condition),
          error = function(condition) {
            list(
              success = FALSE,
              value = NULL,
              error = conditionMessage(condition)
            )
          }
        )
        control_replay[[length(control_replay) + 1L]] <- c(
          list(kind = "host_tool", request = unclass(request)),
          tool_outcome
        )
      }

      if (!isTRUE(result$success) && !is_rlm_final(control_value)) {
        control_value <- NULL
      }

      # Detect and strictly validate SUBMIT before terminating the loop.
      is_final <- is_rlm_final(control_value)
      final_value <- if (is_final) {
        extract_rlm_final(control_value)
      } else {
        NULL
      }

      if (is_final) {
        validated <- tryCatch(
          list(
            value = private$normalize_final_answer(
              final_value,
              source = "submit"
            ),
            error = NULL
          ),
          error = function(error) list(value = NULL, error = error)
        )
        if (inherits(validated$error, "condition")) {
          message <- conditionMessage(validated$error)
          return(list(
            success = FALSE,
            is_final = FALSE,
            final_value = NULL,
            formatted_output = paste0("Error: ", message),
            error = message,
            raw_result = result
          ))
        }
        final_value <- validated$value
      }

      # Format output for history
      formatted_output <- if (is_final) {
        "[SUBMIT accepted]"
      } else if (result$success) {
        rlm_format_execution_output(result, self$max_output_chars)
      } else {
        paste("Error:", result$error %||% "Unknown error")
      }
      formatted_output <- rlm_format_excerpt(
        formatted_output,
        self$max_output_chars
      )

      list(
        success = is_final || isTRUE(result$success),
        is_final = is_final,
        final_value = final_value,
        formatted_output = formatted_output,
        error = if (is_final) NULL else result$error,
        raw_result = result
      )
    },

    #' Execute code with RLM tools asynchronously without blocking the event loop
    execute_with_rlm_tools_async = function(
      code,
      inputs,
      call_counter,
      runner,
      runner_policy,
      sub_lm,
      context_prepared = FALSE,
      session_state_id
    ) {
      code <- strip_rlm_code_fences(code)
      control_nonce <- rlm_control_nonce()

      rlm_prelude <- create_rlm_prelude(
        max_llm_calls = self$max_llm_calls,
        has_sub_lm = self$max_llm_calls > 0L,
        custom_tools = self$tools,
        output_fields = private$get_output_field_names(),
        required_output_fields = private$get_required_output_field_names(),
        control_nonce = control_nonce,
        control_frame_limit = runner_policy$rlm_control_frame_limit %||% Inf
      )

      state_name <- encodeString(session_state_id, quote = "\"")
      user_code <- encodeString(code, quote = "\"")
      if (is.finite(runner_policy$rlm_control_frame_limit %||% Inf)) {
        rlm_prelude <- gsub(
          "(?m)^[ \t]*(?:#[^\n]*)?",
          "",
          rlm_prelude,
          perl = TRUE
        )
      }
      prelude_code <- encodeString(rlm_prelude, quote = "\"")

      combined_code <- paste0(
        "base::local({\n",
        "  # Replay-isolated RLM user-code bindings\n",
        "  .rlm_root <- base::parent.env(base::environment())\n",
        "  .rlm_state_name <- ",
        state_name,
        "\n",
        "  if (!base::exists(.rlm_state_name, envir = .rlm_root, inherits = FALSE)) {\n",
        "    base::assign(.rlm_state_name, base::new.env(parent = .rlm_root), envir = .rlm_root)\n",
        "  }\n",
        "  .rlm_state <- base::get(.rlm_state_name, envir = .rlm_root, inherits = FALSE)\n",
        "  .rlm_tx <- base::new.env(parent = .rlm_state)\n",
        "  .rlm_tx$.context <- .context\n",
        "  base::eval(base::parse(text = ",
        prelude_code,
        "), envir = .rlm_tx)\n",
        "  .rlm_injected_names <- base::ls(.rlm_tx, all.names = TRUE)\n",
        "  .rlm_step <- base::withRestarts(\n",
        "    {\n",
        "      .rlm_value <- base::eval(base::parse(text = ",
        user_code,
        "), envir = .rlm_tx)\n",
        "      base::list(control = FALSE, value = .rlm_value)\n",
        "    },\n",
        "    .dsprrr_rlm_control = function(frame) {\n",
        "      base::list(control = TRUE, value = frame)\n",
        "    }\n",
        "  )\n",
        "  if (base::isTRUE(.rlm_step$control)) {\n",
        "    .rlm_step$value\n",
        "  } else {\n",
        "    .rlm_names <- base::setdiff(\n",
        "      base::ls(.rlm_tx, all.names = TRUE),\n",
        "      base::c('.context', .rlm_injected_names)\n",
        "    )\n",
        "    for (.rlm_name in .rlm_names) {\n",
        "      base::assign(.rlm_name, base::get(.rlm_name, envir = .rlm_tx, inherits = FALSE), envir = .rlm_state)\n",
        "    }\n",
        "    .rlm_step$value\n",
        "  }\n",
        "})\n"
      )

      replay_state <- new.env(parent = emptyenv())
      replay_state$control_replay <- list()
      control_max_bytes <- runner_policy$rlm_control_frame_limit %||% NULL

      finalize_step <- function(result, control_value) {
        if (!isTRUE(result$success) && !is_rlm_final(control_value)) {
          control_value <- NULL
        }
        is_final <- is_rlm_final(control_value)
        final_value <- if (is_final) {
          extract_rlm_final(control_value)
        } else {
          NULL
        }
        if (is_final) {
          validated <- tryCatch(
            list(
              value = private$normalize_final_answer(
                final_value,
                source = "submit"
              ),
              error = NULL
            ),
            error = function(error) list(value = NULL, error = error)
          )
          if (inherits(validated$error, "condition")) {
            message <- conditionMessage(validated$error)
            return(list(
              success = FALSE,
              is_final = FALSE,
              final_value = NULL,
              formatted_output = paste0("Error: ", message),
              error = message,
              raw_result = result
            ))
          }
          final_value <- validated$value
        }

        formatted_output <- if (is_final) {
          "[SUBMIT accepted]"
        } else if (result$success) {
          rlm_format_execution_output(result, self$max_output_chars)
        } else {
          paste("Error:", result$error %||% "Unknown error")
        }
        formatted_output <- rlm_format_excerpt(
          formatted_output,
          self$max_output_chars
        )

        list(
          success = is_final || isTRUE(result$success),
          is_final = is_final,
          final_value = final_value,
          formatted_output = formatted_output,
          error = if (is_final) NULL else result$error,
          raw_result = result
        )
      }

      run_replay_step <- function() {
        execution_context <- if (isTRUE(context_prepared)) list() else inputs
        execution_context[[rlm_control_replay_field()]] <-
          replay_state$control_replay
        promises::then(
          execute_code_runner_async(
            runner,
            combined_code,
            context = execution_context,
            .control_nonce = control_nonce,
            .control_max_bytes = control_max_bytes
          ),
          function(result) {
            control_value <- NULL
            control_size_error <- NULL
            for (candidate in list(
              result$result,
              result$stdout,
              result$stderr,
              result$error
            )) {
              if (!isTRUE(result$success) && !is.character(candidate)) {
                next
              }
              decoded <- tryCatch(
                decode_rlm_control(
                  candidate,
                  control_nonce,
                  max_bytes = control_max_bytes
                ),
                dsprrr_rlm_control_frame_size_error = identity
              )
              if (inherits(decoded, "dsprrr_rlm_control_frame_size_error")) {
                control_size_error <- decoded
                break
              }
              if (!is.null(decoded)) {
                control_value <- decoded
                break
              }
            }
            if (!is.null(control_size_error)) {
              message <- conditionMessage(control_size_error)
              return(list(
                success = FALSE,
                is_final = FALSE,
                final_value = NULL,
                formatted_output = paste0("Error: ", message),
                error = message,
                raw_result = result
              ))
            }
            if (
              !is_rlm_host_tool_request(control_value) &&
                !is_rlm_query_request(control_value)
            ) {
              if (is_rlm_final(control_value)) {
                control_index <- attr(
                  control_value,
                  "rlm_control_index",
                  exact = TRUE
                )
                if (
                  !identical(
                    control_index,
                    length(replay_state$control_replay) + 1L
                  )
                ) {
                  cli::cli_abort(
                    "RLM final control diverged from the recorded replay sequence",
                    class = "dsprrr_rlm_control_error"
                  )
                }
              }
              return(finalize_step(result, control_value))
            }

            if (
              !identical(
                control_value$index,
                length(replay_state$control_replay) + 1L
              )
            ) {
              cli::cli_abort(
                "RLM controls were returned out of replay order",
                class = "dsprrr_rlm_control_error"
              )
            }

            if (is_rlm_query_request(control_value)) {
              request <- control_value
              return(promises::then(
                rlm_process_query_async(
                  request = request,
                  call_counter = call_counter,
                  sub_lm = sub_lm,
                  max_llm_calls = self$max_llm_calls,
                  max_output_chars = self$max_output_chars
                ),
                function(query_outcome) {
                  replay_state$control_replay[[
                    length(replay_state$control_replay) + 1L
                  ]] <- list(
                    kind = "query",
                    request = unclass(request),
                    success = query_outcome$success,
                    value = query_outcome$value,
                    error = query_outcome$error
                  )
                  run_replay_step()
                }
              ))
            }

            tool_calls <- sum(vapply(
              replay_state$control_replay,
              function(record) identical(record$kind, "host_tool"),
              logical(1)
            ))
            if (tool_calls >= 1000L) {
              cli::cli_abort(
                "RLM exceeded the per-iteration host-tool bridge limit",
                class = "dsprrr_rlm_host_tool_limit_error"
              )
            }
            request <- control_value
            if (!request$name %in% names(self$tools)) {
              cli::cli_abort(
                "RLM requested unknown host tool {.val {request$name}}",
                class = "dsprrr_rlm_host_tool_protocol_error"
              )
            }

            tool_span <- lifecycle_start_span(
              component_kind = "tool",
              component_name = request$name,
              attributes = list(
                tool_name = request$name,
                rlm_host_tool = TRUE
              ),
              payload = list(arguments = request$arguments)
            )
            tool_ctx_token <- dsprrr_context_push(list(
              lifecycle_call_id = tool_span$call_id
            ))
            tool_val <- tryCatch(
              {
                on.exit(dsprrr_context_pop(tool_ctx_token), add = TRUE)
                list(
                  ok = TRUE,
                  value = do.call(self$tools[[request$name]], request$arguments)
                )
              },
              interrupt = function(condition) {
                lifecycle_end_span(tool_span, status = "interrupted")
                resignal_condition(condition)
              },
              error = function(condition) {
                list(ok = FALSE, condition = condition)
              }
            )

            record_and_continue <- function(tool_outcome) {
              replay_state$control_replay[[
                length(replay_state$control_replay) + 1L
              ]] <- c(
                list(kind = "host_tool", request = unclass(request)),
                tool_outcome
              )
              run_replay_step()
            }

            if (isTRUE(tool_val$ok) && inherits(tool_val$value, "promise")) {
              return(promises::then(
                tool_val$value,
                onFulfilled = function(val) {
                  lifecycle_end_span(
                    tool_span,
                    payload = list(result = val)
                  )
                  record_and_continue(list(
                    success = TRUE,
                    value = val,
                    error = NULL
                  ))
                },
                onRejected = function(condition) {
                  lifecycle_error_span(tool_span, error = condition)
                  record_and_continue(list(
                    success = FALSE,
                    value = NULL,
                    error = conditionMessage(condition)
                  ))
                }
              ))
            }

            tool_outcome <- if (isTRUE(tool_val$ok)) {
              lifecycle_end_span(
                tool_span,
                payload = list(result = tool_val$value)
              )
              list(success = TRUE, value = tool_val$value, error = NULL)
            } else {
              lifecycle_error_span(tool_span, error = tool_val$condition)
              list(
                success = FALSE,
                value = NULL,
                error = conditionMessage(tool_val$condition)
              )
            }
            record_and_continue(tool_outcome)
          }
        )
      }

      run_replay_step()
    },

    #' Process an rlm_query request (single or batch)
    #'
    #' @return List with success, formatted_output, error fields
    build_rlm_query_prompt = function(query, context_slice) {
      rlm_build_query_prompt(query, context_slice)
    },

    process_rlm_query = function(request, call_counter, sub_lm) {
      rlm_process_query(
        request = request,
        call_counter = call_counter,
        sub_lm = sub_lm,
        max_llm_calls = self$max_llm_calls,
        max_output_chars = self$max_output_chars
      )
    },

    #' Process batch rlm_query requests
    #'
    #' @return List with success, formatted_output, error fields
    process_rlm_query_batch = function(request, call_counter, sub_lm) {
      rlm_process_query_batch(
        request = request,
        call_counter = call_counter,
        sub_lm = sub_lm,
        max_llm_calls = self$max_llm_calls,
        max_output_chars = self$max_output_chars
      )
    },

    #' Run a batch of sub-LM prompts with bounded parallelism
    run_batched_sub_lm_queries = function(prompts, sub_lm) {
      rlm_run_batched_sub_lm_queries(prompts, sub_lm)
    },

    #' Sequential fallback for batched sub-LM queries
    run_batched_sub_lm_queries_sequential = function(prompts, sub_lm) {
      rlm_run_batched_sub_lm_queries_sequential(prompts, sub_lm)
    },

    #' Extract a text result from ellmer::parallel_chat() output
    extract_parallel_query_result = function(
      turn_or_error,
      index,
      turns_before = NULL
    ) {
      rlm_extract_parallel_query_result(
        turn_or_error = turn_or_error,
        index = index,
        turns_before = turns_before
      )
    },

    #' Determine bounded parallelism for RLM batch calls
    get_rlm_batch_max_active = function(n_queries) {
      rlm_batch_max_active(n_queries)
    },

    #' Build prompt for fallback extraction
    build_fallback_prompt = function(
      inputs,
      history,
      prior_context = "",
      context_desc = NULL
    ) {
      trajectory <- vapply(
        history,
        function(h) {
          annotation <- private$format_action_annotation(h)
          glue::glue(
            "Iteration {h$iteration}:
{annotation}
Code: {h$code}
Output: {rlm_format_excerpt(h$output, max_chars = self$max_output_chars)}"
          )
        },
        character(1)
      )

      input_context <- private$format_inputs_for_prompt(inputs)
      variable_info <- if (is.null(context_desc)) {
        private$describe_context(inputs)
      } else {
        context_desc
      }
      prior_section <- if (nzchar(prior_context)) {
        paste0(
          "## Prior RLM Invocation History\n",
          prior_context,
          "\n\n"
        )
      } else {
        ""
      }

      glue::glue(
        "
The RLM agent ran out of iterations before calling SUBMIT().
Based on the exploration trajectory below, extract the best possible answer.

{prior_section}## Original Task Instructions
{self$signature@instructions}

## Original Query
{input_context}

## Available Variables
{variable_info}

## Exploration Trajectory
{paste(trajectory, collapse = '
---
')}

## Task
Based on the above exploration, provide the final answer to the original query.
Be concise and direct. If the exploration was incomplete, provide the best
answer possible with what was discovered.
"
      )
    },

    #' Extract answer via fallback when max_iterations reached
    extract_fallback = function(
      inputs,
      history,
      llm,
      trace = TRUE,
      .cache = NULL,
      prior_context = "",
      context_desc = NULL
    ) {
      prompt <- private$build_fallback_prompt(
        inputs = inputs,
        history = history,
        prior_context = prior_context,
        context_desc = context_desc
      )

      fallback_result <- tryCatch(
        self$extract$forward(
          list(state = prompt),
          .llm = clone_rlm_chat(llm),
          trace = FALSE,
          .cache = .cache
        ),
        error = function(e) {
          cli::cli_abort(
            c(
              "RLM fallback extraction failed",
              "x" = "{conditionMessage(e)}"
            ),
            class = "dsprrr_rlm_fallback_error",
            parent = e
          )
        }
      )
      value <- private$normalize_final_answer(
        fallback_result$output[[1L]],
        source = "fallback"
      )
      metadata <- private$normalize_predictor_metadata(
        self$extract,
        fallback_result$metadata[[1L]] %||% list()
      )
      list(
        value = value,
        metadata = metadata,
        chat = fallback_result$chat[[1L]] %||% llm
      )
    },

    #' Extract answer asynchronously via fallback when max_iterations reached
    extract_fallback_async = function(
      inputs,
      history,
      llm,
      trace = TRUE,
      .cache = NULL,
      prior_context = "",
      context_desc = NULL
    ) {
      prompt <- private$build_fallback_prompt(
        inputs = inputs,
        history = history,
        prior_context = prior_context,
        context_desc = context_desc
      )
      extract_llm <- clone_rlm_chat(llm)
      pred_promise <- tryCatch(
        rlm_predictor_forward_async(
          predictor = self$extract,
          inputs = list(state = prompt),
          llm = extract_llm,
          .cache = .cache
        ),
        error = function(e) {
          promises::promise_reject(rlang::error_cnd(
            class = "dsprrr_rlm_fallback_error",
            message = paste0(
              "RLM fallback extraction failed: ",
              conditionMessage(e)
            ),
            parent = e
          ))
        }
      )
      promises::then(
        pred_promise,
        onFulfilled = function(fallback_res) {
          value <- private$normalize_final_answer(
            fallback_res$output,
            source = "fallback"
          )
          metadata <- private$normalize_predictor_metadata(
            self$extract,
            fallback_res$metadata %||% list()
          )
          list(
            value = value,
            metadata = metadata,
            chat = fallback_res$chat %||% llm
          )
        },
        onRejected = function(e) {
          if (inherits(e, "dsprrr_rlm_fallback_error")) {
            resignal_condition(e)
          }
          cli::cli_abort(
            c(
              "RLM fallback extraction failed",
              "x" = "{conditionMessage(e)}"
            ),
            class = "dsprrr_rlm_fallback_error",
            parent = e
          )
        }
      )
    },

    #' Format inputs for prompt display
    format_inputs_for_prompt = function(inputs) {
      rlm_format_inputs_for_prompt(inputs)
    },

    #' Summarize context without retaining source values in module state
    summarize_trace_inputs = function(inputs) {
      rlm_summarize_trace_inputs(inputs)
    },

    #' Append one trace while keeping module state bounded
    append_bounded_trace = function(records, record) {
      rlm_append_bounded_trace(records, record)
    },

    #' Aggregate action and fallback usage into the standard result contract
    summarize_action_usage = function(
      history,
      fallback_metadata = NULL,
      recursive_metadata = list()
    ) {
      rlm_summarize_action_usage(
        history = history,
        fallback_metadata = fallback_metadata,
        recursive_metadata = recursive_metadata
      )
    },

    #' Read a verified provider-call count from child metadata
    metadata_provider_calls = function(metadata) {
      rlm_metadata_provider_calls(metadata)
    },

    #' Attach predictor-aware provider accounting before compacting metadata
    normalize_predictor_metadata = function(module, metadata) {
      rlm_normalize_predictor_metadata(module, metadata)
    },

    #' Sum provider-call counts while preserving unknown and overflow states
    sum_provider_call_counts = function(counts) {
      rlm_sum_provider_call_counts(counts)
    },

    #' Sum provider-call evidence from a list of metadata records
    summarize_provider_calls = function(metadata) {
      rlm_summarize_provider_calls(metadata)
    },

    #' Add recursive provider calls or mark the aggregate unknown
    record_recursive_provider_calls = function(call_counter, metadata) {
      rlm_record_recursive_provider_calls(call_counter, metadata)
    },

    #' Keep usage evidence without retaining repeated model-visible prompts
    compact_action_metadata = function(metadata) {
      rlm_compact_action_metadata(metadata)
    },

    #' Flatten provider thinking blocks and retain their action positions
    aggregate_native_reasoning = function(history) {
      rlm_aggregate_native_reasoning(history)
    },

    #' Get a model name without making model metadata mandatory for test doubles
    rlm_model_name = function(llm) {
      rlm_model_name(llm)
    },

    #' Coerce final answer payload into named signature fields
    normalize_final_answer = function(
      answer,
      source = c("submit", "fallback")
    ) {
      rlm_normalize_final_answer(
        answer = answer,
        output_specs = private$get_output_specs(),
        required_fields = private$get_required_output_field_names(),
        source = source
      )
    },

    #' Coerce a value to an ellmer type when practical
    coerce_value_to_type = function(value, type_spec, path = "value") {
      rlm_coerce_value_to_type(
        value = value,
        type_spec = type_spec,
        path = path
      )
    },

    #' Raise one consistent recoverable output-contract error
    abort_output_type = function(path, expected, value) {
      rlm_abort_output_type(path = path, expected = expected, value = value)
    },

    #' Build output matching signature
    build_output = function(answer, source = c("submit", "fallback")) {
      source <- match.arg(source)
      private$normalize_final_answer(answer, source = source)
    }
  )
)


#' Run a recursive language model (RLM) in one call
#'
#' `r lifecycle::badge("experimental")`
#'
#' @description
#' `rlm()` runs a one-off RLM investigation: it builds an [rlm_module()], runs
#' it on the inputs in `...`, and returns the result. By default each call gets
#' a fresh managed [mcp_repl_runner()], whose sandbox disables network access
#' but allows writes in its workspace; this needs the suggested mcptools
#' package and Posit's `mcp-repl` executable. Pass `.runner` or
#' `.interpreter_factory` to use another backend. For repeated use,
#' optimization or control over the runner's lifetime, create an
#' [rlm_module()] instead.
#'
#' @param signature A [signature()] object or a signature string such as
#'   `"question -> answer"`.
#' @param ... Named inputs, plus [run()] options such as `.return_format` and
#'   `.history`.
#'   Each input is staged as one variable, including vectors, lists, matrices
#'   and data frames. For several investigations, create an [rlm_module()] and
#'   use [run_dataset()] with list-columns.
#' @param .llm An ellmer Chat. `NULL` uses the default chat from
#'   [get_default_chat()].
#' @param .timeout Maximum execution time per code step, in seconds, for the
#'   default managed runner (default 30). Runners you supply use their own
#'   timeout.
#' @param .max_iterations Integer maximum number of code steps before the
#'   fallback extraction (default `20L`).
#' @param .max_llm_calls Integer maximum number of sub-queries (default `50L`).
#' @param .max_output_chars Maximum number of characters of each execution
#'   result shown to the model (default `10000L`).
#' @param .reasoning_mode Action reasoning behavior: `"rationale"` (the
#'   default), `"native"` (code only, with provider thinking metadata when
#'   available), or `"plan"` (a concise plan and code).
#' @param .sub_lm Optional ellmer Chat for `llm_query()` sub-queries. `NULL`
#'   uses `.llm`; set `.max_llm_calls = 0L` to disable sub-queries.
#' @param .tools Named list of R functions or ellmer tools that the generated
#'   code can call. They run in the host R process, outside the sandbox.
#' @param .verbose Whether to print progress (default `FALSE`).
#' @param .runner Optional persistent runner you own. Supply at most one of
#'   this and `.interpreter_factory`.
#' @param .interpreter_factory Optional function with no arguments that returns
#'   a fresh persistent runner for the call. When both this and `.runner` are
#'   `NULL`, a managed [mcp_repl_runner()] is used.
#'
#' @return With `.return_format = "simple"` (the default), a named list with
#'   the signature's outputs. With `.return_format = "structured"`, a
#'   `dsprrr_result` with `output`, `chat` and `metadata`.
#'
#' @export
#' @family program constructors
#' @family code execution
#' @examples
#' \donttest{
#' if (
#'   nzchar(Sys.getenv("OPENAI_API_KEY")) &&
#'     rlang::is_installed("mcptools") &&
#'     nzchar(Sys.which("mcp-repl"))
#' ) {
#'   result <- rlm(
#'     "document, question -> answer",
#'     document = "Owner: team-a\nObligation: rotate keys quarterly",
#'     question = "What are the main themes?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna"),
#'     .max_iterations = 4L,
#'     .max_llm_calls = 0L
#'   )
#'
#'   # Native provider thinking is available on structured scalar results
#'   native_result <- rlm(
#'     "document, question -> answer",
#'     document = "Owner: team-a\nObligation: rotate keys quarterly",
#'     question = "What are the main themes?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna"),
#'     .reasoning_mode = "native",
#'     .return_format = "structured"
#'   )
#'   get_metadata(native_result)$native_reasoning
#' }
#'
#' if (nzchar(Sys.getenv("OPENAI_API_KEY")) && rlang::is_installed("callr")) {
#'   # Rich local R objects need a trusted runner that can stage them
#'   sessions <- data.frame(
#'     release = c("2.3.9", "2.4.0"),
#'     converted = c(TRUE, FALSE)
#'   )
#'   local_runner <- r_code_runner(persistent = TRUE)
#'   result <- rlm(
#'     "sessions, question -> answer",
#'     sessions = sessions,
#'     question = "Where did conversion fall?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna"),
#'     .runner = local_runner
#'   )
#'   local_runner$shutdown()
#' }
#' }
rlm <- function(
  signature,
  ...,
  .llm = NULL,
  .timeout = 30,
  .max_iterations = 20L,
  .max_llm_calls = 50L,
  .max_output_chars = 10000L,
  .reasoning_mode = c("rationale", "native", "plan"),
  .sub_lm = NULL,
  .tools = list(),
  .verbose = FALSE,
  .runner = NULL,
  .interpreter_factory = NULL
) {
  if (is.null(.runner) && is.null(.interpreter_factory)) {
    timeout <- .timeout
    max_output_chars <- .max_output_chars
    .interpreter_factory <- function() {
      mcp_repl_runner(
        timeout = timeout,
        max_output_chars = max_output_chars
      )
    }
  }

  mod <- rlm_module(
    signature = signature,
    runner = .runner,
    interpreter_factory = .interpreter_factory,
    max_iterations = .max_iterations,
    max_llm_calls = .max_llm_calls,
    max_output_chars = .max_output_chars,
    reasoning_mode = .reasoning_mode,
    sub_lm = .sub_lm,
    verbose = .verbose,
    tools = .tools
  )

  run(mod, ..., .llm = .llm)
}
