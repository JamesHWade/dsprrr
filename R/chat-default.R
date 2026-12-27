#' Default chat configuration
#'
#' The user-facing documentation, including the order in which dsprrr picks
#' a chat, is on the [get_default_chat()] page.
#'
#' @name default-chat
#' @noRd
NULL

# Package environment to store default chat, prompt history, scoped LM, and cache state
.dsprrr_env <- new.env(parent = emptyenv())
.dsprrr_env$prompt_history <- list()
.dsprrr_env$prompt_history_max <- 100L
.dsprrr_env$prompt_history_generation <- 0
.dsprrr_env$scoped_lm <- NULL
.dsprrr_env$context_stack <- list()
.dsprrr_env$cache_degraded <- FALSE
.dsprrr_env$cache_degraded_reason <- NULL
.dsprrr_env$cache_privacy_status <- "not_checked"
.dsprrr_env$cache_privacy_reason <- NULL
.dsprrr_env$cache_disk_guard <- NULL
.dsprrr_env$trace_context <- list()
.dsprrr_env$trace_program_artifact_id <- NA_character_
.dsprrr_env$trace_program <- NULL

#' Test whether a value is a current ellmer Chat
#' @noRd
is_ellmer_chat <- function(chat) {
  is.environment(chat) &&
    R6::is.R6(chat) &&
    inherits(chat, "Chat")
}

#' Validate a current ellmer Chat
#' @noRd
assert_ellmer_chat <- function(
  chat,
  arg = "chat",
  allow_null = FALSE,
  call = rlang::caller_env()
) {
  if (isTRUE(allow_null) && is.null(chat)) {
    return(chat)
  }
  if (!is_ellmer_chat(chat)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be an ellmer Chat R6 object",
        "x" = "Got {.cls {class(chat)[1]}}.",
        "i" = "Create one with an {.code ellmer::chat_*()} constructor."
      ),
      class = "dsprrr_chat_type_error",
      call = call
    )
  }
  chat
}

#' Deep-clone an ellmer Chat, optionally resetting its conversation
#' @noRd
clone_ellmer_chat <- function(chat, arg = "chat", reset_turns = TRUE) {
  chat <- assert_ellmer_chat(chat, arg = arg)
  clone <- tryCatch(chat[["clone"]], error = function(e) NULL)
  if (!is.function(clone)) {
    cli::cli_abort(
      c(
        "Cannot create an independent ellmer Chat",
        "x" = "{.arg {arg}} does not provide {.code clone()}.",
        "i" = "Supply a current ellmer Chat R6 object."
      ),
      class = c("dsprrr_chat_clone_error", "dsprrr_chat_isolation_error")
    )
  }

  cloned <- tryCatch(
    clone(deep = TRUE),
    error = function(e) {
      cli::cli_abort(
        "Failed to deep-clone {.arg {arg}}",
        class = c("dsprrr_chat_clone_error", "dsprrr_chat_isolation_error"),
        parent = e
      )
    }
  )
  if (
    !is_ellmer_chat(cloned) ||
      identical(rlang::obj_address(cloned), rlang::obj_address(chat))
  ) {
    cli::cli_abort(
      c(
        "Cannot create an independent ellmer Chat",
        "x" = "{.code clone(deep = TRUE)} did not return a new Chat R6 object."
      ),
      class = c("dsprrr_chat_clone_error", "dsprrr_chat_isolation_error")
    )
  }

  prefix_state <- attr(chat, "dsprrr_prompt_cache_prefix_state", exact = TRUE)
  if (!is.null(prefix_state)) {
    attr(cloned, "dsprrr_prompt_cache_prefix_state") <- prefix_state
  }

  if (!isTRUE(reset_turns)) {
    return(cloned)
  }

  set_turns <- tryCatch(cloned[["set_turns"]], error = function(e) NULL)
  get_turns <- tryCatch(cloned[["get_turns"]], error = function(e) NULL)
  if (!is.function(set_turns) || !is.function(get_turns)) {
    cli::cli_abort(
      c(
        "Cannot reset the cloned ellmer Chat",
        "x" = "The clone must provide {.code set_turns()} and {.code get_turns()}."
      ),
      class = c("dsprrr_chat_reset_error", "dsprrr_chat_isolation_error")
    )
  }
  tryCatch(
    set_turns(list()),
    error = function(e) {
      cli::cli_abort(
        "Failed to reset the cloned ellmer Chat",
        class = c("dsprrr_chat_reset_error", "dsprrr_chat_isolation_error"),
        parent = e
      )
    }
  )
  turns <- tryCatch(
    get_turns(),
    error = function(e) {
      cli::cli_abort(
        "Failed to verify the cloned ellmer Chat history",
        class = c("dsprrr_chat_reset_error", "dsprrr_chat_isolation_error"),
        parent = e
      )
    }
  )
  if (!is.list(turns) || length(turns) != 0L) {
    cli::cli_abort(
      "The cloned ellmer Chat history could not be reset",
      class = c("dsprrr_chat_reset_error", "dsprrr_chat_isolation_error")
    )
  }
  cloned
}

#' Get, set or clear the default chat
#'
#' @description
#' `get_default_chat()` returns the ellmer Chat that dsprrr uses when neither
#' the call nor the module names one. `set_default_chat()` sets it for the
#' rest of the session; [dsp_configure()] does the same from a provider name.
#' `clear_default_chat()` forgets a chat that was created from an API key, so
#' the next call detects one again, for example after you change the key.
#'
#' @details
#' ## How dsprrr chooses a chat
#'
#' Each model call uses the first of these that is available:
#'
#' 1. The `.llm` argument of [run()], [run_dataset()], [evaluate()],
#'    [compile()] and the other functions that call models.
#' 2. The chat stored on the module, from the `chat` argument of [module()]
#'    and the other constructors.
#' 3. A chat set for a block of code with [with_lm()] or [local_lm()].
#' 4. The default chat set with `set_default_chat()` or [dsp_configure()]
#'    (stored in `options(dsprrr.default_chat)`).
#' 5. A chat created from the first API key found in the environment:
#'    `OPENAI_API_KEY` gives [ellmer::chat_openai()], `ANTHROPIC_API_KEY`
#'    gives [ellmer::chat_anthropic()] and `GOOGLE_API_KEY` gives
#'    [ellmer::chat_google_gemini()], each with the provider's default model.
#'    It is created once, with a message naming the provider and model (set
#'    `options(dsprrr.quiet = TRUE)` to silence it), and reused until
#'    `clear_default_chat()`.
#'
#' If none is available, the call fails with an error that explains how to
#' set one up. `get_default_chat()` returns the first of steps 3 to 5.
#'
#' @param create If `TRUE` (the default), create a chat from an API key when
#'   none is set (step 5), and error if that fails. If `FALSE`, return `NULL`
#'   instead of creating one.
#'
#' @return `get_default_chat()` returns an ellmer Chat, or `NULL` when
#'   `create = FALSE` and none is set. `set_default_chat()` returns the
#'   previous default (or `NULL`) invisibly, and `clear_default_chat()`
#'   returns `NULL` invisibly.
#'
#' @export
#' @family configuration
#' @examples
#' # Building a chat makes no request, so this runs without an API key
#' luna <- ellmer::chat_openai(model = "gpt-6-luna")
#' previous <- set_default_chat(luna)
#' get_default_chat()$get_model()
#'
#' # Restore the previous default (here: none)
#' set_default_chat(previous)
#'
#' # Forget a chat detected from an API key
#' clear_default_chat()
get_default_chat <- function(create = TRUE) {
  # Check for scoped LM first (highest priority after explicit .llm)
  scoped <- get_scoped_lm()
  if (!is.null(scoped)) {
    return(scoped)
  }

  # Check options
  chat <- getOption("dsprrr.default_chat")
  if (!is.null(chat)) {
    assert_ellmer_chat(chat, arg = "options(dsprrr.default_chat)")
    return(chat)
  }

  # Check cached chat in package environment
  if (!is.null(.dsprrr_env$default_chat)) {
    return(.dsprrr_env$default_chat)
  }

  if (!create) {
    return(NULL)
  }

  # Auto-detect from environment variables
  chat <- auto_detect_chat()

  if (is.null(chat)) {
    cli::cli_abort(c(
      "No default Chat available",
      "i" = "Set up a default Chat using one of these methods:",
      " " = "1. Set an API key environment variable:",
      " " = "   {.code Sys.setenv(OPENAI_API_KEY = 'your-key')}",
      " " = "   {.code Sys.setenv(ANTHROPIC_API_KEY = 'your-key')}",
      " " = "2. Set a default Chat explicitly:",
      " " = "   {.code options(dsprrr.default_chat = ellmer::chat_openai())}",
      " " = "3. Pass a Chat to {.fn run}:",
      " " = paste0(
        "   {.code run(module(signature('q -> a')), q = 'Hello', ",
        ".llm = chat)}"
      )
    ))
  }

  # Cache the auto-detected chat
  .dsprrr_env$default_chat <- chat
  chat
}

#' @rdname get_default_chat
#' @param chat An ellmer Chat, or `NULL` to remove the default set earlier.
#' @export
set_default_chat <- function(chat) {
  assert_ellmer_chat(chat, arg = "chat", allow_null = TRUE)

  old <- getOption("dsprrr.default_chat")
  options(dsprrr.default_chat = chat)

  # Clear cached chat when explicitly setting
  .dsprrr_env$default_chat <- NULL

  invisible(old)
}

#' Provider whose API key is set in the environment
#'
#' Checks OpenAI, Anthropic, then Google, matching `auto_detect_chat()`.
#' @noRd
detect_env_provider <- function() {
  keys <- c(
    openai = "OPENAI_API_KEY",
    anthropic = "ANTHROPIC_API_KEY",
    google = "GOOGLE_API_KEY"
  )
  found <- names(keys)[nzchar(Sys.getenv(keys))]
  if (length(found) == 0) NULL else found[[1]]
}

#' Auto-detect Chat from Environment
#'
#' @description
#' Attempts to create an ellmer Chat object by detecting API keys
#' in environment variables.
#'
#' @return An ellmer Chat object, or `NULL` if no API keys are found.
#'
#' @noRd
auto_detect_chat <- function() {
  # Check for OpenAI
  if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
    chat <- ellmer::chat_openai()
    emit_auto_detection_message("OpenAI", chat)
    return(chat)
  }

  # Check for Anthropic
  if (nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
    chat <- ellmer::chat_anthropic()
    emit_auto_detection_message("Anthropic", chat)
    return(chat)
  }

  # Check for Google
  if (nzchar(Sys.getenv("GOOGLE_API_KEY"))) {
    chat <- ellmer::chat_google_gemini()
    emit_auto_detection_message("Google", chat)
    return(chat)
  }

  NULL
}

#' Emit Auto-Detection Message
#'
#' @description
#' Prints a subtle message when a provider is auto-detected.
#' Only shows once per session unless cleared.
#'
#' @param provider Character string naming the provider
#' @param chat The ellmer Chat object
#'
#' @noRd
emit_auto_detection_message <- function(provider, chat) {
  # Skip if quiet mode is enabled

  if (isTRUE(getOption("dsprrr.quiet", FALSE))) {
    return(invisible(NULL))
  }

  # Skip if message was already shown this session
  if (isTRUE(.dsprrr_env$auto_detect_message_shown)) {
    return(invisible(NULL))
  }

  # Get model name from chat

  model <- tryCatch(
    chat$get_model(),
    error = function(e) "default model"
  )

  # Get env var name based on provider

  env_var <- switch(
    provider,
    "OpenAI" = "OPENAI_API_KEY",
    "Anthropic" = "ANTHROPIC_API_KEY",
    "Google" = "GOOGLE_API_KEY",
    "API_KEY"
  )

  cli::cli_inform(
    c("i" = "Using {provider} ({model}) from {env_var}"),
    class = "dsprrr_auto_detect_message"
  )

  # Mark as shown for this session
  .dsprrr_env$auto_detect_message_shown <- TRUE
  invisible(NULL)
}

#' @rdname get_default_chat
#' @export
clear_default_chat <- function() {
  .dsprrr_env$default_chat <- NULL
  .dsprrr_env$auto_detect_message_shown <- FALSE
  invisible(NULL)
}

# ── Scoped LM Functions ──────────────────────────────────────────────────────

#' Get Currently Scoped LM
#'
#' @description
#' Returns the currently active scoped LM set by `with_lm()` or `local_lm()`,
#' or `NULL` if no scoped LM is active.
#'
#' @return An ellmer Chat object, or `NULL`.
#'
#' @noRd
get_scoped_lm <- function() {
  if (dsprrr_context_has("scoped_lm")) {
    return(dsprrr_context_get("scoped_lm"))
  }
  .dsprrr_env$scoped_lm
}

#' Use a chat for a block of code
#'
#' @description
#' `with_lm()` evaluates `code` with `lm` as the chat for every dsprrr call in
#' it that does not name one, like DSPy's `dspy.context(lm = ...)`.
#' `local_lm()` does the same until the calling function returns. Either way,
#' the previous chat is restored afterwards, also after an error.
#'
#' @details
#' The scoped chat ranks below the `.llm` argument and below a chat stored on
#' the module, and above the default chat; see [get_default_chat()] for the
#' full order. A module created with a `chat` argument therefore keeps using
#' its own chat inside `with_lm()`. Blocks can be nested; the innermost chat
#' wins.
#'
#' When the `promises` package is installed, `with_lm()` installs a promise
#' domain so concurrent async tasks (`promises::then()`, `coro::async()`,
#' [run_async()], and concurrent Shiny sessions) keep their own scoped chat
#' without cross-talk. Prefer `with_lm()` over `local_lm()` around asynchronous
#' continuations. `local_lm()` follows its calling frame. While a coroutine
#' is suspended, other tasks cannot see its local chat. A [run_async()] call
#' captures the active chat for its own execution.
#'
#' @param lm An ellmer Chat. For `local_lm()`, `NULL` removes any scoped chat
#'   until the calling function returns.
#' @param code Code to evaluate with `lm` as the scoped chat.
#'
#' @return `with_lm()` returns the value of `code`. `local_lm()` returns the
#'   previous scoped chat (or `NULL`) invisibly.
#'
#' @export
#' @family configuration
#' @examples
#' # Building chats makes no request, so this runs without an API key
#' fast <- ellmer::chat_openai(
#'   model = "gpt-6-luna",
#'   params = ellmer::params(reasoning_effort = "low")
#' )
#' careful <- ellmer::chat_openai(
#'   model = "gpt-6-luna",
#'   params = ellmer::params(reasoning_effort = "high")
#' )
#'
#' with_lm(fast, identical(get_default_chat(), fast))
#' with_lm(fast, with_lm(careful, identical(get_default_chat(), careful)))
#'
#' review <- function() {
#'   local_lm(careful)
#'   # every dsprrr call from here to the end of the function uses `careful`
#'   identical(get_default_chat(), careful)
#' }
#' review()
#'
#' # Outside the block and the function, no scoped chat is left
#' identical(get_default_chat(create = FALSE), careful)
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   summarize <- module(signature("text -> summary"))
#'   with_lm(fast, run(summarize, text = "A long article ..."))
#' }
#' }
with_lm <- function(lm, code) {
  # Validate input
  assert_ellmer_chat(lm, arg = "lm")

  with_dsprrr_context(list(scoped_lm = lm), code)
}

#' @rdname with_lm
#' @param .env The environment whose exit ends the scope: by default, the
#'   function that calls `local_lm()` (cleanup uses [withr::defer()]).
#' @export
local_lm <- function(lm, .env = parent.frame()) {
  # Validate input (NULL is allowed to clear scoped LM)
  assert_ellmer_chat(lm, arg = "lm", allow_null = TRUE)

  # Store the previous value
  old <- get_scoped_lm()

  # Bind in the task-local context stack until .env exits
  local_dsprrr_context(list(scoped_lm = lm), .env = .env)

  invisible(old)
}

#' Configure the default chat from a provider name
#'
#' @description
#' `dsp_configure()` builds an ellmer Chat for a provider and makes it the
#' default chat, like DSPy's `dspy.configure(lm = ...)`. Modules use it when
#' neither the call nor the module names a chat; see [get_default_chat()]
#' for the full order.
#'
#' @param provider Character string specifying the provider. One of:
#'   `"openai"`, `"anthropic"`, `"google"`. If `NULL` (default), uses the
#'   first provider whose API key is set: `OPENAI_API_KEY`,
#'   `ANTHROPIC_API_KEY`, then `GOOGLE_API_KEY`.
#' @param model Character string specifying the model name. If `NULL`,
#'   uses the provider's default model.
#' @param api_key Character string with the API key. If `NULL`, reads from
#'   the appropriate environment variable.
#' @param temperature Sampling temperature, applied through
#'   `ellmer::params(temperature = )`. Default `NULL` uses the provider
#'   default. Reasoning models may ignore or reject it: gpt-6-luna accepts it
#'   only with `params = ellmer::params(reasoning_effort = "none")`.
#' @param ... Additional arguments passed to the ellmer chat constructor
#'   ([ellmer::chat_openai()], [ellmer::chat_anthropic()] or
#'   [ellmer::chat_google_gemini()]), such as `params` or `system_prompt`.
#'
#' @return The new default Chat, invisibly.
#'
#' @export
#' @family configuration
#' @examples
#' # Save the current default chat so we can restore it afterward
#' previous <- get_default_chat(create = FALSE)
#'
#' # Configure with a specific provider and model (no API call is made yet)
#' dsp_configure(provider = "openai", model = "gpt-6-luna")
#' get_default_chat(create = FALSE)
#'
#' # gpt-6-luna takes a temperature only with reasoning turned off
#' dsp_configure(
#'   provider = "openai",
#'   model = "gpt-6-luna",
#'   temperature = 0,
#'   params = ellmer::params(reasoning_effort = "none")
#' )
#'
#' # Restore previous default chat
#' set_default_chat(previous)
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   previous <- get_default_chat(create = FALSE)
#'   dsp_configure(provider = "openai", model = "gpt-6-luna")
#'   run(module(signature("question -> answer")), question = "What is 2+2?")
#'   set_default_chat(previous)
#' }
#' }
dsp_configure <- function(
  provider = NULL,
  model = NULL,
  api_key = NULL,
  temperature = NULL,
  ...
) {
  if (is.null(provider)) {
    provider <- detect_env_provider()
    if (is.null(provider)) {
      cli::cli_abort(c(
        "Could not auto-detect provider",
        "i" = "Set an API key environment variable or specify {.arg provider}"
      ))
    }
  }

  provider <- tolower(provider)
  valid_providers <- c("openai", "anthropic", "google")
  if (!provider %in% valid_providers) {
    cli::cli_abort(c(
      "Unknown provider: {.val {provider}}",
      "i" = "Valid providers: {.val {valid_providers}}"
    ))
  }

  # Build args for the ellmer chat constructor
  chat_args <- list(...)
  if (!is.null(model)) {
    chat_args$model <- model
  }
  if (!is.null(api_key)) {
    chat_args$api_key <- api_key
  }
  if (!is.null(temperature)) {
    chat_args$params <- chat_args$params %||% ellmer::params()
    chat_args$params$temperature <- temperature
  }

  chat <- switch(
    provider,
    "openai" = do.call(ellmer::chat_openai, chat_args),
    "anthropic" = do.call(ellmer::chat_anthropic, chat_args),
    "google" = do.call(ellmer::chat_google_gemini, chat_args)
  )

  # Store configuration metadata
  .dsprrr_env$config <- list(
    provider = provider,
    model = model,
    temperature = temperature,
    configured_at = Sys.time()
  )

  # Set as default
  set_default_chat(chat)

  # Show confirmation unless quiet
  if (!isTRUE(getOption("dsprrr.quiet", FALSE))) {
    model_name <- tryCatch(
      chat$get_model(),
      error = function(e) model %||% "default"
    )
    provider_name <- provider %||% detect_provider_name(chat)

    cli::cli_inform(c(
      "v" = "Configured dsprrr with {provider_name} ({model_name})"
    ))
  }

  invisible(chat)
}

#' Detect Provider Name from Chat
#'
#' @noRd
detect_provider_name <- function(chat) {
  provider_name <- tryCatch(
    chat$get_provider()@name,
    error = function(e) NULL
  )
  if (
    is.character(provider_name) &&
      length(provider_name) == 1L &&
      !is.na(provider_name) &&
      nzchar(provider_name)
  ) {
    return(provider_name)
  }

  "Unknown"
}
