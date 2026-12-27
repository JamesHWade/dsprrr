# Provider-side prompt caching controls -----------------------------------

#' Configure provider-side prompt caching
#'
#' @description
#' `prompt_cache_control()` configures how `dsprrr` separates a module's static
#' prompt prefix (signature instructions and few-shot demonstrations) from
#' per-call inputs so model providers can cache the stable prefix across calls.
#'
#' When enabled, static instructions and demonstrations are placed in the
#' request's `system_prompt` on a cloned Chat instead of being concatenated into
#' the user message with per-call inputs:
#'
#' - **Anthropic** (`ellmer::chat_anthropic()`): `ellmer` automatically marks
#'   the system prompt with `cache_control` using the Chat's `cache` TTL (or the
#'   override supplied via `ttl`).
#' - **OpenAI** (`ellmer::chat_openai()`): placing the static prefix in the
#'   leading system message enables automatic prefix caching, and optional
#'   `cache_key` / `retention` values are forwarded as `prompt_cache_key` and
#'   `prompt_cache_retention`.
#' - **Other providers** (e.g., Google Gemini, AWS Bedrock): benefit from a
#'   stable leading system prompt and, for Bedrock, optional `ttl` cache point
#'   configuration.
#'
#' @details
#' Provider-side prompt caching is opt-in (`enabled = FALSE` when omitted) so
#' existing prompts and recorded cassettes remain unchanged unless enabled via
#' module configuration (`config = list(prompt_cache = prompt_cache_control())`)
#' or task-local scoping ([with_prompt_caching()], [local_prompt_caching()]).
#'
#' Read-side cache telemetry (`cached_input_tokens`) is always extracted from
#' provider responses regardless of this setting.
#'
#' @param enabled Logical; whether provider-side prompt caching is enabled
#'   (default `TRUE`).
#' @param prefix Which static prompt sections to move into `system_prompt`:
#'   - `"instructions_and_demos"` (default): move both signature instructions
#'     and few-shot demonstrations into `system_prompt`, keeping only per-call
#'     inputs in the user message.
#'   - `"instructions"`: move only signature instructions into `system_prompt`,
#'     keeping demonstrations and inputs in the user message.
#'   - `"none"`: keep the combined user message layout and apply only explicit
#'     provider cache parameters (`ttl`, `cache_key`, `retention`).
#' @param ttl Optional provider cache lifetime override (`"5m"`, `"1h"`, or
#'   `"none"`). Applied on cloned Chats whose provider supports explicit cache
#'   TTLs (such as Anthropic or AWS Bedrock). `NULL` (default) preserves the
#'   Chat's existing cache setting.
#' @param cache_key Optional non-empty string forwarded as `prompt_cache_key`
#'   in request arguments (used by OpenAI prefix caching to route related calls
#'   to the same cache shard).
#' @param retention Optional non-empty string forwarded as
#'   `prompt_cache_retention` in request arguments (for example `"in_memory"`
#'   or `"24h"` on supported OpenAI models).
#'
#' @return A list of class `"dsprrr_prompt_cache_control"`.
#' @export
#' @family configuration
#' @examples
#' prompt_cache_control()
#' prompt_cache_control(prefix = "instructions", ttl = "1h")
#' prompt_cache_control(cache_key = "support-triage-v1", retention = "24h")
prompt_cache_control <- function(
  enabled = TRUE,
  prefix = c("instructions_and_demos", "instructions", "none"),
  ttl = NULL,
  cache_key = NULL,
  retention = NULL
) {
  if (!rlang::is_bool(enabled)) {
    cli::cli_abort(
      "{.arg enabled} must be {.code TRUE} or {.code FALSE}",
      class = "dsprrr_prompt_cache_config_error"
    )
  }

  prefix <- rlang::arg_match(prefix)

  if (!is.null(ttl)) {
    valid_ttls <- c("5m", "1h", "none")
    if (
      !is.character(ttl) ||
        length(ttl) != 1L ||
        is.na(ttl) ||
        !ttl %in% valid_ttls
    ) {
      cli::cli_abort(
        c(
          "{.arg ttl} must be one of {.val {valid_ttls}} or {.code NULL}",
          "x" = "Got {.val {ttl}}."
        ),
        class = "dsprrr_prompt_cache_config_error"
      )
    }
  }

  if (!is.null(cache_key)) {
    if (
      !is.character(cache_key) ||
        length(cache_key) != 1L ||
        is.na(cache_key) ||
        !nzchar(trimws(cache_key))
    ) {
      cli::cli_abort(
        "{.arg cache_key} must be a single non-empty string or {.code NULL}",
        class = "dsprrr_prompt_cache_config_error"
      )
    }
  }

  if (!is.null(retention)) {
    if (
      !is.character(retention) ||
        length(retention) != 1L ||
        is.na(retention) ||
        !nzchar(trimws(retention))
    ) {
      cli::cli_abort(
        "{.arg retention} must be a single non-empty string or {.code NULL}",
        class = "dsprrr_prompt_cache_config_error"
      )
    }
  }

  structure(
    list(
      enabled = enabled,
      prefix = prefix,
      ttl = ttl,
      cache_key = cache_key,
      retention = retention
    ),
    class = "dsprrr_prompt_cache_control"
  )
}

#' @export
print.dsprrr_prompt_cache_control <- function(x, ...) {
  cli::cli_h3("dsprrr Prompt Cache Control")
  cli::cli_bullets(c(
    "*" = "Enabled: {x$enabled}",
    "*" = "Static prefix: {.val {x$prefix}}",
    if (!is.null(x$ttl)) c("*" = "TTL: {.val {x$ttl}}"),
    if (!is.null(x$cache_key)) c("*" = "Cache key: {.val {x$cache_key}}"),
    if (!is.null(x$retention)) c("*" = "Retention: {.val {x$retention}}")
  ))
  invisible(x)
}

#' Scope provider-side prompt caching to a block or function
#'
#' @description
#' `with_prompt_caching()` evaluates `code` with a task-local provider prompt
#' caching policy. `local_prompt_caching()` binds the policy until the calling
#' function exits. Modules that specify their own `config$prompt_cache` take
#' precedence over the scoped default.
#'
#' @param code Expression to evaluate with the scoped prompt-caching control.
#' @param control A [prompt_cache_control()] object, `TRUE`, `FALSE`, or a TTL
#'   string (`"5m"`, `"1h"`, `"none"`).
#' @param .env Environment whose exit ends the scope for
#'   `local_prompt_caching()`.
#'
#' @return `with_prompt_caching()` returns the value of `code`.
#'   `local_prompt_caching()` returns `NULL` invisibly.
#' @export
#' @family configuration
#' @examples
#' with_prompt_caching(
#'   {
#'     sig <- signature("text -> label", instructions = "Classify text.")
#'     mod <- module(sig)
#'     mod$signature@instructions
#'   },
#'   control = prompt_cache_control(ttl = "5m")
#' )
with_prompt_caching <- function(code, control = prompt_cache_control()) {
  normalized <- normalize_prompt_cache_control(control, arg = "control")
  with_dsprrr_context(list(prompt_cache = normalized), code)
}

#' @rdname with_prompt_caching
#' @export
local_prompt_caching <- function(
  control = prompt_cache_control(),
  .env = parent.frame()
) {
  normalized <- normalize_prompt_cache_control(control, arg = "control")
  local_dsprrr_context(list(prompt_cache = normalized), .env = .env)
  invisible(NULL)
}

#' Normalize shorthand or structured prompt cache configuration
#' @noRd
normalize_prompt_cache_control <- function(x, arg = "prompt_cache") {
  if (is.null(x)) {
    return(NULL)
  }
  if (inherits(x, "dsprrr_prompt_cache_control")) {
    return(prompt_cache_control(
      enabled = x$enabled,
      prefix = x$prefix %||% "instructions_and_demos",
      ttl = x$ttl,
      cache_key = x$cache_key,
      retention = x$retention
    ))
  }
  if (rlang::is_bool(x)) {
    return(prompt_cache_control(enabled = x))
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (identical(x, "none")) {
      return(prompt_cache_control(enabled = FALSE, ttl = "none"))
    }
    return(prompt_cache_control(enabled = TRUE, ttl = x))
  }
  if (is.list(x)) {
    allowed <- c("enabled", "prefix", "ttl", "cache_key", "retention")
    unknown <- setdiff(names(x), allowed)
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "Unknown fields in {.arg {arg}}",
          "x" = "Unexpected: {.field {unknown}}",
          "i" = "Allowed fields: {.field {allowed}}"
        ),
        class = "dsprrr_prompt_cache_config_error"
      )
    }
    return(prompt_cache_control(
      enabled = x$enabled %||% TRUE,
      prefix = x$prefix %||% "instructions_and_demos",
      ttl = x$ttl,
      cache_key = x$cache_key,
      retention = x$retention
    ))
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} must be created with {.fn prompt_cache_control}, a logical, a TTL string, or {.code NULL}",
      "x" = "Got {.cls {class(x)[1]}}."
    ),
    class = "dsprrr_prompt_cache_config_error"
  )
}

#' Resolve effective provider prompt caching for a module call
#' @noRd
resolve_prompt_cache_control <- function(module = NULL, prompt_cache = NULL) {
  if (!is.null(prompt_cache)) {
    return(normalize_prompt_cache_control(prompt_cache, arg = "prompt_cache"))
  }
  if (!is.null(module) && is.list(module$config)) {
    mod_cfg <- module$config[["prompt_cache", exact = TRUE]]
    if (!is.null(mod_cfg)) {
      return(normalize_prompt_cache_control(
        mod_cfg,
        arg = "config$prompt_cache"
      ))
    }
  }
  if (dsprrr_context_has("prompt_cache")) {
    scoped <- dsprrr_context_get("prompt_cache")
    if (!is.null(scoped)) {
      return(normalize_prompt_cache_control(scoped, arg = "prompt_cache"))
    }
  }
  NULL
}

#' Compose a base system prompt with a module's static cacheable prefix
#' @noRd
compose_system_prompt <- function(existing, prefix) {
  existing <- if (
    is.character(existing) && length(existing) >= 1L && any(nzchar(existing))
  ) {
    paste(existing[nzchar(existing)], collapse = "\n\n")
  } else {
    ""
  }
  prefix <- if (
    is.character(prefix) && length(prefix) == 1L && !is.na(prefix)
  ) {
    prefix
  } else {
    ""
  }

  if (!nzchar(prefix)) {
    return(if (nzchar(existing)) existing else NULL)
  }
  if (
    !nzchar(existing) ||
      identical(existing, prefix) ||
      endsWith(existing, paste0("\n\n", prefix))
  ) {
    return(if (nzchar(existing)) existing else prefix)
  }
  paste(existing, prefix, sep = "\n\n")
}

#' Apply request-level system prompt and provider cache options to a cloned Chat
#' @noRd
prepare_chat_for_request <- function(llm, request) {
  if (is.null(llm) || is.null(request)) {
    return(llm)
  }

  system_prefix <- request$system_prompt %||% ""
  cache_ctrl <- request$prompt_cache
  has_prefix <- is.character(system_prefix) &&
    length(system_prefix) == 1L &&
    !is.na(system_prefix) &&
    nzchar(system_prefix)
  has_ttl <- !is.null(cache_ctrl) &&
    isTRUE(cache_ctrl$enabled) &&
    !is.null(cache_ctrl$ttl)
  extra_cache_args <- list()
  if (!is.null(cache_ctrl) && isTRUE(cache_ctrl$enabled)) {
    if (!is.null(cache_ctrl$cache_key)) {
      extra_cache_args$prompt_cache_key <- cache_ctrl$cache_key
    }
    if (!is.null(cache_ctrl$retention)) {
      extra_cache_args$prompt_cache_retention <- cache_ctrl$retention
    }
  }
  has_extra <- length(extra_cache_args) > 0L

  prior_prefix_state <- attr(
    llm,
    "dsprrr_prompt_cache_prefix_state",
    exact = TRUE
  )
  has_prior_prefix <- is.list(prior_prefix_state)

  if (!has_prefix && !has_ttl && !has_extra && !has_prior_prefix) {
    return(llm)
  }

  cloned <- clone_ellmer_chat(llm, arg = "chat", reset_turns = FALSE)

  get_existing_norm <- function(chat_obj) {
    get_sys <- tryCatch(chat_obj[["get_system_prompt"]], error = function(e) {
      NULL
    })
    existing <- if (is.function(get_sys)) {
      tryCatch(get_sys(), error = function(e) NULL)
    } else {
      NULL
    }
    if (
      is.character(existing) && length(existing) >= 1L && any(nzchar(existing))
    ) {
      paste(existing[nzchar(existing)], collapse = "\n\n")
    } else {
      ""
    }
  }

  if (has_prefix) {
    set_sys <- tryCatch(cloned[["set_system_prompt"]], error = function(e) NULL)
    if (!is.function(set_sys)) {
      cli::cli_abort(
        c(
          "Provider prompt caching requires {.code chat$set_system_prompt()}",
          "i" = "Use an ellmer Chat supporting system prompts or set {.code prefix = \"none\"}."
        ),
        class = "dsprrr_prompt_cache_unsupported_error"
      )
    }
    existing_norm <- get_existing_norm(cloned)
    base_existing <- if (
      has_prior_prefix &&
        identical(existing_norm, prior_prefix_state$composed)
    ) {
      prior_prefix_state$base
    } else {
      existing_norm
    }
    composed <- compose_system_prompt(base_existing, system_prefix)
    set_sys(composed)
    attr(cloned, "dsprrr_prompt_cache_prefix_state") <- list(
      base = base_existing,
      prefix = system_prefix,
      composed = composed
    )
  } else if (has_prior_prefix) {
    set_sys <- tryCatch(cloned[["set_system_prompt"]], error = function(e) NULL)
    existing_norm <- get_existing_norm(cloned)
    if (
      is.function(set_sys) &&
        identical(existing_norm, prior_prefix_state$composed)
    ) {
      base_prompt <- if (nzchar(prior_prefix_state$base)) {
        prior_prefix_state$base
      } else {
        NULL
      }
      set_sys(base_prompt)
    }
    attr(cloned, "dsprrr_prompt_cache_prefix_state") <- NULL
  }

  if (has_ttl) {
    ellmer_chat_set_provider_cache(cloned, cache_ctrl$ttl)
  }

  if (has_extra) {
    ellmer_chat_set_runtime_params(cloned, extra_cache_args)
  }

  cloned
}
