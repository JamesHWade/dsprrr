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

#' Keep both spellings of a runtime setting in step after an edit
#'
#' `config$temperature` and `config$params$temperature` name one setting, and
#' requests read `params` first. An edit that changes only direct settings
#' updates the values `params` already holds. An edit that changes only
#' `params` updates the direct copies of the values it changed; removing a value
#' from `params` leaves the direct copy. Any other assignment is stored as given.
#' @noRd
sync_runtime_params <- function(old, new) {
  if (!is.list(old) || !is.list(new) || !is.list(new[["params"]])) {
    return(new)
  }
  settings <- runtime_param_names()
  same_except <- function(fields) {
    identical(
      old[!rlang::names2(old) %in% fields],
      new[!rlang::names2(new) %in% fields]
    )
  }

  if (same_except(settings)) {
    for (name in intersect(settings, names(new[["params"]]))) {
      if (!identical(old[[name]], new[[name]])) {
        new[["params"]][[name]] <- new[[name]]
      }
    }
  } else if (same_except("params")) {
    old_params <- as.list(old[["params"]])
    for (name in intersect(settings, names(new))) {
      value <- new[["params"]][[name]]
      if (!is.null(value) && !identical(old_params[[name]], value)) {
        new[[name]] <- value
      }
    }
  }
  new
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
