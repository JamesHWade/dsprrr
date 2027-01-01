#' Report dsprrr's configuration
#'
#' @description
#' `dsprrr_sitrep()` prints what dsprrr will use and what it has done this
#' session: package versions, the default chat, which API keys are set, the
#' prompt history, dsprrr options and the response cache. It is modelled on
#' `usethis::git_sitrep()` and is a good first step when calls do not behave
#' as expected.
#'
#' @details
#' The default chat shown is the one [get_default_chat()] returns with
#' `create = FALSE`, so a chat that would be created from an API key on first
#' use is reported as not configured. The report makes no model calls.
#'
#' @return A list, invisibly, with `dsprrr_version`, `ellmer_version`,
#'   `has_default_chat`, `provider` and `model` of the default chat,
#'   `api_keys` (whether `OPENAI_API_KEY`, `ANTHROPIC_API_KEY` and
#'   `GOOGLE_API_KEY` are set), `n_calls` and `prompt_history_count` (entries
#'   in the prompt history), `prompt_history_max`, and the cache settings and
#'   state (`cache_enabled`, `cache_disk_path`, `cache_disk_private`,
#'   `cache_degraded`, `cache_privacy_status` and, when caching is on,
#'   `cache_stats`). Once calls have been recorded, it also has
#'   `total_tokens_in`, `total_tokens_out` and `total_cost`.
#'
#' @export
#' @family configuration
#' @examples
#' status <- dsprrr_sitrep()
#' status$has_default_chat
dsprrr_sitrep <- function() {
  cli::cli_h1("dsprrr configuration")

  # Collect data for return value
  result <- list()

  # ── Packages section ──
  cli::cli_h2("Packages")

  pkg_version <- tryCatch(
    as.character(utils::packageVersion("dsprrr")),
    error = function(e) "not installed"
  )
  ellmer_version <- tryCatch(
    as.character(utils::packageVersion("ellmer")),
    error = function(e) "not installed"
  )

  result$dsprrr_version <- pkg_version
  result$ellmer_version <- ellmer_version

  # Check ellmer minimum version

  ellmer_ok <- check_ellmer_version(ellmer_version)

  if (ellmer_ok) {
    cli::cli_bullets(c("v" = "ellmer {ellmer_version} (OK)"))
  } else {
    cli::cli_bullets(c(
      "!" = "ellmer {ellmer_version} (update recommended)",
      " " = "  Run: {.code install.packages('ellmer')}"
    ))
  }

  cli::cli_bullets(c("v" = "dsprrr {pkg_version}"))

  cli::cat_line()

  # ── Default Chat section ──
  cli::cli_h2("Default Chat")

  chat_error <- NULL
  chat <- tryCatch(
    get_default_chat(create = FALSE),
    error = function(e) {
      chat_error <<- e
      NULL
    }
  )

  if (!is.null(chat)) {
    model <- tryCatch(chat$get_model(), error = function(e) "unknown")
    provider <- detect_provider_name(chat)

    result$has_default_chat <- TRUE
    result$provider <- provider
    result$model <- model

    cli::cli_bullets(c("v" = "{provider} ({model})"))

    # Check source of configuration
    source_msg <- if (!is.null(get_scoped_lm())) {
      "Scoped via {.code with_lm()} or {.code local_lm()}"
    } else if (!is.null(getOption("dsprrr.default_chat"))) {
      "Explicitly set via {.code options(dsprrr.default_chat = ...)}"
    } else if (!is.null(.dsprrr_env$config)) {
      "Configured via {.code dsp_configure()}"
    } else {
      "Auto-detected from environment"
    }
    cli::cli_text("  {.emph {source_msg}}")
  } else if (!is.null(chat_error)) {
    result$has_default_chat <- FALSE
    result$provider <- NA_character_
    result$model <- NA_character_
    result$chat_error <- conditionMessage(chat_error)

    cli::cli_bullets(c(
      "x" = "Invalid configuration: {conditionMessage(chat_error)}"
    ))
    cli::cli_text(
      "  Fix {.code options(dsprrr.default_chat = ...)} or call {.code clear_default_chat()}"
    )
  } else {
    result$has_default_chat <- FALSE
    result$provider <- NA_character_
    result$model <- NA_character_

    cli::cli_bullets(c("x" = "Not configured"))
    cli::cli_text("  Run {.code dsp_configure()} or set an API key")
  }

  cli::cat_line()

  # ── API Keys section ──
  cli::cli_h2("API Keys")

  api_keys <- list(
    OPENAI_API_KEY = nzchar(Sys.getenv("OPENAI_API_KEY")),
    ANTHROPIC_API_KEY = nzchar(Sys.getenv("ANTHROPIC_API_KEY")),
    GOOGLE_API_KEY = nzchar(Sys.getenv("GOOGLE_API_KEY"))
  )

  result$api_keys <- api_keys

  for (key_name in names(api_keys)) {
    if (api_keys[[key_name]]) {
      cli::cli_bullets(c("v" = "{key_name}"))
    } else {
      cli::cli_bullets(c("x" = "{key_name}"))
    }
  }

  cli::cat_line()

  # ── Session State section ──
  cli::cli_h2("Session State")

  history_store <- active_prompt_history_store()
  history <- history_store$prompt_history %||% list()
  n_calls <- length(history)
  history_max <- prompt_history_limit(history_store)

  result$n_calls <- n_calls
  result$prompt_history_count <- n_calls
  result$prompt_history_max <- history_max

  # Prompt history
  cli::cli_bullets(c(
    "*" = "Prompt history: {n_calls} / {history_max} entries"
  ))

  if (n_calls > 0) {
    totals <- summarize_prompt_history_totals(history)
    total_tokens_in <- as.numeric(totals$tokens_in)
    total_tokens_out <- as.numeric(totals$tokens_out)
    total_cost <- totals$cost

    result$total_tokens_in <- total_tokens_in
    result$total_tokens_out <- total_tokens_out
    result$total_cost <- total_cost

    cli::cli_bullets(c("*" = "LLM calls: {n_calls}"))

    if (is.na(total_tokens_in) || is.na(total_tokens_out)) {
      cli::cli_bullets(c("*" = "Tokens: unknown"))
    } else if (total_tokens_in > 0 || total_tokens_out > 0) {
      cli::cli_bullets(c(
        "*" = "Tokens: {format(total_tokens_in, big.mark = ',')} in / {format(total_tokens_out, big.mark = ',')} out"
      ))
    }

    if (is.na(total_cost)) {
      cli::cli_bullets(c("*" = "Est. cost: unknown"))
    } else if (total_cost > 0) {
      cli::cli_bullets(c(
        "*" = "Est. cost: ${format(total_cost, digits = 2, nsmall = 2)}"
      ))
    }
  }

  cli::cat_line()

  # ── Options section ──
  cli::cli_h2("Options")

  # List relevant dsprrr options
  dsprrr_options <- list(
    "dsprrr.verbose" = getOption("dsprrr.verbose"),
    "dsprrr.quiet" = getOption("dsprrr.quiet"),
    "dsprrr.default_return_format" = getOption("dsprrr.default_return_format")
  )

  # Filter to only set options
  set_options <- dsprrr_options[!vapply(dsprrr_options, is.null, logical(1))]

  if (length(set_options) > 0) {
    for (opt_name in names(set_options)) {
      opt_val <- set_options[[opt_name]]
      cli::cli_bullets(c("*" = "{opt_name}: {.val {opt_val}}"))
    }
  } else {
    cli::cli_text("{.emph Using defaults (no options set)}")
  }

  cli::cat_line()

  # ── Cache section ──
  cli::cli_h2("Cache")

  cache_config <- get_cache_config()
  result$cache_enabled <- cache_config$enable
  result$cache_disk_path <- cache_config$disk_path
  result$cache_disk_private <- cache_config$disk_private
  result$cache_degraded <- isTRUE(.dsprrr_env$cache_degraded)
  result$cache_degraded_reason <- .dsprrr_env$cache_degraded_reason
  result$cache_privacy_status <- .dsprrr_env$cache_privacy_status %||%
    "not_checked"
  result$cache_privacy_reason <- .dsprrr_env$cache_privacy_reason

  if (!cache_config$enable) {
    cli::cli_bullets(c("x" = "Caching disabled"))
    env_var <- Sys.getenv("DSPRRR_CACHE_ENABLED", unset = "")
    if (nzchar(env_var)) {
      cli::cli_text(
        "  {.emph Disabled via {.envvar DSPRRR_CACHE_ENABLED={env_var}}}"
      )
    }
  } else {
    # Show enabled tiers
    tiers <- character()
    if (cache_config$enable_memory) {
      tiers <- c(tiers, "memory")
    }
    if (cache_config$enable_disk) {
      tiers <- c(tiers, "disk")
    }

    cli::cli_bullets(c("v" = "Cache tiers: {paste(tiers, collapse = ', ')}"))

    if (cache_config$enable_disk) {
      cli::cli_bullets(c("*" = "Disk path: {.path {cache_config$disk_path}}"))
      privacy_message <- switch(
        result$cache_privacy_status,
        "verified_posix_modes" = paste0(
          "Effective owner and POSIX modes verified (extended ACLs not checked)"
        ),
        "unverified_windows" = "Disk privacy relies on unverified inherited ACLs",
        "disabled" = "Owner-only disk enforcement disabled (trusted cache only)",
        "degraded" = if (cache_config$enable_memory) {
          "Disk cache unavailable; using memory only"
        } else {
          "Disk cache unavailable; no cache tier remains enabled"
        },
        "Private disk permissions will be checked on first use"
      )
      privacy_bullet <- if (
        result$cache_privacy_status == "verified_posix_modes"
      ) {
        "v"
      } else if (result$cache_privacy_status == "degraded") {
        "x"
      } else {
        "i"
      }
      cli::cli_bullets(stats::setNames(privacy_message, privacy_bullet))
    }

    if (result$cache_degraded && !is.null(result$cache_degraded_reason)) {
      cli::cli_bullets(c("!" = "Disk cache: {result$cache_degraded_reason}"))
    }

    # Cache statistics
    stats <- cache_stats()
    result$cache_stats <- stats

    if (stats$hits > 0 || stats$misses > 0) {
      cli::cli_bullets(c(
        "*" = "Hit rate: {format(stats$hit_rate * 100, digits = 1)}%",
        "*" = "Requests: {stats$hits + stats$misses} ({stats$hits} hits, {stats$misses} misses)"
      ))

      if (!is.null(stats$memory_entries) && stats$memory_entries > 0) {
        cli::cli_bullets(c("*" = "Memory entries: {stats$memory_entries}"))
      }

      if (!is.null(stats$disk_entries) && stats$disk_entries > 0) {
        cli::cli_bullets(c("*" = "Disk entries: {stats$disk_entries}"))
      }
    } else {
      cli::cli_bullets(c("i" = "No cache activity yet"))
    }
  }

  cli::cat_line()

  invisible(result)
}

#' Summarize this session's token use and cost
#'
#' @description
#' `session_cost()` adds up the tokens and estimated cost of the model calls
#' in the prompt history (see [inspect_history()]), overall and per model.
#'
#' @details
#' The prompt history keeps the most recent 100 calls by default
#' (`options(dsprrr.prompt_history_max = )`), so older calls drop out of the
#' totals, and [clear_prompt_history()] resets them. Only calls recorded in
#' the history count: see [inspect_history()] for which ones are. Costs are
#' ellmer's estimates.
#'
#' @return A list of class `dsprrr_session_cost` with `n_calls`, `tokens_in`,
#'   `tokens_out`, `total_tokens`, `cost` (in US dollars; `NA` if any call's
#'   cost is unknown) and `by_model`, a tibble with the same totals per model.
#'
#' @export
#' @family inspection
#' @examples
#' session_cost()
#' session_cost()$total_tokens
session_cost <- function() {
  history_store <- active_prompt_history_store()
  history <- history_store$prompt_history %||% list()

  if (length(history) == 0) {
    return(structure(
      list(
        n_calls = 0L,
        tokens_in = 0L,
        tokens_out = 0L,
        total_tokens = 0L,
        cost = 0,
        by_model = tibble::tibble(
          model = character(0),
          n_calls = integer(0),
          tokens_in = integer(0),
          tokens_out = integer(0),
          cost = numeric(0)
        )
      ),
      class = "dsprrr_session_cost"
    ))
  }

  # Aggregate totals
  totals <- summarize_prompt_history_totals(history)
  tokens_in <- totals$tokens_in
  tokens_out <- totals$tokens_out
  cost <- totals$cost

  # Build per-model breakdown
  models <- totals$models
  tokens_in_vec <- totals$tokens_in_vec
  tokens_out_vec <- totals$tokens_out_vec
  cost_vec <- totals$cost_vec
  unique_models <- unique(models)

  by_model <- tibble::tibble(
    model = unique_models,
    n_calls = vapply(
      unique_models,
      function(m) sum(models == m),
      integer(1),
      USE.NAMES = FALSE
    ),
    tokens_in = vapply(
      unique_models,
      function(m) as.integer(sum(tokens_in_vec[models == m], na.rm = TRUE)),
      integer(1),
      USE.NAMES = FALSE
    ),
    tokens_out = vapply(
      unique_models,
      function(m) as.integer(sum(tokens_out_vec[models == m], na.rm = TRUE)),
      integer(1),
      USE.NAMES = FALSE
    ),
    cost = vapply(
      unique_models,
      function(m) sum(cost_vec[models == m]),
      numeric(1),
      USE.NAMES = FALSE
    )
  )

  structure(
    list(
      n_calls = length(history),
      tokens_in = tokens_in,
      tokens_out = tokens_out,
      total_tokens = tokens_in + tokens_out,
      cost = cost,
      by_model = by_model
    ),
    class = "dsprrr_session_cost"
  )
}

#' @export
print.dsprrr_session_cost <- function(x, ...) {
  cli::cli_h3("dsprrr Session Cost")

  if (x$n_calls == 0) {
    cli::cli_text("{.emph No LLM calls recorded in this session}")
    return(invisible(x))
  }

  cli::cli_bullets(c(
    "*" = "LLM calls: {x$n_calls}",
    "*" = "Tokens: {format(x$tokens_in, big.mark = ',')} in / {format(x$tokens_out, big.mark = ',')} out",
    "*" = "Total: {format(x$total_tokens, big.mark = ',')} tokens"
  ))

  if (is.na(x$cost)) {
    cli::cli_bullets(c("*" = "Est. cost: unknown"))
  } else if (x$cost > 0) {
    cli::cli_bullets(c(
      "*" = "Est. cost: ${format(x$cost, digits = 4, nsmall = 4)}"
    ))
  }

  if (nrow(x$by_model) > 1) {
    cli::cli_text("")
    cli::cli_text("{.emph By model:}")
    for (i in seq_len(nrow(x$by_model))) {
      row <- x$by_model[i, ]
      cost <- if (is.na(row$cost)) {
        "cost unknown"
      } else {
        paste0("$", format(row$cost, digits = 4))
      }
      cli::cli_bullets(c(
        " " = "{row$model}: {row$n_calls} call{?s}, {row$tokens_in + row$tokens_out} tokens, {cost}"
      ))
    }
  }

  invisible(x)
}

#' Summarize token and cost totals from prompt history entries
#' @noRd
summarize_prompt_history_totals <- function(history) {
  models <- vapply(
    history,
    function(e) {
      model <- e$model %||% "unknown"
      if (length(model) != 1L || is.na(model) || !nzchar(as.character(model))) {
        "unknown"
      } else {
        as.character(model)
      }
    },
    character(1)
  )
  tokens_in_vec <- vapply(
    history,
    function(e) as.integer(e$tokens_in %||% 0L),
    integer(1)
  )
  tokens_out_vec <- vapply(
    history,
    function(e) as.integer(e$tokens_out %||% 0L),
    integer(1)
  )
  cost_vec <- vapply(
    history,
    function(e) as.numeric(e$cost %||% 0),
    numeric(1)
  )

  list(
    tokens_in = sum(tokens_in_vec),
    tokens_out = sum(tokens_out_vec),
    cost = sum(cost_vec),
    models = models,
    tokens_in_vec = tokens_in_vec,
    tokens_out_vec = tokens_out_vec,
    cost_vec = cost_vec
  )
}

#' Check ellmer Version Compatibility
#'
#' @description
#' Checks if the installed ellmer version meets minimum requirements.
#'
#' @param version Character string of ellmer version.
#'
#' @return Logical, TRUE if version is compatible.
#'
#' @noRd
check_ellmer_version <- function(version) {
  if (version == "not installed") {
    return(FALSE)
  }

  # Keep this aligned with the minimum declared in DESCRIPTION.
  min_version <- "0.5.0"

  tryCatch(
    {
      comparison <- suppressWarnings(
        utils::compareVersion(version, min_version)
      )
      isTRUE(comparison >= 0)
    },
    error = function(e) FALSE
  )
}
