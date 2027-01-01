#' Export a module's traces as a tibble
#'
#' @description
#' Every call of a module records a trace on it: when it ran, how long it
#' took, the tokens and cost, and the model. `export_traces()` returns these
#' traces as a tibble with one row per call, for analysis or plotting.
#' Prompts and outputs are left out unless you ask for them, because they
#' can contain sensitive data.
#'
#' @param module A module.
#' @param include_prompts If `TRUE`, add the prompts, as `prompt` (plain
#'   text), `prompt_markdown` and `prompt_html`.
#' @param include_outputs If `TRUE`, add the outputs and responses, as
#'   `output` (a list-column), `turns`, `response`, `response_text`,
#'   `response_markdown` and `response_html`.
#'
#' @return A tibble with one row per trace and the columns `timestamp`,
#'   `latency_ms`, `input_tokens`, `cached_input_tokens`, `output_tokens`,
#'   `total_tokens`, `cost` (in US dollars, when known), `model`,
#'   `prompt_length`, `program_artifact_id` and `trace_context`, plus the
#'   columns requested above. A module without traces gives an empty tibble
#'   and a message. Each `latency_ms` is the measured time for that row in
#'   milliseconds, or `NA` when unavailable.
#'
#' @export
#' @family inspection
#' @examples
#' shout <- module_fn("text -> reply", function(text) toupper(text))
#' run(shout, text = "hello")
#' run(shout, text = "goodbye")
#' export_traces(shout)
#' export_traces(shout, include_outputs = TRUE)$output
export_traces <- function(
  module,
  include_prompts = FALSE,
  include_outputs = FALSE
) {
  if (!inherits(module, "Module")) {
    cli::cli_abort("module must be a DSPrrr Module object")
  }

  traces <- module$state$traces

  if (length(traces) == 0) {
    cli::cli_inform("No traces recorded in this module")
    return(module$get_traces())
  }

  # Start with basic metrics. `get_traces()` always carries the prompt and
  # response text, so drop them unless the caller asked for them.
  result <- module$get_traces()
  if (!include_prompts) {
    result$prompt <- NULL
  }
  if (!include_outputs) {
    result$response <- NULL
  }

  # Add optional fields
  if (include_prompts) {
    result$prompt <- vapply(traces, trace_prompt_text, character(1))
    result$prompt_markdown <- vapply(
      traces,
      trace_prompt_markdown,
      character(1)
    )
    result$prompt_html <- vapply(traces, trace_prompt_html, character(1))
  }

  if (include_outputs) {
    result$output <- lapply(traces, function(x) x$output)
    result$turns <- lapply(traces, function(x) {
      x$turns %||% purrr::compact(list(x$user_turn, x$assistant_turn))
    })
    result$response_text <- vapply(traces, trace_response_text, character(1))
    result$response_markdown <- vapply(
      traces,
      trace_response_markdown,
      character(1)
    )
    result$response_html <- vapply(
      traces,
      trace_response_html,
      character(1)
    )
  }

  result
}

#' Summarize a module's traces
#'
#' @description
#' `summarize_traces()` totals a module's traces: the number of calls,
#' tokens, cost and latency, and the calls per model. Printing the result
#' gives a short report.
#'
#' Token totals count each traced model call once, including calls that ensembles,
#' pipelines and other composite modules make. A total is `NA` if any trace's
#' count is unknown. A trace without a model call, such as a cached response,
#' counts as zero. The average per request uses only traces with a known count.
#'
#' Total row latency is `NA` if any row lacks a measurement. The average
#' uses only measured rows and is `NA` if there are none. Concurrent calls
#' can overlap, so the sum of row latencies can exceed elapsed time.
#'
#' @param module A module.
#'
#' @return A list of class `dsprrr_trace_summary` with `n_traces`,
#'   `total_tokens`, `total_latency_ms` and `total_cost` (in US dollars, `NA`
#'   when a cost is unknown). For a module with traces, it also has
#'   `total_input_tokens`, `total_output_tokens`, `total_cached_tokens`,
#'   `total_duration_s`, `avg_latency_ms`, `avg_tokens_per_request`,
#'   `token_breakdown` (input and output totals and their ratio) and
#'   `model_usage` (a data frame of calls per model).
#'
#' @export
#' @family inspection
#' @examples
#' shout <- module_fn(
#'   "text -> out",
#'   function(text) list(out = toupper(text))
#' )
#' run(shout, text = "hello")
#' summarize_traces(shout)
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   qa <- module(signature("question -> answer"))
#'   run(
#'     qa,
#'     question = "What is 2 + 2?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   summarize_traces(qa)
#' }
#' }
summarize_traces <- function(module) {
  if (!inherits(module, "Module")) {
    cli::cli_abort("module must be a DSPrrr Module object")
  }

  summary <- module$trace_summary()
  traces_df <- module$get_traces()

  # Add model usage breakdown if we have traces
  if (nrow(traces_df) > 0) {
    model_counts <- table(traces_df$model)
    if (length(model_counts) > 0) {
      summary$model_usage <- as.data.frame(model_counts)
      names(summary$model_usage) <- c("model", "n_requests")
    } else {
      summary$model_usage <- data.frame(
        model = character(0),
        n_requests = integer(0),
        stringsAsFactors = FALSE
      )
    }

    summary$avg_latency_ms <- mean_known(traces_df$latency_ms)
    summary$avg_tokens_per_request <- mean_known(traces_df$total_tokens)

    summary$token_breakdown <- list(
      input = summary$total_input_tokens,
      output = summary$total_output_tokens,
      ratio = token_ratio(
        summary$total_input_tokens,
        summary$total_output_tokens
      )
    )
  }

  class(summary) <- c("dsprrr_trace_summary", class(summary))
  summary
}

mean_known <- function(x) {
  if (all(is.na(x))) {
    return(NA_real_)
  }
  mean(x, na.rm = TRUE)
}

token_ratio <- function(input, output) {
  if (isTRUE(input > 0)) round(output / input, 2) else NA
}

format_trace_tokens <- function(tokens) {
  if (is.na(tokens)) "unknown" else tokens
}

format_trace_latency <- function(ms, seconds = FALSE) {
  if (is.na(ms)) {
    return("unknown")
  }
  if (seconds) {
    paste0(round(ms / 1000, 2), "s")
  } else {
    paste0(round(ms, 1), "ms")
  }
}

#' @export
print.dsprrr_trace_summary <- function(x, ...) {
  cli::cli_h2("Module Trace Summary")

  if (x$n_traces == 0) {
    cli::cli_text("No traces recorded")
    return(invisible(x))
  }

  cost_str <- if (is.null(x$total_cost) || is.na(x$total_cost)) {
    "unknown"
  } else {
    paste0("$", format(x$total_cost, digits = 4))
  }

  ratio <- if (anyNA(x$token_breakdown[c("input", "output")])) {
    "unknown"
  } else {
    x$token_breakdown$ratio %||% "N/A"
  }

  cli::cli_h3("Usage Metrics")
  cli::cli_bullets(c(
    "*" = "{x$n_traces} request{?s}",
    "*" = "{format_trace_tokens(x$total_tokens)} total tokens",
    "*" = "Input/Output ratio: {ratio}",
    "*" = "Total cost: {cost_str}"
  ))

  cli::cli_h3("Performance")
  cli::cli_bullets(c(
    "*" = "Average measured row latency: {format_trace_latency(x$avg_latency_ms)}",
    "*" = "Total row latency: {format_trace_latency(x$total_latency_ms, seconds = TRUE)}",
    "*" = "Tokens/request: {format_trace_tokens(round(x$avg_tokens_per_request, 1))}"
  ))

  if (!is.null(x$model_usage) && nrow(x$model_usage) > 0) {
    cli::cli_h3("Models Used")
    for (i in seq_len(nrow(x$model_usage))) {
      cli::cli_text(
        "  {x$model_usage$model[i]}: {x$model_usage$n_requests[i]} request{?s}"
      )
    }
  }

  invisible(x)
}

#' Clear a module's traces
#'
#' @description
#' `clear_traces()` removes the traces recorded on a module and keeps
#' everything else, such as its demos and settings. The module is changed in
#' place. The session's prompt history is separate; see
#' [clear_prompt_history()].
#'
#' @param module A module.
#' @return The module, invisibly. A message reports how many traces were
#'   removed.
#'
#' @export
#' @family inspection
#' @examples
#' shout <- module_fn("text -> reply", function(text) toupper(text))
#' run(shout, text = "hello")
#' clear_traces(shout)
#' nrow(export_traces(shout))
clear_traces <- function(module) {
  if (!inherits(module, "Module")) {
    cli::cli_abort("module must be a DSPrrr Module object")
  }

  n_cleared <- length(module$state$traces)
  module$state$traces <- list()

  if (n_cleared > 0) {
    cli::cli_inform("Cleared {n_cleared} trace{?s}")
  }

  invisible(module)
}
