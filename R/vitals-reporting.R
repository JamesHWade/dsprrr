empty_vitals_cost <- function() {
  tibble::tibble(
    source = character(0),
    provider = character(0),
    model = character(0),
    input = integer(0),
    output = integer(0),
    price = character(0)
  )
}

#' Report dsprrr costs in the vitals format
#'
#' @description
#' `as_vitals_cost()` converts dsprrr cost information into the tibble that a
#' vitals `Task`'s `$get_cost()` method returns, so costs from both packages
#' can be reported together.
#'
#' @param x One of:
#'   * a session summary from [session_cost()] (one row per model);
#'   * a traces data frame, such as [export_traces()] output, with `model`,
#'     `input_tokens`, `output_tokens` and `cost` columns (one row per model);
#'   * a cost summary from [get_cost()] or an [evaluate()] result (a single
#'     row with the total price, and model and token counts unknown). When the
#'     total cost is `NA`, `price` is formatted as `"$0.00"`.
#' @param source Label for the `source` column (default `"solver"`, the
#'   vitals convention; vitals also uses `"scorer"`).
#' @param ... Unused.
#'
#' @return A tibble with columns `source`, `provider` (guessed from the model
#'   name), `model`, `input` and `output` (token counts, `NA` when unknown),
#'   and `price` (text such as `"$0.01"`).
#'
#' @family integrations
#' @export
#' @examples
#' traces <- data.frame(
#'   model = c("gpt-6-luna", "gpt-6-luna", "claude-sonnet-4-5"),
#'   input_tokens = c(12000L, 8000L, 20000L),
#'   output_tokens = c(3000L, 2500L, 6000L),
#'   cost = c(0.21, 0.15, 0.42)
#' )
#' as_vitals_cost(traces)
#'
#' # Nothing has run in this session yet
#' as_vitals_cost(session_cost())
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   classifier <- module(signature("text -> sentiment"))
#'   testset <- data.frame(
#'     text = c("Great!", "Terrible."),
#'     sentiment = c("positive", "negative")
#'   )
#'   result <- evaluate(
#'     classifier,
#'     testset,
#'     metric = metric_exact_match(field = "sentiment"),
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   as_vitals_cost(result)
#' }
#' }
as_vitals_cost <- function(x, source = "solver", ...) {
  UseMethod("as_vitals_cost")
}

#' @export
as_vitals_cost.dsprrr_session_cost <- function(x, source = "solver", ...) {
  if (nrow(x$by_model) == 0) {
    return(empty_vitals_cost())
  }

  tibble::tibble(
    source = rep(source, nrow(x$by_model)),
    provider = vapply(
      x$by_model$model,
      infer_provider_from_model,
      character(1)
    ),
    model = x$by_model$model,
    input = as.integer(x$by_model$tokens_in),
    output = as.integer(x$by_model$tokens_out),
    price = vapply(
      x$by_model$cost,
      format_price,
      character(1)
    )
  )
}

#' @export
as_vitals_cost.dsprrr_cost_summary <- function(x, source = "solver", ...) {
  # Cost summary doesn't have per-model breakdown, aggregate to single row
  if (nrow(x$costs) == 0 || isTRUE(x$total == 0)) {
    return(empty_vitals_cost())
  }

  tibble::tibble(
    source = source,
    provider = "unknown",
    model = "unknown",
    input = NA_integer_,
    output = NA_integer_,
    price = format_price(x$total)
  )
}

#' @export
as_vitals_cost.dsprrr_evaluation <- function(x, source = "solver", ...) {
  cost_summary <- get_cost(x)
  as_vitals_cost(cost_summary, source = source, ...)
}

#' @export
as_vitals_cost.data.frame <- function(x, source = "solver", ...) {
  # Assume this is a traces tibble from export_traces()
  required_cols <- c("model", "input_tokens", "output_tokens", "cost")
  if (!all(required_cols %in% names(x))) {
    cli::cli_abort(c(
      "Data frame must have trace columns",
      "i" = "Required: {.field {required_cols}}",
      "x" = "Missing: {.field {setdiff(required_cols, names(x))}}"
    ))
  }

  if (nrow(x) == 0) {
    return(empty_vitals_cost())
  }

  # Aggregate by model
  models <- unique(x$model)

  tibble::tibble(
    source = rep(source, length(models)),
    provider = vapply(models, infer_provider_from_model, character(1)),
    model = models,
    input = vapply(
      models,
      function(m) as.integer(sum(x$input_tokens[x$model %in% m])),
      integer(1)
    ),
    output = vapply(
      models,
      function(m) as.integer(sum(x$output_tokens[x$model %in% m])),
      integer(1)
    ),
    price = vapply(
      models,
      function(m) format_price(sum(x$cost[x$model == m], na.rm = TRUE)),
      character(1)
    )
  )
}

#' @export
as_vitals_cost.default <- function(x, source = "solver", ...) {
  cli::cli_abort(c(
    "Cannot convert {.cls {class(x)[1]}} to vitals cost format",
    "i" = "Expected: dsprrr_session_cost, dsprrr_cost_summary, dsprrr_evaluation, or traces data frame"
  ))
}

#' Format price as string
#' @noRd
format_price <- function(cost) {
  if (is.na(cost) || cost == 0) {
    return("$0.00")
  }
  sprintf("$%.2f", cost)
}

#' Infer provider from model name
#' @noRd
infer_provider_from_model <- function(model) {
  if (is.na(model) || model == "unknown") {
    return("unknown")
  }

  model_lower <- tolower(model)

  if (grepl("^gpt|^o[0-9]|^text-|^davinci|^curie|^babbage|^ada", model_lower)) {
    return("OpenAI")
  }
  if (grepl("^claude", model_lower)) {
    return("Anthropic")
  }
  if (grepl("^gemini|^palm", model_lower)) {
    return("Google")
  }
  if (grepl("^deepseek", model_lower)) {
    return("DeepSeek")
  }
  if (grepl("^grok", model_lower)) {
    return("xAI")
  }
  if (grepl("^llama|^mistral|^mixtral", model_lower)) {
    return("Meta/Mistral")
  }

  "unknown"
}


#' Summarize a traces data frame
#'
#' @description
#' `summarize_traces_df()` totals tokens, cost and latency over a traces data
#' frame. It is the data frame version of [summarize_traces()], which takes a
#' module; use it for traces exported with [export_traces()] or converted from
#' vitals with [as_dsprrr_traces()].
#'
#' A token total is `NA` if any row's count is unknown. The average per request
#' uses only rows with a known count. The total cost is `NA` if any row's cost
#' is unknown.
#'
#' Total row latency is `NA` if any row lacks a measurement. The average
#' uses only measured rows and is `NA` if there are none. Concurrent calls
#' can overlap, so the sum of row latencies can exceed elapsed time.
#'
#' @param traces A traces data frame with `input_tokens`, `output_tokens`,
#'   `total_tokens`, `latency_ms`, `cost` and, optionally, `model` columns.
#'
#' @return A `dsprrr_trace_summary` list with `n_traces`, `total_tokens`,
#'   `total_input_tokens`, `total_output_tokens`, `total_cost`,
#'   `total_latency_ms`, `avg_latency_ms`, `avg_tokens_per_request`,
#'   `token_breakdown` (input, output and their ratio) and `model_usage` (a
#'   data frame of requests per model).
#'
#' @family integrations
#' @export
#' @examples
#' traces <- data.frame(
#'   model = c("gpt-6-luna", "gpt-6-luna"),
#'   input_tokens = c(52L, 55L),
#'   output_tokens = c(6L, 7L),
#'   total_tokens = c(58L, 62L),
#'   latency_ms = c(820, 640),
#'   cost = c(0.0001, 0.0001)
#' )
#' summary <- summarize_traces_df(traces)
#' summary$total_tokens
#' summary$model_usage
summarize_traces_df <- function(traces) {
  if (!is.data.frame(traces)) {
    cli::cli_abort("traces must be a data frame")
  }

  n <- nrow(traces)
  if (n == 0) {
    return(structure(
      list(
        n_traces = 0L,
        total_tokens = 0L,
        total_input_tokens = 0L,
        total_output_tokens = 0L,
        total_cost = 0,
        total_latency_ms = 0,
        avg_latency_ms = NA_real_,
        avg_tokens_per_request = NA_real_,
        token_breakdown = list(input = 0L, output = 0L, ratio = NA_real_),
        model_usage = tibble::tibble(
          model = character(0),
          n_requests = integer(0)
        )
      ),
      class = "dsprrr_trace_summary"
    ))
  }

  unknown <- rep(NA_integer_, n)
  input_tokens <- traces$input_tokens %||% unknown
  output_tokens <- traces$output_tokens %||% unknown
  row_tokens <- traces$total_tokens %||% unknown
  row_tokens <- ifelse(
    is.na(row_tokens),
    input_tokens + output_tokens,
    row_tokens
  )
  total_input <- sum(input_tokens)
  total_output <- sum(output_tokens)
  total_tokens <- sum(row_tokens)

  latency <- traces$latency_ms %||% NA_real_
  total_cost <- sum_cost_values(traces[["cost"]] %||% NA_real_)

  # Model usage breakdown
  if ("model" %in% names(traces)) {
    model_counts <- table(traces$model)
    model_usage <- tibble::tibble(
      model = names(model_counts),
      n_requests = as.integer(model_counts)
    )
  } else {
    model_usage <- tibble::tibble(
      model = character(0),
      n_requests = integer(0)
    )
  }

  structure(
    list(
      n_traces = n,
      total_tokens = total_tokens,
      total_input_tokens = total_input,
      total_output_tokens = total_output,
      total_cost = total_cost,
      total_latency_ms = sum(latency),
      avg_latency_ms = mean_known(latency),
      avg_tokens_per_request = mean_known(row_tokens),
      token_breakdown = list(
        input = total_input,
        output = total_output,
        ratio = token_ratio(total_input, total_output)
      ),
      model_usage = model_usage
    ),
    class = "dsprrr_trace_summary"
  )
}
