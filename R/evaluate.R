#' Score a module on a dataset
#'
#' @description
#' `evaluate()` runs a module on every row of a data frame (as
#' [run_dataset()] does), scores each output with a metric, and returns the
#' mean score together with the per-row scores, predictions and errors.
#'
#' @param module A module, such as one created with [module()] or
#'   [module_fn()].
#' @param ... Arguments for the evaluation:
#'   - `data` (required, second argument): a data frame with one column per
#'     signature input, plus the columns the metric compares against.
#'   - `metric` (required): a function called as `metric(prediction, expected)`
#'     for each row, where `prediction` is the row's output (a named list, as
#'     returned by [run()]) and `expected` is the whole data row as a one-row
#'     data frame. It returns a logical or numeric score, or
#'     `list(score = , feedback = )`. Built-in metrics take `field` to name the
#'     output and column to compare, as in
#'     `metric_exact_match(field = "sentiment")`. Metrics made with
#'     [metric_with_trace()] also receive the row's execution trace.
#'   - `epochs`: how many times to run every row (default `1L`). Epochs after
#'     the first use their own cache partition, so each samples fresh
#'     responses. Repeating the same `evaluate()` call replays all epochs from
#'     the cache; pass `.cache = FALSE` to sample again.
#'   - `.cache`: `NULL` (the default) follows [configure_cache()]; `FALSE`
#'     skips the response cache.
#'   - `.llm`, `.concurrency`, `.progress`, `.trace_context`: as in
#'     [run_dataset()].
#'   - `.return_format`: `"structured"` (the default) or `"simple"`, which
#'     leaves out `metadata`, `traces`, `epoch_traces` and `data`.
#'
#' @details
#' A row whose call fails, or whose metric errors, gets an `NA` score and is
#' counted in `n_errors`; `mean_score` counts it as 0, so failures lower the
#' score instead of disappearing from it. Metric errors also raise a warning.
#'
#' @return A list of class `dsprrr_evaluation` with:
#'   - `mean_score`: the mean score, with failed rows counted as 0. With
#'     `epochs > 1`, the mean over every row and epoch.
#'   - `scores`: one score per row (logical scores become 0 or 1), `NA` for
#'     failed rows. With `epochs > 1`, each row's mean across epochs, `NA` if
#'     any epoch failed.
#'   - `predictions`: one output per row.
#'   - `n_evaluated`: rows with a score.
#'   - `n_errors`: rows where the call or the metric failed, with the messages
#'     in `errors`. `n_run_errors`/`run_errors` and
#'     `n_metric_errors`/`metric_errors` separate the two kinds.
#'   - `total_cost`: total cost of the model calls, `NA` when any cost is
#'     unknown.
#'   - `feedbacks`: the feedback text from metrics that return
#'     `list(score = , feedback = )` (see [metric_with_feedback()]), otherwise
#'     `NA`.
#'   - `program_artifact_id`, `trace_context`: the program's identity and the
#'     caller's correlation context.
#'   - `metadata`: one list of call metadata per row.
#'   - `traces`: one execution trace per row, as passed to trace-aware
#'     metrics. Traces can contain prompts, inputs and responses.
#'   - `data`: the result of `run_dataset(.return_format = "structured")`.
#'
#'   With `epochs > 1`, the list also has `epoch_scores` (one score vector per
#'   epoch), `score_std` (the standard deviation of the epoch means), `ci_95`
#'   (a 95% confidence interval for `mean_score`) and `epoch_traces`; the
#'   `predictions`, `metadata`, `traces` and `data` come from the last epoch.
#'   For structured results, [get_batch_metadata()] returns native ellmer
#'   wave timings across all epochs. The timing on `data` covers only the
#'   last epoch. An empty `data` gives a warning and an `NA` mean score.
#'
#' @seealso [optimize_grid()] and [compile()], which use `evaluate()` to
#'   compare candidate programs.
#' @family execution
#' @family metrics
#' @examples
#' # A keyword rule stands in for a model, so this example runs offline
#' rule <- module_fn(
#'   "text -> sentiment",
#'   function(text) {
#'     if (grepl("love|great", text, ignore.case = TRUE)) "positive" else "negative"
#'   }
#' )
#' testset <- data.frame(
#'   text = c("I love it!", "Awful.", "Great value", "Not great"),
#'   sentiment = c("positive", "negative", "positive", "negative")
#' )
#'
#' result <- evaluate(rule, testset, metric = metric_exact_match(field = "sentiment"))
#' result
#' result$scores
#'
#' # A custom metric gets the prediction and the whole data row
#' same_label <- function(prediction, expected) {
#'   prediction$sentiment == expected$sentiment
#' }
#' evaluate(rule, testset, metric = same_label)$mean_score
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   classifier <- module(
#'     signature("text -> sentiment: enum('positive', 'negative')")
#'   )
#'   llm <- ellmer::chat_openai(model = "gpt-6-luna")
#'   result <- evaluate(
#'     classifier,
#'     testset,
#'     metric = metric_exact_match(field = "sentiment"),
#'     .llm = llm
#'   )
#'   result$n_errors
#'
#'   # Run every row three times to see how much the score varies
#'   repeated <- evaluate(
#'     classifier,
#'     testset,
#'     metric = metric_exact_match(field = "sentiment"),
#'     .llm = llm,
#'     epochs = 3L
#'   )
#'   repeated$ci_95
#' }
#' }
#' @export
evaluate <- function(module, ...) {
  UseMethod("evaluate")
}

# Capture a trace boundary that also works for modules with bounded retention.
evaluation_trace_cursor <- function(module) {
  traces <- module$state$traces %||% list()
  sequence <- module$state$trace_sequence %||% NULL
  if (
    is.numeric(sequence) &&
      length(sequence) == 1L &&
      !is.na(sequence) &&
      is.finite(sequence) &&
      sequence >= 0
  ) {
    return(list(length = length(traces), sequence = as.numeric(sequence)))
  }
  length(traces)
}


# Return trace indices added after a cursor, including when old retained traces
# were evicted and list length therefore stayed constant.
evaluation_trace_indices <- function(module, cursor) {
  traces <- module$state$traces %||% list()
  if (is.list(cursor) && !is.null(cursor$sequence)) {
    sequence <- module$state$trace_sequence %||% cursor$sequence
    added <- as.numeric(sequence) - as.numeric(cursor$sequence)
    if (!is.finite(added) || added <= 0 || length(traces) == 0L) {
      return(integer())
    }
    retained <- min(length(traces), floor(added))
    return(seq.int(length(traces) - retained + 1L, length(traces)))
  }
  trace_count_before <- as.integer(cursor)
  if (length(traces) <= trace_count_before) {
    return(integer())
  }
  seq.int(trace_count_before + 1L, length(traces))
}


# Return only traces recorded during one evaluation epoch. The boundary is
# important for reused modules and cache hits: no earlier trace can leak into a
# later metric invocation.
new_evaluation_trace_events <- function(module, trace_count_before) {
  traces <- module$state$traces %||% list()
  indices <- evaluation_trace_indices(module, trace_count_before)
  if (length(indices) == 0L) {
    return(list())
  }
  traces[indices]
}

# Project the most recent module event onto the row-level metadata surface used
# by trace-aware metrics. Some internal callers execute `run()` in simple mode,
# where structured result metadata is unavailable even though the trace event
# contains the same observability fields.
program_trace_event_metadata <- function(events) {
  if (!is.list(events) || length(events) == 0L) {
    return(list())
  }
  event <- events[[length(events)]]
  if (!is.list(event)) {
    return(list())
  }

  metadata <- event$metadata %||% list()
  if (!is.list(metadata)) {
    metadata <- list()
  }
  fields <- c(
    "prompt_length",
    "input_tokens",
    "output_tokens",
    "cached_input_tokens",
    "total_tokens",
    "cost",
    "duration_s",
    "latency_ms",
    "model"
  )
  token_fields <- c(
    "input_tokens",
    "output_tokens",
    "cached_input_tokens",
    "total_tokens"
  )
  for (field in fields) {
    value <- event[[field]]
    if (is.null(value) && field %in% token_fields && is.list(event$tokens)) {
      value <- event$tokens[[field]]
    }
    if (is.null(metadata[[field]]) && !is.null(value)) {
      metadata[[field]] <- value
    }
  }
  if (is.null(metadata$prompt_length) && is.character(event$prompt)) {
    metadata$prompt_length <- nchar(paste(event$prompt, collapse = "\n"))
  }
  metadata
}

# Extract the row index added by run_dataset() to each top-level trace. Pipeline
# and iterative modules keep their component calls inside that row event.
evaluation_trace_row <- function(event) {
  if (!is.list(event)) {
    return(NA_integer_)
  }
  candidate <- event$metadata$batch_index %||%
    event$aggregated$batch_index %||%
    NA_integer_
  if (length(candidate) != 1L || is.na(candidate)) {
    return(NA_integer_)
  }
  suppressWarnings(as.integer(candidate))
}

# Group top-level trace events by the batch index required by run_dataset().
align_evaluation_trace_events <- function(events, n_rows) {
  aligned <- vector("list", n_rows)
  if (n_rows == 0L || length(events) == 0L) {
    return(aligned)
  }

  event_rows <- vapply(events, evaluation_trace_row, integer(1))
  indexed <- which(!is.na(event_rows) & event_rows >= 1L & event_rows <= n_rows)
  for (event_index in indexed) {
    row_index <- event_rows[[event_index]]
    aligned[[row_index]] <- append(
      aligned[[row_index]],
      list(events[[event_index]])
    )
  }

  aligned
}

# Aggregate attempted scores without rewarding failures. Raw score vectors keep
# NA for diagnostics, but every NA contributes zero to performance summaries.
failure_adjusted_mean <- function(scores) {
  if (length(scores) == 0) {
    return(NA_real_)
  }

  adjusted_scores <- scores
  adjusted_scores[is.na(adjusted_scores)] <- 0
  result <- mean(adjusted_scores)

  if (is.finite(result)) result else NA_real_
}

# Compute every multi-epoch performance statistic from the same estimand: each
# attempted row-epoch is one observation and failures contribute zero. Epochs
# are required to have equal lengths before this helper is called, so the mean
# of epoch means is also the mean over all attempted row-epoch observations.
summarize_epoch_scores <- function(epoch_scores) {
  epoch_means <- vapply(
    epoch_scores,
    failure_adjusted_mean,
    numeric(1)
  )

  mean_score <- if (length(epoch_means) == 0 || anyNA(epoch_means)) {
    NA_real_
  } else {
    mean(epoch_means)
  }

  no_uncertainty <- list(
    epoch_means = epoch_means,
    mean_score = mean_score,
    score_std = NA_real_,
    ci_95 = c(lower = NA_real_, upper = NA_real_)
  )

  if (length(epoch_means) < 2 || is.na(mean_score)) {
    return(no_uncertainty)
  }

  score_std <- stats::sd(epoch_means)
  if (!is.finite(score_std)) {
    return(no_uncertainty)
  }

  standard_error <- score_std / sqrt(length(epoch_means))
  degrees_freedom <- length(epoch_means) - 1L
  margin <- stats::qt(0.975, df = degrees_freedom) * standard_error
  ci_95 <- c(
    lower = mean_score - margin,
    upper = mean_score + margin
  )

  if (!all(is.finite(ci_95))) {
    ci_95[] <- NA_real_
  }

  list(
    epoch_means = epoch_means,
    mean_score = mean_score,
    score_std = score_std,
    ci_95 = ci_95
  )
}

#' Evaluate an R6 Module
#'
#' @exportS3Method
#' @noRd
evaluate.Module <- function(
  module,
  data,
  metric,
  .llm = NULL,
  .concurrency = NULL,
  .progress = TRUE,
  .return_format = c("structured", "simple"),
  epochs = 1L,
  .trace_row_ids = NULL,
  .propagate_provider_errors = FALSE,
  ...,
  .trace_context = list(),
  .trace_epoch = NULL
) {
  validate_runtime_dot_arguments(
    match.call(expand.dots = FALSE),
    allowed_names = ".cache"
  )
  trace_context_supplied <- !missing(.trace_context)
  trace_context <- trace_context_resolve(
    .trace_context,
    supplied = trace_context_supplied
  )
  trace_cursor <- evaluation_trace_cursor(module)
  previous_trace_context <- trace_context_enter(
    trace_context,
    program = module,
    inherit_program_id = !trace_context_supplied
  )
  invocation_trace_fields <- trace_context_fields()
  on.exit(
    {
      trace_context_restore(previous_trace_context)
      trace_context_annotate_module_traces(
        module,
        trace_cursor,
        fields = invocation_trace_fields
      )
    },
    add = TRUE
  )

  .concurrency <- resolve_concurrency_control(.concurrency)
  .return_format <- match.arg(.return_format)
  if (
    !is.logical(.propagate_provider_errors) ||
      length(.propagate_provider_errors) != 1L ||
      is.na(.propagate_provider_errors)
  ) {
    cli::cli_abort(
      "{.arg .propagate_provider_errors} must be TRUE or FALSE",
      class = "dsprrr_evaluation_argument_error"
    )
  }

  # Validate epochs
  epochs <- as.integer(epochs)
  if (length(epochs) != 1 || epochs < 1) {
    cli::cli_abort(c(
      "{.arg epochs} must be a positive integer",
      "x" = "Got {epochs}",
      "i" = "Use epochs = 1L for single evaluation or epochs > 1 for multiple runs"
    ))
  }

  if (!is.data.frame(data)) {
    cli::cli_abort(c(
      "{.arg data} must be a data frame or tibble",
      "x" = "Got {.cls {class(data)[1]}}",
      "i" = "Use {.code data.frame()} or {.code tibble::tibble()} to create one"
    ))
  }
  if (is.null(.trace_row_ids)) {
    .trace_row_ids <- seq_len(nrow(data))
  }
  valid_trace_row_ids <- is.numeric(.trace_row_ids) &&
    length(.trace_row_ids) == nrow(data) &&
    !anyNA(.trace_row_ids) &&
    all(is.finite(.trace_row_ids)) &&
    all(.trace_row_ids == floor(.trace_row_ids)) &&
    all(.trace_row_ids >= 1) &&
    all(.trace_row_ids <= .Machine$integer.max) &&
    !anyDuplicated(.trace_row_ids)
  if (!valid_trace_row_ids) {
    cli::cli_abort(
      "Internal trace row IDs must be unique positive integers aligned with {.arg data}",
      class = "dsprrr_evaluation_trace_row_error"
    )
  }
  .trace_row_ids <- as.integer(.trace_row_ids)
  if (!is.function(metric)) {
    cli::cli_abort(c(
      "{.arg metric} must be a function",
      "x" = "Got {.cls {class(metric)[1]}}",
      "i" = "Use a metric from {.code metric_exact_match()}, {.code metric_contains()}, etc.",
      "i" = "Or provide a custom function: {.code function(prediction, row) ...}"
    ))
  }

  if (nrow(data) == 0) {
    cli::cli_warn("Empty data provided")
    return(structure(
      list(
        mean_score = NA_real_,
        scores = numeric(0),
        predictions = list(),
        metadata = list(),
        n_evaluated = 0L,
        n_errors = 0L,
        errors = character(),
        n_run_errors = 0L,
        run_errors = character(),
        n_metric_errors = 0L,
        metric_errors = character(),
        total_cost = 0,
        feedbacks = character(),
        traces = list(),
        data = data,
        program_artifact_id = current_trace_program_artifact_id(),
        trace_context = current_trace_context()
      ),
      class = "dsprrr_evaluation"
    ))
  }

  # Checkpointed evaluations run each epoch separately. Keep the original
  # coordinates for traces and diagnostics, but index results locally.
  trace_epochs <- .trace_epoch$total %||% epochs
  run_evaluation_body <- function() {
    # Run evaluation for each epoch
    epoch_results <- vector("list", epochs)

    for (local_epoch in seq_len(epochs)) {
      epoch <- .trace_epoch$index %||% local_epoch
      # Show progress for multi-epoch runs
      if (epochs > 1 && .progress) {
        cli::cli_alert_info("Running epoch {epoch}/{epochs}")
      }

      epoch_results[[local_epoch]] <- lifecycle_with_span(
        component_kind = "evaluation_epoch",
        component_name = paste0("epoch_", epoch),
        attributes = list(
          epoch = as.integer(epoch),
          n_epochs = as.integer(trace_epochs),
          n_examples = nrow(data)
        ),
        module = module,
        expr = {
          # Execute module with error handling. Epochs after the first use
          # their own cache partition, so they sample fresh responses instead
          # of replaying epoch 1 from the cache.
          trace_count_before <- evaluation_trace_cursor(module)
          epoch_scope <- if (local_epoch > 1L) {
            paste0("epoch-", local_epoch)
          } else {
            NULL
          }
          evaluated <- with_rollout_scope(
            epoch_scope,
            tryCatch(
              {
                evaluated <- do.call(
                  run_dataset,
                  c(
                    list(
                      module = module,
                      data = data,
                      .llm = .llm,
                      .concurrency = .concurrency,
                      .progress = .progress && epochs == 1,
                      .return_format = "structured"
                    ),
                    list(...)
                  )
                )
                if (isTRUE(.propagate_provider_errors)) {
                  conditions <- attr(
                    evaluated,
                    "dsprrr_error_conditions",
                    exact = TRUE
                  ) %||%
                    list()
                  for (condition in conditions) {
                    provider_condition <- run_provider_error_condition(
                      condition
                    )
                    if (!is.null(provider_condition)) {
                      stop(provider_condition)
                    }
                  }
                }
                evaluated
              },
              error = function(e) {
                provider_condition <- run_provider_error_condition(e)
                if (!is.null(provider_condition)) {
                  stop(provider_condition)
                }
                cli::cli_abort(c(
                  "Epoch {epoch}/{trace_epochs} failed during module execution",
                  "x" = conditionMessage(e),
                  "i" = "Successfully completed {epoch - 1} epoch(s) before failure",
                  "i" = "Consider reducing dataset size or using sequential execution"
                ))
              }
            )
          )

          predictions <- evaluated$result
          metadata <- if (".metadata" %in% names(evaluated)) {
            evaluated$.metadata
          } else {
            replicate(nrow(evaluated), list(), simplify = FALSE)
          }
          row_trace_events <- attr(
            evaluated,
            "dsprrr_row_trace_events",
            exact = TRUE
          )
          if (
            !is.list(row_trace_events) ||
              length(row_trace_events) != nrow(evaluated)
          ) {
            row_trace_events <- align_evaluation_trace_events(
              new_evaluation_trace_events(module, trace_count_before),
              nrow(evaluated)
            )
          }

          scores <- numeric(nrow(evaluated))
          run_errors <- vapply(
            metadata,
            function(item) {
              error <- item$error %||% ""
              if (length(error) == 0 || is.na(error[[1]])) {
                ""
              } else {
                as.character(error[[1]])
              }
            },
            character(1)
          )
          metric_errors <- character(nrow(evaluated))
          errors <- run_errors
          feedbacks <- rep(NA_character_, nrow(evaluated))
          traces <- vector("list", nrow(evaluated))
          total_cost <- sum_cost_values(vapply(
            metadata,
            function(item) item$cost %||% NA_real_,
            numeric(1)
          ))

          for (i in seq_len(nrow(evaluated))) {
            expected_row <- data[i, , drop = FALSE]
            prediction <- predictions[[i]]
            program_trace <- new_program_trace(
              events = row_trace_events[[i]] %||% list(),
              metadata = metadata[[i]],
              row_id = .trace_row_ids[[i]],
              epoch = epoch
            )
            traces[[i]] <- program_trace

            # Preserve the primary module/provider failure. Calling the metric
            # with an NA prediction would replace the useful run error with a
            # secondary one.
            if (nzchar(run_errors[i])) {
              scores[i] <- NA_real_
              lifecycle_emit(
                component_kind = "evaluation_example",
                component_name = paste0("example_", .trace_row_ids[[i]]),
                phase = "error",
                status = "error",
                error = run_errors[i],
                usage = lifecycle_build_usage(metadata = metadata[[i]]),
                attributes = list(
                  example_index = as.integer(i),
                  row_id = .trace_row_ids[[i]],
                  epoch = as.integer(epoch),
                  score = NA_real_
                ),
                module = module
              )
              next
            }

            scores[i] <- tryCatch(
              {
                normalized <- normalize_metric_result(
                  invoke_metric(
                    metric,
                    prediction,
                    expected_row,
                    program_trace
                  )
                )
                feedbacks[i] <- normalized$feedback
                normalized$score
              },
              error = function(e) {
                metric_errors[i] <<- e$message
                errors[i] <<- e$message

                # Include epoch context in error message
                epoch_context <- if (trace_epochs > 1) {
                  paste0(" (epoch ", epoch, "/", trace_epochs, ")")
                } else {
                  ""
                }

                cli::cli_warn(
                  c(
                    "Metric evaluation failed for row {i}{epoch_context}",
                    "x" = e$message
                  ),
                  class = "dsprrr_metric_error"
                )
                NA_real_
              }
            )
            example_failed <- nzchar(metric_errors[i])
            lifecycle_emit(
              component_kind = "evaluation_example",
              component_name = paste0("example_", .trace_row_ids[[i]]),
              phase = if (example_failed) "error" else "event",
              status = if (example_failed) "error" else "ok",
              error = if (example_failed) metric_errors[i] else NULL,
              usage = lifecycle_build_usage(metadata = metadata[[i]]),
              attributes = list(
                example_index = as.integer(i),
                row_id = .trace_row_ids[[i]],
                epoch = as.integer(epoch),
                score = scores[i]
              ),
              payload = list(prediction = prediction),
              module = module
            )
          }

          list(
            scores = scores,
            predictions = predictions,
            metadata = metadata,
            errors = errors,
            run_errors = run_errors,
            metric_errors = metric_errors,
            total_cost = total_cost,
            feedbacks = feedbacks,
            traces = traces,
            evaluated = evaluated
          )
        },
        on_end = function(ep) {
          list(
            usage = lifecycle_build_usage(cost = ep$total_cost),
            attributes = list(
              mean_score = failure_adjusted_mean(ep$scores),
              n_evaluated = sum(!is.na(ep$scores)),
              n_errors = sum(is.na(ep$scores))
            )
          )
        }
      )
    }

    # Aggregate across epochs
    # For single epoch, use the epoch 1 results directly
    # For multiple epochs, aggregate scores and use last epoch's predictions/metadata
    if (epochs == 1) {
      scores <- epoch_results[[1]]$scores
      predictions <- epoch_results[[1]]$predictions
      metadata <- epoch_results[[1]]$metadata
      errors <- epoch_results[[1]]$errors
      run_errors <- epoch_results[[1]]$run_errors
      metric_errors <- epoch_results[[1]]$metric_errors
      feedbacks <- epoch_results[[1]]$feedbacks
      traces <- epoch_results[[1]]$traces
      evaluated <- epoch_results[[1]]$evaluated
    } else {
      # Extract scores from all epochs (computed once, reused later)
      all_epoch_scores <- lapply(epoch_results, function(x) x$scores)

      # Validate all epochs have same length
      epoch_lengths <- lengths(all_epoch_scores)
      if (length(unique(epoch_lengths)) > 1) {
        cli::cli_abort(c(
          "Epochs produced inconsistent result lengths",
          "x" = "Expected all epochs to evaluate {nrow(data)} examples",
          "i" = "Epoch lengths: {paste(epoch_lengths, collapse = ', ')}",
          "i" = "This indicates a bug in run_dataset() or data corruption"
        ))
      }

      # Compute mean score per example across epochs
      # Mark as NA if ANY epoch failed (conservative approach to not hide intermittent failures)
      scores <- vapply(
        seq_len(nrow(data)),
        function(i) {
          epoch_scores_i <- vapply(
            all_epoch_scores,
            function(s) s[i],
            numeric(1)
          )
          # If any epoch failed, mark this row as failed
          if (anyNA(epoch_scores_i)) {
            NA_real_
          } else {
            mean(epoch_scores_i)
          }
        },
        numeric(1)
      )

      # Aggregate error channels across all epochs. A row has an error if it
      # failed in any epoch, while preserving whether execution or scoring failed.
      aggregate_epoch_errors <- function(field) {
        all_errors <- character(nrow(data))
        for (i in seq_len(nrow(data))) {
          epoch_errors_i <- character(0)
          for (epoch_idx in seq_along(epoch_results)) {
            err <- epoch_results[[epoch_idx]][[field]][i]
            if (!is.na(err) && err != "") {
              epoch_errors_i <- c(
                epoch_errors_i,
                paste0("Epoch ", epoch_idx, ": ", err)
              )
            }
          }
          if (length(epoch_errors_i) > 0) {
            all_errors[i] <- paste(epoch_errors_i, collapse = "; ")
          }
        }
        all_errors
      }
      errors <- aggregate_epoch_errors("errors")
      run_errors <- aggregate_epoch_errors("run_errors")
      metric_errors <- aggregate_epoch_errors("metric_errors")

      # Use last epoch's predictions, metadata, and feedback for the result
      predictions <- epoch_results[[epochs]]$predictions
      metadata <- epoch_results[[epochs]]$metadata
      feedbacks <- epoch_results[[epochs]]$feedbacks
      traces <- epoch_results[[epochs]]$traces
      evaluated <- epoch_results[[epochs]]$evaluated
    }

    total_cost <- sum_cost_values(vapply(
      epoch_results,
      function(result) result$total_cost,
      numeric(1)
    ))

    epoch_summary <- if (epochs > 1) {
      summarize_epoch_scores(all_epoch_scores)
    } else {
      NULL
    }

    # Optimizers select on `mean_score`, so failures must contribute zero instead
    # of disappearing. For multiple epochs, use the same row-epoch estimand as
    # the uncertainty statistics rather than the diagnostic per-row `scores`.
    mean_score <- if (epochs > 1) {
      epoch_summary$mean_score
    } else {
      failure_adjusted_mean(scores)
    }
    n_evaluated <- sum(!is.na(scores))
    n_errors <- sum(is.na(scores))
    n_run_errors <- sum(nzchar(run_errors))
    n_metric_errors <- sum(nzchar(metric_errors))

    # Build result based on return format
    result <- list(
      mean_score = mean_score,
      scores = scores,
      predictions = predictions,
      n_evaluated = n_evaluated,
      n_errors = n_errors,
      errors = errors[errors != ""],
      n_run_errors = n_run_errors,
      run_errors = run_errors[run_errors != ""],
      n_metric_errors = n_metric_errors,
      metric_errors = metric_errors[metric_errors != ""],
      total_cost = total_cost,
      feedbacks = feedbacks,
      program_artifact_id = current_trace_program_artifact_id(),
      trace_context = current_trace_context()
    )

    # Add epoch-specific statistics when epochs > 1
    if (epochs > 1) {
      # Use all_epoch_scores already computed during aggregation
      result$epoch_scores <- all_epoch_scores
      result$score_std <- epoch_summary$score_std
      result$ci_95 <- epoch_summary$ci_95

      degrees_freedom <- epochs - 1L
      if (degrees_freedom < 3L && !is.na(result$score_std)) {
        cli::cli_warn(c(
          "Confidence intervals computed with only {epochs} epochs (df={degrees_freedom})",
          "i" = "Consider using epochs >= 5 for reliable statistical inference",
          "i" = "Current CI may be extremely wide and unreliable"
        ))
      }
    }

    # Add metadata and data for structured format
    if (.return_format == "structured") {
      result$metadata <- metadata
      result$traces <- traces
      if (epochs > 1) {
        result$epoch_traces <- lapply(epoch_results, `[[`, "traces")
      }
      result$data <- evaluated

      batches <- lapply(epoch_results, \(epoch) {
        get_batch_metadata(epoch$evaluated)
      })
      waves <- lapply(seq_along(batches), function(i) {
        lapply(batches[[i]]$waves, function(wave) {
          if (epochs > 1L) {
            wave$epoch <- i
          }
          wave
        })
      })
      if (any(lengths(waves) > 0L)) {
        attr(result, "dsprrr_batch_metadata") <- list(
          backend = "ellmer",
          waves = unlist(waves, recursive = FALSE)
        )
      }
    }

    structure(result, class = "dsprrr_evaluation")
  }

  lifecycle_with_span(
    component_kind = "evaluation",
    component_name = class(module)[1L],
    expr = run_evaluation_body(),
    attributes = list(
      module_class = class(module)[1L],
      n_examples = nrow(data),
      n_epochs = as.integer(trace_epochs)
    ),
    module = module,
    on_end = function(res) {
      list(
        usage = lifecycle_build_usage(cost = res$total_cost),
        attributes = list(
          mean_score = res$mean_score,
          n_evaluated = res$n_evaluated,
          n_errors = res$n_errors
        )
      )
    }
  )
}

#' Print method for dsprrr_evaluation
#' @param x A dsprrr_evaluation object
#' @param ... Additional arguments (unused)
#' @noRd
#' @export
print.dsprrr_evaluation <- function(x, ...) {
  cli::cli_h3("DSPrrr Evaluation Results")

  if (is.na(x$mean_score)) {
    cli::cli_alert_warning("No successful evaluations")
  } else {
    cli::cli_alert_success("Mean Score: {round(x$mean_score, 4)}")

    # Show epoch statistics if available
    if (!is.null(x$score_std)) {
      cli::cli_text("  SD: {round(x$score_std, 4)}")
    }
    if (!is.null(x$ci_95) && !anyNA(x$ci_95)) {
      cli::cli_text(
        "  95% CI: [{round(x$ci_95[1], 4)}, {round(x$ci_95[2], 4)}]"
      )
    }
  }

  # Show epoch info if multi-epoch evaluation
  if (!is.null(x$epoch_scores)) {
    cli::cli_text("{.field Epochs}: {length(x$epoch_scores)}")
  }

  cli::cli_text("{.field Evaluated}: {x$n_evaluated}")
  if (x$n_errors > 0) {
    cli::cli_alert_warning("{.field Errors}: {x$n_errors}")
    if (!is.null(x$n_run_errors) && x$n_run_errors > 0) {
      cli::cli_text("  Run: {x$n_run_errors}")
    }
    if (!is.null(x$n_metric_errors) && x$n_metric_errors > 0) {
      cli::cli_text("  Metric: {x$n_metric_errors}")
    }
  }

  if (length(x$scores) <= 10) {
    cli::cli_text(
      "{.field Scores}: {paste(round(x$scores, 3), collapse = ', ')}"
    )
  } else {
    cli::cli_text(
      "{.field Scores}: {paste(round(x$scores[1:5], 3), collapse = ', ')}, ... ({length(x$scores)} total)"
    )
  }

  invisible(x)
}
