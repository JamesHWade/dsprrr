#' Assert Wrapper Module
#'
#' @description
#' An R6 class that wraps any Module to validate outputs with assertions
#' and backtrack (retry) when hard assertions fail.
#'
#' @details
#' AssertModule implements DSPy-style assertions for output validation:
#' - **Hard assertions** (`assert_output`): Must be satisfied. Failures trigger
#'   retries with feedback about what went wrong.
#' - **Soft suggestions** (`suggest_output`): Log warnings but don't block execution.
#'
#' The execution flow is:
#' 1. Run the wrapped module
#' 2. Evaluate all assertions against the output
#' 3. Log any soft suggestion failures as warnings
#' 4. If hard assertions pass, return the result
#' 5. If hard assertions fail and retries remain, inject feedback and retry
#' 6. If max retries exceeded, either error or warn (based on configuration)
#'
#' @noRd
AssertModule <- R6::R6Class(
  "AssertModule",
  inherit = Module,
  public = list(
    #' @field module The wrapped module
    module = NULL,

    #' @field assertion_set Validation rules created by `assertion_set()`
    assertion_set = NULL,

    #' @field max_retries Maximum retry attempts
    max_retries = NULL,

    #' @field on_failure What to do when max retries exceeded: "error" or "warn"
    on_failure = NULL,

    #' @field feedback_template Template for feedback on assertion failure
    feedback_template = NULL,

    #' @description
    #' Initialize an Assert wrapper module
    #'
    #' @param module The module to wrap (must inherit from Module)
    #' @param assertions A list of assertion rules or the result of
    #'   `assertion_set()`
    #' @param max_retries Maximum number of retry attempts (default 3)
    #' @param on_failure What to do when max retries exceeded: "error" (default)
    #'   or "warn" (return best attempt with warning)
    #' @param feedback_template Template for feedback injection on retry.
    #'   Uses glue syntax with {failures} for failure messages.
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    #' @param attempt_temperature Optional finite non-negative temperature
    #'   scalar or one value for each possible attempt
    initialize = function(
      module,
      assertions,
      max_retries = 3L,
      on_failure = c("error", "warn"),
      feedback_template = NULL,
      config = list(),
      chat = NULL,
      attempt_temperature = NULL
    ) {
      # Validate module
      if (!inherits(module, "Module")) {
        cli::cli_abort(c(
          "module must be a Module object",
          "x" = "You provided: {.cls {class(module)[1]}}"
        ))
      }

      # Convert assertions to AssertionSet if needed
      if (S7::S7_inherits(assertions, AssertionSet)) {
        assertion_set <- assertions
      } else if (is.list(assertions)) {
        assertion_set <- assertion_set(assertions)
      } else {
        cli::cli_abort(c(
          "assertions must be a list of assertion rules or the result of {.fn assertion_set}",
          "x" = "You provided: {.cls {class(assertions)[1]}}"
        ))
      }

      on_failure <- match.arg(on_failure)

      config <- wrapper_attempt_config(
        config,
        attempt_temperature,
        as.integer(max_retries) + 1L
      )

      # Validate module's signature exists
      if (is.null(module$signature)) {
        cli::cli_abort(c(
          "Wrapped module must have a valid signature",
          "x" = "module$signature is NULL"
        ))
      }

      # Use module's signature
      super$initialize(
        signature = module$signature,
        config = config,
        chat = chat %||% module$chat
      )

      self$module <- module
      self$assertion_set <- assertion_set
      self$max_retries <- as.integer(max_retries)
      self$on_failure <- on_failure
      self$feedback_template <- feedback_template %||%
        paste0(
          "Your previous response did not satisfy the following requirements:\n",
          "{failures}\n\n",
          "Please generate a new response that satisfies ALL requirements."
        )

      # Store attempt history
      self$state$attempts <- list()
      self$state$assertion_results <- list()
    },

    #' @description
    #' Inputs the wrapped module fills in itself.
    #' @return A character vector.
    supplied_inputs = function() {
      supplied <- self$module$supplied_inputs()
      if ("assertion_feedback" %in% get_input_names(self$signature)) {
        supplied <- union(supplied, "assertion_feedback")
      }
      supplied
    },

    #' @description
    #' Execute the module with assertion validation and backtracking
    #'
    #' @param batch Named list or one-row data frame of inputs. Use
    #'   [run_dataset()] for multiple rows.
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param rollout_id Optional id inherited from an enclosing wrapper. Taken
    #'   as a formal (not via `...`) so nested wrappers don't pass it twice.
    #' @param ... Additional arguments passed to wrapped module
    #' @return Tibble with output, chat, metadata columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      rollout_id = NULL,
      ...
    ) {
      wrapper_validate_attempt_temperature(
        self$config$attempt_temperature,
        total_attempts = self$max_retries + 1L
      )
      inputs <- single_row_forward_inputs(batch, self)

      start_time <- Sys.time()
      attempts <- list()
      assertion_results_history <- list()
      module_errors <- list() # Track errors for debugging
      best_result <- NULL
      best_metadata <- NULL
      best_chat <- NULL
      best_assertion_result <- NULL
      best_traces <- NULL
      outer_collector <- dsprrr_context_get("bootstrap_trace_collector")
      current_batch <- wrapper_feedback_batch(
        batch,
        self$module,
        "assertion_feedback"
      )
      previous_feedback <- NULL

      for (i in seq_len(self$max_retries + 1)) {
        # +1 because first attempt isn't a "retry"
        # Inject feedback from previous failed assertion (if any)
        if (i > 1 && !is.null(previous_feedback)) {
          current_batch <- wrapper_feedback_batch(
            current_batch,
            self$module,
            "assertion_feedback",
            previous_feedback
          )
        }

        attempt_collector <- if (is.environment(outer_collector)) {
          new_staged_predictor_trace_collector(outer_collector)
        } else {
          NULL
        }

        # Run the wrapped module. rollout_id partitions the cache per attempt so
        # retries are not served identical cached responses. compose_* folds in
        # any inherited id so nesting stays unique.
        result <- tryCatch(
          {
            attempt_module <- wrapper_module_for_attempt(self, i)
            run_attempt <- function() {
              attempt_module$forward(
                current_batch,
                .llm = .llm,
                trace = FALSE,
                rollout_id = compose_rollout_id(rollout_id, i),
                ...
              )
            }
            if (is.environment(attempt_collector)) {
              with_dsprrr_context_sync(
                list(bootstrap_trace_collector = attempt_collector),
                run_attempt()
              )
            } else {
              run_attempt()
            }
          },
          error = function(e) {
            cli::cli_warn(c(
              "Attempt {i} failed in AssertModule",
              "x" = e$message
            ))
            # Track error for debugging
            module_errors[[length(module_errors) + 1]] <<- list(
              attempt = i,
              error = e$message,
              timestamp = Sys.time()
            )
            NULL
          }
        )

        if (is.null(result)) {
          next
        }

        # Extract prediction and metadata
        prediction <- result$output[[1]]
        metadata <- result$metadata[[1]]
        chat_obj <- result$chat[[1]]

        # Evaluate assertions
        assertion_result <- evaluate_assertion_set(
          self$assertion_set,
          prediction
        )
        assertion_results_history <- append(
          assertion_results_history,
          list(assertion_result)
        )

        # Log soft suggestion failures
        if (assertion_result$n_soft_failed > 0) {
          for (failure in assertion_result$soft_failures) {
            cli::cli_warn(c(
              "!" = "Suggestion not met: {failure$message}"
            ))
          }
        }

        # Record attempt
        attempt_entry <- list(
          attempt = i,
          prediction = prediction,
          metadata = metadata,
          hard_passed = assertion_result$all_passed,
          n_hard_failed = assertion_result$n_hard_failed,
          n_soft_failed = assertion_result$n_soft_failed,
          feedback = previous_feedback
        )
        attempts <- append(attempts, list(attempt_entry))

        # Track best result (prefer one with fewest hard failures)
        if (
          is.null(best_result) ||
            assertion_result$n_hard_failed < best_assertion_result$n_hard_failed
        ) {
          best_result <- prediction
          best_metadata <- metadata
          best_chat <- chat_obj
          best_assertion_result <- assertion_result
          best_traces <- attempt_collector
        }

        # If all hard assertions passed, we're done
        if (assertion_result$all_passed) {
          break
        }

        # Generate feedback for next attempt (only if there will be one)
        if (i <= self$max_retries) {
          previous_feedback <- private$generate_feedback(assertion_result)
        }
      }

      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      # Handle case where we never got a valid result
      if (is.null(best_result)) {
        error_msgs <- if (length(module_errors) > 0) {
          vapply(module_errors, function(e) e$error, character(1))
        } else {
          "No attempts completed successfully"
        }
        cli::cli_abort(c(
          "All attempts failed in AssertModule",
          "x" = error_msgs
        ))
      }

      # Handle case where assertions never passed after all retries
      if (!best_assertion_result$all_passed) {
        failure_msgs <- vapply(
          best_assertion_result$hard_failures,
          function(f) f$message,
          character(1)
        )
        if (self$on_failure == "error") {
          cli::cli_abort(c(
            "Assertions failed after {length(attempts)} attempt{?s}",
            "x" = failure_msgs
          ))
        } else {
          cli::cli_warn(c(
            "!" = "Assertions failed after {length(attempts)} attempt{?s}, returning best result",
            "x" = failure_msgs
          ))
        }
      }

      if (is.environment(outer_collector) && is.environment(best_traces)) {
        merge_predictor_trace_collector(outer_collector, best_traces)
      }

      usage <- aggregate_module_usage_metadata(
        lapply(attempts, function(attempt) attempt$metadata),
        unknown_attempt = length(module_errors) > 0L
      )

      # Create aggregated metadata
      final_metadata <- list(
        timestamp = end_time,
        model = best_metadata$model,
        n_attempts = length(attempts),
        assertions_passed = best_assertion_result$all_passed,
        n_hard_failed = best_assertion_result$n_hard_failed,
        n_soft_failed = best_assertion_result$n_soft_failed,
        input_tokens = usage$input_tokens,
        output_tokens = usage$output_tokens,
        cached_input_tokens = usage$cached_input_tokens,
        total_tokens = usage$total_tokens,
        cost = usage$cost,
        provider_calls = usage$provider_calls,
        latency_ms = latency_ms,
        module_errors = if (length(module_errors) > 0) module_errors else NULL
      )

      # Record trace with all attempts
      if (trace) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = best_result,
          attempts = attempts,
          assertion_results = assertion_results_history,
          module_errors = module_errors,
          n_attempts = length(attempts),
          assertions_passed = best_assertion_result$all_passed,
          tokens = usage[token_usage_fields],
          cost = usage$cost,
          model = best_metadata$model
        )
        self$state$traces <- append(self$state$traces, list(trace_entry))
        self$state$attempts <- append(self$state$attempts, list(attempts))
        self$state$assertion_results <- append(
          self$state$assertion_results,
          list(assertion_results_history)
        )
      }

      tibble::tibble(
        output = list(best_result),
        chat = list(best_chat),
        metadata = list(final_metadata)
      )
    },

    #' @description
    #' Get all attempts from the last run or all runs
    #' @param all Logical. If TRUE, return all attempts across all runs
    #' @return A tibble of attempts
    get_attempts = function(all = FALSE) {
      rows <- collect_run_records(
        self$state$attempts,
        all = all,
        format_row = function(run_idx, a, idx) {
          list(
            run = run_idx,
            attempt = a$attempt,
            prediction = list(a$prediction),
            hard_passed = a$hard_passed,
            n_hard_failed = a$n_hard_failed,
            n_soft_failed = a$n_soft_failed
          )
        }
      )

      if (length(rows) == 0L) {
        return(tibble::tibble(
          run = integer(),
          attempt = integer(),
          prediction = list(),
          hard_passed = logical(),
          n_hard_failed = integer(),
          n_soft_failed = integer()
        ))
      }

      tibble::tibble(
        run = vapply(rows, function(r) r$run, integer(1)),
        attempt = vapply(rows, function(r) r$attempt, integer(1)),
        prediction = lapply(rows, function(r) r$prediction[[1]]),
        hard_passed = vapply(rows, function(r) r$hard_passed, logical(1)),
        n_hard_failed = vapply(rows, function(r) r$n_hard_failed, integer(1)),
        n_soft_failed = vapply(rows, function(r) r$n_soft_failed, integer(1))
      )
    },

    #' @description
    #' Print the module
    print = function() {
      n_assert <- sum(vapply(
        self$assertion_set@assertions,
        function(a) a@type == "assert",
        logical(1)
      ))
      n_suggest <- sum(vapply(
        self$assertion_set@assertions,
        function(a) a@type == "suggest",
        logical(1)
      ))

      cli::cli_h2("AssertModule")
      cli::cli_text("Wrapped module: {.cls {class(self$module)[1]}}")
      cli::cli_text("Hard assertions: {n_assert}")
      cli::cli_text("Soft suggestions: {n_suggest}")
      cli::cli_text("Max retries: {self$max_retries}")
      cli::cli_text("On failure: {self$on_failure}")

      if (length(self$state$traces) > 0) {
        last_trace <- self$state$traces[[length(self$state$traces)]]
        cli::cli_h3("Last Run")
        cli::cli_text("  Attempts: {last_trace$n_attempts}")
        cli::cli_text("  Assertions passed: {last_trace$assertions_passed}")
      }

      invisible(self)
    },

    #' @description
    #' Create a reset copy of the module
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        AssertModule$new(
          module = self$module$reset_copy(),
          assertions = self$assertion_set,
          max_retries = self$max_retries,
          on_failure = self$on_failure,
          feedback_template = self$feedback_template,
          config = wrapper_attempt_temperature_config(self),
          chat = self$chat
        )
      )
    },

    #' @description
    #' Apply optimization parameters
    apply_optimization_params = function(params) {
      # Pass through to wrapped module
      if (!is.null(params$max_retries)) {
        new_max_retries <- as.integer(params$max_retries)
        wrapper_validate_attempt_temperature(
          self$config$attempt_temperature,
          total_attempts = new_max_retries + 1L
        )
        self$max_retries <- new_max_retries
      }
      # Forward other params to wrapped module
      wrapped_params <- params[!names(params) %in% c("max_retries")]
      if (length(wrapped_params) > 0) {
        self$module$apply_optimization_params(wrapped_params)
      }
      invisible(self)
    }
  ),

  private = list(
    #' Generate feedback from assertion failures
    generate_feedback = function(assertion_result) {
      failure_msgs <- vapply(
        assertion_result$hard_failures,
        function(f) paste0("- ", f$message),
        character(1)
      )
      failures_str <- paste(failure_msgs, collapse = "\n")

      glue::glue(
        self$feedback_template,
        failures = failures_str,
        .open = "{",
        .close = "}"
      )
    }
  )
)

#' Validate a module's outputs and retry on failure
#'
#' @description
#' `with_assertions()` wraps a module so that every output is checked against
#' assertions. When a hard assertion fails, the module runs again with
#' feedback that lists the failed checks, up to `max_retries` more times.
#' Soft assertions (suggestions) only give a warning.
#'
#' @param module The module to wrap.
#' @param assertions A list of assertions made with [assert_output()],
#'   [suggest_output()] or the `assert_*()` helpers, or an [assertion_set()].
#' @param max_retries Number of retries after the first attempt.
#' @param on_failure What happens when hard assertions still fail after the
#'   last retry: `"error"` (the default) raises an error; `"warn"` gives a
#'   warning and returns the attempt with the fewest failed hard assertions.
#' @param feedback_template A glue template for the retry feedback, where
#'   `{failures}` is the list of failed assertion messages, one per line. The
#'   default says the previous response did not satisfy the requirements,
#'   lists them, and asks for a new response that satisfies all of them.
#' @param ... Passed to the wrapper: `chat` (an ellmer Chat, which defaults to
#'   the wrapped module's chat) or `config`.
#' @param attempt_temperature Optional finite, non-negative numeric temperature
#'   for each attempt. A scalar applies to every attempt. A vector must have
#'   one value for each of the `max_retries + 1` possible attempts. `NULL` leaves
#'   the wrapped module's temperature unchanged.
#'
#' @details
#' Direct calls to `$forward()` take a named list or a one-row data frame.
#' Use [run_dataset()] for multiple rows.
#'
#' On a retry, the feedback is passed to the wrapped module as an extra input
#' named `assertion_feedback`. A prediction module appends the feedback as a
#' labeled line unless its template already uses the field. If the signature
#' declares the field or the template includes `{assertion_feedback}`, the
#' first attempt receives "No feedback yet." A [module_fn()]
#' function must accept `assertion_feedback` (or `...`) to be retried. Each
#' attempt uses its own partition of the response cache, so retries get
#' fresh responses, and each retry is another model call.
#'
#' The returned module's `get_attempts()` method lists the attempts of the
#' last run with their numbers of failed hard and soft assertions (or those of
#' all runs, with `all = TRUE`).
#'
#' @return A module (an R6 object of class `AssertModule`) with the same
#'   signature as `module`.
#'
#' @export
#' @family assertions
#' @family composition
#' @examples
#' qa <- module(signature("question -> answer"))
#' checked <- with_assertions(
#'   qa,
#'   assertions = list(
#'     assert_length("answer", max = 100),
#'     assert_matches("answer", "^[A-Z]", "Start with a capital letter"),
#'     suggest_output(~ !grepl("!", .x$answer), "Avoid exclamation marks")
#'   ),
#'   max_retries = 2L
#' )
#' checked
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   run(
#'     checked,
#'     question = "What is the capital of France?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   checked$get_attempts()
#' }
#' }
with_assertions <- function(
  module,
  assertions,
  max_retries = 3L,
  on_failure = c("error", "warn"),
  feedback_template = NULL,
  ...,
  attempt_temperature = NULL
) {
  on_failure <- match.arg(on_failure)

  AssertModule$new(
    module = module,
    assertions = assertions,
    max_retries = max_retries,
    on_failure = on_failure,
    feedback_template = feedback_template,
    ...,
    attempt_temperature = attempt_temperature
  )
}
