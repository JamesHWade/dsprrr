#' Ensemble modules and reducers
#'
#' The user-facing constructor is [ensemble()]; reducers are the `reduce_*()`
#' functions.
#'
#' @name module-ensemble
#' @noRd
NULL

# Sum canonical child-module usage without treating missing usage as free.
#
# Aggregating wrappers use this after their child work completes. A swallowed
# child failure is explicitly unknown because it may have reached the provider
# before failing without returning metadata.
aggregate_module_usage_metadata <- function(
  metadata,
  unknown_attempt = FALSE
) {
  if (isTRUE(unknown_attempt)) {
    return(list(
      input_tokens = NA_real_,
      output_tokens = NA_real_,
      cached_input_tokens = NA_real_,
      total_tokens = NA_real_,
      provider_calls = NA_integer_,
      cost = NA_real_
    ))
  }

  if (length(metadata) == 0L) {
    return(list(
      input_tokens = 0,
      output_tokens = 0,
      cached_input_tokens = 0,
      total_tokens = 0,
      provider_calls = 0L,
      cost = 0
    ))
  }

  metadata <- lapply(metadata, fill_unused_tokens)

  usage_scalar <- function(value, whole = FALSE) {
    if (
      is.null(value) ||
        length(value) != 1L ||
        !is.numeric(value) ||
        is.na(value) ||
        !is.finite(value) ||
        value < 0 ||
        (whole && value != floor(value))
    ) {
      return(NA_real_)
    }
    as.numeric(value)
  }

  usage_sum <- function(field, whole = FALSE) {
    values <- vapply(
      metadata,
      function(item) usage_scalar(item[[field]], whole = whole),
      numeric(1)
    )
    total <- sum(values)
    if (anyNA(values) || !is.finite(total)) NA_real_ else total
  }

  provider_calls <- vapply(
    metadata,
    function(item) {
      value <- usage_scalar(item$provider_calls, whole = TRUE)
      if (
        is.na(value) ||
          value > .Machine$integer.max
      ) {
        return(NA_real_)
      }
      as.numeric(value)
    },
    numeric(1)
  )
  provider_calls <- if (
    anyNA(provider_calls) ||
      sum(provider_calls) > .Machine$integer.max
  ) {
    NA_integer_
  } else {
    as.integer(sum(provider_calls))
  }

  list(
    input_tokens = usage_sum("input_tokens", whole = TRUE),
    output_tokens = usage_sum("output_tokens", whole = TRUE),
    cached_input_tokens = usage_sum("cached_input_tokens", whole = TRUE),
    total_tokens = usage_sum("total_tokens", whole = TRUE),
    provider_calls = provider_calls,
    cost = usage_sum("cost")
  )
}

#' Ensemble Module Class
#'
#' @description
#' An R6 class that runs multiple modules on the same input and combines
#' their outputs using a configurable reduce function.
#'
#' @details
#' EnsembleModule provides ensemble-style prediction by:
#' 1. Running all wrapped modules on the same input
#' 2. Collecting all outputs
#' 3. Applying a reduce function to combine outputs into a single result
#'
#' This is particularly useful for:
#' - Combining top candidates from optimization runs
#' - Majority voting across differently-optimized modules
#' - Weighted voting based on validation performance
#'
#' @keywords internal
#' @noRd
EnsembleModule <- R6::R6Class(
  "EnsembleModule",
  inherit = Module,
  public = list(
    #' @field modules List of modules to run
    modules = NULL,

    #' @field reduce_fn Function to combine outputs
    reduce_fn = NULL,

    #' @field weights Optional weights for weighted voting
    weights = NULL,

    #' @description
    #' Initialize an Ensemble module
    #'
    #' @param modules List of Module objects to combine
    #' @param reduce_fn Function to combine outputs. Should accept a list of
    #'   outputs and optional weights, returning a single combined output.
    #' @param weights Optional numeric vector of weights for each module
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    initialize = function(
      modules,
      reduce_fn = NULL,
      weights = NULL,
      config = list(),
      chat = NULL
    ) {
      # Validate modules
      if (!is.list(modules) || length(modules) == 0) {
        cli::cli_abort("modules must be a non-empty list")
      }

      for (i in seq_along(modules)) {
        if (!inherits(modules[[i]], "Module")) {
          cli::cli_abort(c(
            "All modules must be Module objects",
            "x" = "Element {i} is: {.cls {class(modules[[i]])[1]}}"
          ))
        }
      }

      # Validate signature compatibility across all modules
      validate_signature_compatibility(modules)

      # Use the first module's signature as the ensemble signature
      sig <- modules[[1]]$signature

      super$initialize(
        signature = sig,
        config = config,
        chat = chat
      )

      self$modules <- modules
      self$reduce_fn <- reduce_fn %||% reduce_majority()

      field <- ensemble_expected_field(self)
      if (!is.null(field) && field %in% get_signature_input_names(sig)) {
        cli::cli_abort(c(
          "{.arg expected_field} conflicts with member input {.field {field}}",
          "i" = "Choose a separate label column or set {.code expected_field = NULL}."
        ))
      }

      # Validate and store weights
      if (!is.null(weights)) {
        if (length(weights) != length(modules)) {
          cli::cli_abort(c(
            "weights must have same length as modules",
            "x" = "Got {length(weights)} weights for {length(modules)} modules"
          ))
        }
        self$weights <- as.numeric(weights)
      } else {
        self$weights <- rep(1, length(modules))
      }

      # Store individual results for inspection
      self$state$individual_results <- list()
    },

    #' @description
    #' Inputs every member fills in itself.
    #' @return A character vector.
    supplied_inputs = function() {
      Reduce(intersect, lapply(self$modules, function(m) m$supplied_inputs()))
    },

    #' @description
    #' Execute all modules and combine their outputs
    #'
    #' @param batch Named list or data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param ... Additional arguments passed to wrapped modules
    #' @return Tibble with output, chat, metadata columns
    forward = function(batch, .llm = NULL, trace = TRUE, ...) {
      field <- ensemble_expected_field(self)
      has_expected <- !is.null(field) && field %in% names(batch)
      member_inputs <- batch
      if (has_expected) {
        inputs <- single_row_forward_inputs(batch, self)
        expected <- inputs[[field]]
        if (is.data.frame(batch) && is.list(expected)) {
          expected <- expected[[1L]]
        }
        member_inputs[[field]] <- NULL
      } else {
        inputs <- normalize_forward_batch(batch)
      }

      start_time <- Sys.time()
      outputs <- list()
      chats <- list()
      individual_metadata <- list()
      successful_indices <- integer(0) # Track which modules succeeded
      n_errors <- 0

      # Run all modules
      for (i in seq_along(self$modules)) {
        result <- tryCatch(
          {
            self$modules[[i]]$forward(
              member_inputs,
              .llm = .llm,
              trace = FALSE,
              ...
            )
          },
          error = function(e) {
            n_errors <<- n_errors + 1
            mod_class <- class(self$modules[[i]])[1]
            cli::cli_warn(c(
              "Module {i} ({.cls {mod_class}}) failed in Ensemble",
              "x" = e$message
            ))
            NULL
          }
        )

        if (!is.null(result)) {
          outputs[[length(outputs) + 1]] <- result$output[[1]]
          chats[[length(chats) + 1]] <- result$chat[[1]]
          successful_indices <- c(successful_indices, i) # Track this module's index

          metadata <- result$metadata[[1]]
          individual_metadata[[length(individual_metadata) + 1]] <- metadata
        }
      }

      # Check we have at least one output
      if (length(outputs) == 0) {
        cli::cli_abort(
          "All {length(self$modules)} modules failed in Ensemble"
        )
      }

      # Get corresponding weights for successful modules using tracked indices
      successful_weights <- self$weights[successful_indices]

      # Apply reduce function
      combined_output <- tryCatch(
        {
          if (has_expected) {
            self$reduce_fn(
              outputs,
              weights = successful_weights,
              expected = expected
            )
          } else {
            self$reduce_fn(outputs, weights = successful_weights)
          }
        },
        error = function(e) {
          cli::cli_abort(c(
            "Reduce function failed in Ensemble",
            "x" = e$message,
            "i" = "Received {length(outputs)} outputs to combine"
          ))
        }
      )

      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      # Get model from first successful result
      model <- if (length(individual_metadata) > 0) {
        individual_metadata[[1]]$model
      } else {
        NA_character_
      }
      usage <- aggregate_module_usage_metadata(
        individual_metadata,
        unknown_attempt = n_errors > 0L
      )

      # Create aggregated metadata
      final_metadata <- list(
        timestamp = end_time,
        model = model,
        n_modules = length(self$modules),
        n_successful = length(outputs),
        n_errors = n_errors,
        provider_calls = usage$provider_calls,
        input_tokens = usage$input_tokens,
        output_tokens = usage$output_tokens,
        cached_input_tokens = usage$cached_input_tokens,
        total_tokens = usage$total_tokens,
        cost = usage$cost,
        latency_ms = latency_ms
      )

      # Record trace
      if (trace) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = combined_output,
          individual_outputs = outputs,
          n_modules = length(self$modules),
          n_successful = length(outputs),
          n_errors = n_errors,
          tokens = usage[token_usage_fields],
          cost = usage$cost,
          model = model
        )
        self$state$traces <- append(self$state$traces, list(trace_entry))
        self$state$individual_results <- append(
          self$state$individual_results,
          list(list(
            outputs = outputs,
            metadata = individual_metadata,
            chats = chats
          ))
        )
      }

      # Get first chat if available, otherwise NULL
      first_chat <- if (length(chats) > 0) chats[[1]] else NULL

      tibble::tibble(
        output = list(combined_output),
        chat = list(first_chat),
        metadata = list(final_metadata)
      )
    },

    #' @description
    #' Get individual outputs from last run or all runs
    #' @param all Logical. If TRUE, return all outputs across all runs
    #' @return A tibble of individual module outputs
    get_individual_outputs = function(all = FALSE) {
      rows <- collect_run_records(
        self$state$individual_results,
        all = all,
        extract_items = function(run_results) run_results$outputs,
        format_row = function(run_idx, output, mod_idx) {
          list(
            run = run_idx,
            module = mod_idx,
            output = list(output)
          )
        }
      )

      if (length(rows) == 0L) {
        return(tibble::tibble(
          run = integer(),
          module = integer(),
          output = list()
        ))
      }

      tibble::tibble(
        run = vapply(rows, function(r) r$run, integer(1)),
        module = vapply(rows, function(r) r$module, integer(1)),
        output = lapply(rows, function(r) r$output[[1]])
      )
    },

    #' @description
    #' Print the module
    print = function() {
      cli::cli_h2("EnsembleModule")
      cli::cli_text("Modules: {length(self$modules)}")
      cli::cli_text("Reduce function: {.fn {deparse(self$reduce_fn)[1]}}")

      if (!is.null(self$weights) && !all(self$weights == 1)) {
        cli::cli_text(
          "Weights: {paste(round(self$weights, 3), collapse = ', ')}"
        )
      }

      if (length(self$state$traces) > 0) {
        last_trace <- self$state$traces[[length(self$state$traces)]]
        cli::cli_h3("Last Run")
        cli::cli_text("  Successful modules: {last_trace$n_successful}")
        cli::cli_text("  Errors: {last_trace$n_errors}")
      }

      invisible(self)
    },

    #' @description
    #' Create a reset copy of the module
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        EnsembleModule$new(
          modules = lapply(self$modules, function(m) m$reset_copy()),
          reduce_fn = self$reduce_fn,
          weights = self$weights,
          config = list(),
          chat = self$chat
        )
      )
    },

    #' @description
    #' Apply optimization parameters (forwards to all wrapped modules)
    apply_optimization_params = function(params) {
      # Forward params to all modules
      for (mod in self$modules) {
        mod$apply_optimization_params(params)
      }
      invisible(self)
    }
  )
)

#' Combine several modules into one
#'
#' @description
#' `ensemble()` builds a module that runs every module in `modules` on the
#' same inputs and combines their outputs with a reducer, by default a
#' majority vote. It is a module, not an optimizer: [run()] it like any
#' other.
#'
#' @param modules A list of modules with the same input field names, for
#'   example variants compiled with different demos or instructions. The
#'   ensemble takes the signature of the first one.
#' @param reduce_fn A function called as `reduce_fn(outputs, weights)`, where
#'   `outputs` is the list of outputs from the modules that succeeded, that
#'   returns one output. The default is [reduce_majority()]; see also
#'   [reduce_weighted_vote()], [reduce_first()] and
#'   [reduce_best_by_metric()].
#' @param weights Optional numeric weights, one per module, such as
#'   validation scores. The reducer receives the weights of the modules that
#'   succeeded.
#' @param ... Passed to the ensemble module: `chat` or `config`.
#'
#' @details
#' A module that fails gives a warning and is left out of the vote; the
#' ensemble fails only if every module fails. Identical modules sharing a
#' chat return identical cached responses when caching is on, so the members
#' should differ (demos, instructions, model or temperature) for the vote to
#' mean something. The returned module's `get_individual_outputs()` method
#' lists each member's output from the last run. A
#' [reduce_best_by_metric()] reducer can read a labelled input field (and
#' removes that field before calling members), so labels are not included in
#' member prompts.
#'
#' @return A module (an R6 object of class `EnsembleModule`).
#'
#' @export
#' @family composition
#' @examples
#' # Offline stand-ins for three differently tuned classifiers
#' sig <- signature("text -> sentiment")
#' voters <- list(
#'   module_fn(sig, function(text) "positive"),
#'   module_fn(sig, function(text) "negative"),
#'   module_fn(sig, function(text) "positive")
#' )
#'
#' majority <- ensemble(voters)
#' run(majority, text = "Not bad at all")
#'
#' # Weight the second voter by its validation accuracy
#' weighted <- ensemble(
#'   voters,
#'   reduce_fn = reduce_weighted_vote(),
#'   weights = c(0.4, 0.9, 0.4)
#' )
#' run(weighted, text = "Not bad at all")
#'
#' # A custom reducer: answer "unsure" unless every voter agrees
#' unanimous <- function(outputs, weights = NULL) {
#'   labels <- vapply(outputs, function(o) o$sentiment, character(1))
#'   if (length(unique(labels)) == 1) outputs[[1]] else list(sentiment = "unsure")
#' }
#' run(ensemble(voters, reduce_fn = unanimous), text = "Not bad at all")
ensemble <- function(
  modules,
  reduce_fn = NULL,
  weights = NULL,
  ...
) {
  EnsembleModule$new(
    modules = modules,
    reduce_fn = reduce_fn,
    weights = weights,
    ...
  )
}

# ============================================================================
# Helper Functions
# ============================================================================

#' Validate signature compatibility across modules
#'
#' @param modules List of modules to validate
#' @return NULL invisibly (throws error if incompatible)
#' @noRd
validate_signature_compatibility <- function(modules) {
  if (length(modules) < 2) {
    return(invisible(NULL))
  }

  # Extract input field names from first module's signature
  reference_sig <- modules[[1]]$signature
  reference_inputs <- get_signature_input_names(reference_sig)

  # Compare all other modules to the reference
  for (i in seq_along(modules)[-1]) {
    current_sig <- modules[[i]]$signature
    current_inputs <- get_signature_input_names(current_sig)

    # Check input field names match exactly
    if (!identical(reference_inputs, current_inputs)) {
      cli::cli_abort(c(
        "Incompatible signatures in EnsembleModule",
        "x" = "Module 1 expects inputs: {.field {reference_inputs}}",
        "x" = "Module {i} expects inputs: {.field {current_inputs}}",
        "i" = "All modules must have the same input field names"
      ))
    }
  }

  invisible(NULL)
}

#' Extract input field names from a signature
#'
#' @param sig A Signature object, or NULL. Non-Signature values return
#'   an empty character vector with a warning.
#' @return Character vector of input field names. Returns `character(0)` if
#'   `sig` is NULL or not a Signature object.
#' @noRd
get_signature_input_names <- function(sig) {
  if (is.null(sig)) {
    cli::cli_warn(c(
      "Module has NULL signature",
      "i" = "This may indicate a corrupted module state"
    ))
    return(character(0))
  }

  if (!S7::S7_inherits(sig, Signature)) {
    cli::cli_warn(c(
      "Module signature is not a Signature object",
      "x" = "Got: {.cls {class(sig)[1]}}",
      "i" = "This may indicate a corrupted module state"
    ))
    return(character(0))
  }

  vapply(
    sig@inputs,
    function(inp) inp$name %||% "",
    character(1)
  )
}

# A label belongs to the reducer and is never part of a member signature.
ensemble_expected_field <- function(module) {
  if (
    inherits(module, "EnsembleModule") &&
      inherits(module$reduce_fn, "metric_reducer")
  ) {
    attr(module$reduce_fn, "expected_field", exact = TRUE)
  }
}

# Collect all reducer expected-label fields for a module or parallel composite.
module_expected_fields <- function(module) {
  if (inherits(module, "EnsembleModule")) {
    field <- ensemble_expected_field(module)
    if (is.null(field)) character() else field
  } else if (inherits(module, "ParallelModule")) {
    unique(unlist(
      lapply(module$modules, module_expected_fields),
      use.names = FALSE
    )) %||%
      character()
  } else {
    character()
  }
}

# A row can have several acceptable answers. Only member inputs can start
# a batch. A named list is one structured label even within a batch.
ensemble_batch_inputs <- function(module, inputs) {
  fields <- setdiff(
    module_expected_fields(module),
    get_signature_input_names(module$signature)
  )
  for (field in fields) {
    if (field %in% names(inputs)) {
      label <- inputs[[field]]
      member_inputs <- inputs[setdiff(names(inputs), fields)]
      sizes <- vapply(member_inputs, batch_input_length, integer(1))
      if (all(sizes == 1L) || (is.list(label) && !is.null(names(label)))) {
        inputs[[field]] <- list(label)
      }
    }
  }
  inputs
}

# ============================================================================
# Reducer Functions
# ============================================================================

#' Extract and validate values used by a voting reducer
#' @noRd
prepare_ensemble_votes <- function(outputs, field, weights) {
  values <- vapply(
    outputs,
    function(output) {
      value <- if (is.list(output)) {
        if (is.null(field) && length(output) > 0L) {
          output[[1L]]
        } else if (!is.null(field)) {
          output[[field]]
        }
      } else {
        output
      }

      if (is.null(value) || length(value) != 1L || is.na(value)) {
        return(NA_character_)
      }
      as.character(value)
    },
    character(1)
  )

  indices <- which(!is.na(values))
  if (length(indices) < length(values)) {
    n_missing <- length(values) - length(indices)
    cli::cli_warn(
      "Ignoring {n_missing} ensemble vote{?s} with an NA or missing value"
    )
  }
  if (length(indices) == 0L) {
    cli::cli_abort("All ensemble votes are missing")
  }

  if (!is.null(weights)) {
    if (length(weights) != length(outputs)) {
      cli::cli_abort("weights must have one value for each output")
    }
    weights <- as.numeric(weights)[indices]
  }

  list(
    values = values[indices],
    outputs = outputs[indices],
    weights = weights
  )
}

#' Pick the most common ensemble output
#'
#' @description
#' `reduce_majority()` makes a reducer for [ensemble()] that returns the
#' output whose value occurs most often. It is the default reducer.
#'
#' @param field The output field to vote on. With `NULL`, the first field.
#' @param tie_breaker `"first"` picks, among tied values, the one that
#'   occurs first; `"random"` picks one at random.
#'
#' @details
#' Values are compared as strings. If the ensemble has `weights`, each vote
#' counts with its module's weight. The reducer returns the whole output of
#' the first module that gave the winning value. Missing or `NA` votes are
#' dropped with a warning. An ensemble with no remaining votes errors. Ties
#' use the selected `tie_breaker` after missing votes are removed.
#'
#' @return A function `function(outputs, weights = NULL)` for the `reduce_fn`
#'   argument of [ensemble()].
#'
#' @export
#' @family composition
#' @examples
#' vote <- reduce_majority(field = "sentiment")
#' vote(list(
#'   list(sentiment = "positive", confidence = 0.6),
#'   list(sentiment = "negative", confidence = 0.9),
#'   list(sentiment = "positive", confidence = 0.8)
#' ))
reduce_majority <- function(field = NULL, tie_breaker = "first") {
  tie_breaker <- match.arg(tie_breaker, c("first", "random"))

  function(outputs, weights = NULL) {
    if (length(outputs) == 0) {
      cli::cli_abort("Cannot reduce empty list of outputs")
    }

    votes <- prepare_ensemble_votes(outputs, field, weights)
    values <- votes$values
    weights <- votes$weights

    if (!is.null(weights)) {
      vote_counts <- tapply(weights, values, sum)
    } else {
      vote_counts <- table(values)
    }

    # Find winner
    max_votes <- max(vote_counts)
    winners <- names(vote_counts)[vote_counts == max_votes]

    if (length(winners) == 1) {
      winner <- winners
    } else {
      # Tie - use tie breaker
      winner <- if (tie_breaker == "random") {
        sample(winners, 1)
      } else {
        # Return first occurrence
        winners[which.min(match(winners, values))]
      }
    }

    # Return the full output that has this winning value
    winner_idx <- which(values == winner)[1]
    votes$outputs[[winner_idx]]
  }
}

#' Pick the ensemble output with the most total weight
#'
#' @description
#' `reduce_weighted_vote()` makes a reducer for [ensemble()] that adds up the
#' `weights` of the modules behind each value and returns the output with the
#' largest total. Without weights, every vote counts 1.
#'
#' @inheritParams reduce_majority
#'
#' @details
#' Values are compared as strings. Ties go to the value that sorts first
#' alphabetically. Missing or `NA` votes are dropped with a warning. An
#' ensemble with no remaining votes errors. The reducer returns the whole
#' output of the first module that gave the winning value.
#'
#' @inherit reduce_majority return
#'
#' @export
#' @family composition
#' @examples
#' vote <- reduce_weighted_vote(field = "sentiment")
#' outputs <- list(
#'   list(sentiment = "positive"),
#'   list(sentiment = "negative"),
#'   list(sentiment = "positive")
#' )
#' vote(outputs)
#'
#' # The second module is trusted more than the other two together
#' vote(outputs, weights = c(0.4, 0.9, 0.4))
reduce_weighted_vote <- function(field = NULL) {
  function(outputs, weights = NULL) {
    if (length(outputs) == 0) {
      cli::cli_abort("Cannot reduce empty list of outputs")
    }

    if (is.null(weights)) {
      weights <- rep(1, length(outputs))
    }

    votes <- prepare_ensemble_votes(outputs, field, weights)
    values <- votes$values
    weights <- votes$weights

    # Calculate weighted votes
    vote_totals <- tapply(weights, values, sum)

    # Return output with highest weighted vote
    winner <- names(which.max(vote_totals))
    winner_idx <- which(values == winner)[1]
    votes$outputs[[winner_idx]]
  }
}

#' Pick the first successful ensemble output
#'
#' @description
#' `reduce_first()` makes a reducer for [ensemble()] that returns the output
#' of the first module that succeeded, in the order of `modules`. Use it for
#' fallbacks: a module fails, and the next one answers.
#'
#' @details
#' [ensemble()] still runs every module, so this does not save calls.
#'
#' @inherit reduce_majority return
#'
#' @export
#' @family composition
#' @examples
#' first <- reduce_first()
#' first(list(list(answer = "from module 1"), list(answer = "from module 2")))
reduce_first <- function() {
  function(outputs, weights = NULL) {
    if (length(outputs) == 0) {
      cli::cli_abort("Cannot reduce empty list of outputs")
    }
    outputs[[1]]
  }
}

#' Pick the ensemble output that scores best against a known answer
#'
#' @description
#' `reduce_best_by_metric()` makes a reducer for [ensemble()] that scores
#' every output with `metric` against an expected value and returns the best
#' one. When used in an ensemble, the expected value is read from
#' `expected_field` on each input row and is not passed to member modules. The
#' `attr(reducer, "set_expected")(value)` setter remains available for direct
#' reducer calls or inputs without that field.
#'
#' @param metric A metric called as `metric(output, expected)`, such as
#'   `metric_f1(field = "answer")`. With a built-in metric and a `field`, set
#'   the expected value as a list containing that field.
#' @param maximize If `TRUE` (the default), return the highest-scoring output;
#'   if `FALSE`, the lowest.
#' @param expected_field Name of the input field containing the expected value.
#'   Defaults to `"expected"`. Choose a name distinct from the member inputs
#'   and runtime arguments (`module` and names starting with a dot). Set to
#'   `NULL` to use only the setter fallback.
#'
#' @details
#' Use this reducer to study member outputs on labeled data. It selects the
#' winner using the known answer, so its score overstates how well the ensemble
#' would predict an unknown answer. In [run_dataset()], supply the expected
#' values as a column, using a list column for structured values. In [run()],
#' a single set of member inputs always takes one label, even if that label
#' contains several acceptable answers.
#'
#' Calling the reducer on more than one output before an expected value is
#' set is an error. A metric error gives a warning and leaves that output
#' out. If no output can be scored, the reducer errors.
#'
#' @return A function `function(outputs, weights = NULL, expected = ...)` for
#'   the `reduce_fn` argument of [ensemble()], with `"expected_field"` and
#'   `"set_expected"` attributes. The former lets [ensemble()] supply the
#'   expected value for each input row. The latter stores a fallback value for
#'   direct calls.
#'
#' @export
#' @family composition
#' @examples
#' candidates <- list(
#'   module_fn("question -> answer", function(question) "Paris"),
#'   module_fn("question -> answer", function(question) "London")
#' )
#' model <- ensemble(candidates, reduce_fn = reduce_best_by_metric(
#'   metric_exact_match(field = "answer")
#' ))
#' run(model, question = "Capital of England?", expected = list(answer = "London"))
#'
#' pick <- reduce_best_by_metric(metric_f1(field = "answer"))
#' attr(pick, "set_expected")(list(answer = "the capital is Paris"))
#' pick(list(
#'   list(answer = "Paris"),
#'   list(answer = "the capital of France is Paris")
#' ))
reduce_best_by_metric <- function(
  metric,
  maximize = TRUE,
  expected_field = "expected"
) {
  if (!is.function(metric)) {
    cli::cli_abort("metric must be a function")
  }
  if (!is.null(expected_field)) {
    if (!rlang::is_string(expected_field) || !nzchar(expected_field)) {
      cli::cli_abort("{.arg expected_field} must be a non-empty string or NULL")
    }
    if (expected_field == "module" || startsWith(expected_field, ".")) {
      cli::cli_abort(
        "{.arg expected_field} cannot be {.code module} or start with a dot"
      )
    }
  }

  # Use an environment to store the expected value
  state <- new.env(parent = emptyenv())
  state$expected_value <- NULL

  reducer <- function(
    outputs,
    weights = NULL,
    expected = state$expected_value
  ) {
    if (length(outputs) == 0) {
      cli::cli_abort("Cannot reduce empty list of outputs")
    }

    if (length(outputs) == 1) {
      return(outputs[[1]])
    }

    if (is.null(expected)) {
      cli::cli_abort(c(
        "No expected value set for reduce_best_by_metric",
        "i" = "Pass the label in the configured input field or supply {.arg expected} directly.",
        "i" = "Set expected value via {.code attr(reducer, 'set_expected')(value)} before calling",
        "i" = "If you don't have expected values, use {.fn reduce_majority} or {.fn reduce_first} instead"
      ))
    }

    # Score each output
    n_scoring_errors <- 0
    scores <- vapply(
      seq_along(outputs),
      function(i) {
        tryCatch(
          {
            normalize_metric_result(metric(outputs[[i]], expected))$score
          },
          error = function(e) {
            n_scoring_errors <<- n_scoring_errors + 1
            cli::cli_warn(c(
              "Metric scoring failed for output {i}",
              "x" = e$message
            ))
            NA_real_
          }
        )
      },
      numeric(1)
    )

    # Find best score
    best_fn <- if (maximize) which.max else which.min
    best_idx <- best_fn(scores)

    if (length(best_idx) == 0L || is.na(best_idx)) {
      cli::cli_abort(c(
        "All metric scores are NA in reduce_best_by_metric",
        "x" = "The metric function failed to score any of the {length(outputs)} output{?s}",
        "i" = "{n_scoring_errors} scoring error{?s} occurred during evaluation",
        "i" = "Verify that the metric function is compatible with the output format",
        "i" = "Check that the expected value format matches what the metric expects"
      ))
    }

    outputs[[best_idx]]
  }

  # Add a setter for expected value using the shared environment
  attr(reducer, "set_expected") <- function(value) {
    state$expected_value <- value
  }
  attr(reducer, "expected_field") <- expected_field

  class(reducer) <- c("metric_reducer", "function")
  reducer
}
