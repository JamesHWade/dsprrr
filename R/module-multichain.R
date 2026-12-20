#' MultiChainComparison module
#'
#' The user-facing constructor is [multi_chain_comparison()].
#'
#' @name module-multichain
#' @noRd
NULL

#' MultiChainComparison Module Class
#'
#' @description
#' An R6 class that runs an inner module M times to generate multiple
#' reasoning attempts, then uses a comparison step to synthesize the
#' best final answer.
#'
#' @details
#' MultiChainComparison provides ensemble-style reasoning by:
#' 1. Running the inner module M times (with temperature for diversity)
#' 2. Collecting all reasoning attempts and answers
#' 3. Using a comparison prompt to synthesize the best answer
#'
#' This is particularly useful for:
#' - Complex reasoning tasks where different approaches may be valid
#' - Reducing variance by synthesizing multiple attempts
#' - Improving reliability through ensemble consensus
#'
#' The execution flow is:
#' 1. For each of M attempts:
#'    - Run the inner module with configured temperature
#'    - Collect reasoning and answer
#' 2. Build comparison prompt with all attempts
#' 3. Run comparison step to synthesize best answer
#' 4. Return synthesized result
#'
#' @keywords internal
#' @noRd
MultiChainComparisonModule <- R6::R6Class(
  "MultiChainComparisonModule",
  inherit = Module,
  public = list(
    #' @field inner_module The module to run M times
    inner_module = NULL,

    #' @field M Number of reasoning chains to generate
    M = NULL,

    #' @field temperature Temperature for attempt diversity
    temperature = NULL,

    #' @field comparison_template Template for the comparison prompt
    comparison_template = NULL,

    #' @description
    #' Initialize a MultiChainComparison module
    #'
    #' @param signature Signature for the task (will be passed to inner module)
    #' @param inner_module Optional pre-created inner module. If NULL, creates
    #'   a PredictModule from the signature.
    #' @param M Number of reasoning chains (default 3)
    #' @param temperature Temperature for generating diverse attempts (default 0.7)
    #' @param comparison_template Template for comparison prompt
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    initialize = function(
      signature,
      inner_module = NULL,
      M = 3L,
      temperature = 0.7,
      comparison_template = NULL,
      config = list(),
      chat = NULL
    ) {
      # Coerce signature if string
      sig <- if (is.character(signature)) {
        signature(signature)
      } else if (S7::S7_inherits(signature, Signature)) {
        signature
      } else {
        cli::cli_abort(
          "signature must be a Signature object or string notation"
        )
      }

      super$initialize(signature = sig, config = config, chat = chat)

      # Create or use inner module
      if (!is.null(inner_module)) {
        if (!inherits(inner_module, "Module")) {
          cli::cli_abort("inner_module must be a Module object")
        }
        self$inner_module <- inner_module
      } else {
        # Default: use ChainOfThought for better reasoning
        self$inner_module <- chain_of_thought(sig, chat = chat)
      }

      self$M <- as.integer(M)
      if (self$M < 1L) {
        cli::cli_abort(c(
          "M must be at least 1",
          "x" = "Got M = {.val {M}}"
        ))
      }
      self$temperature <- temperature
      self$comparison_template <- comparison_template %||%
        private$default_comparison_template()

      # Store attempt details
      self$state$attempts <- list()
    },

    #' @description
    #' Execute the module with M reasoning chains
    #'
    #' @param batch Named list or data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Logical or NULL for cache control
    #' @param rollout_id Optional id inherited from an enclosing wrapper
    #' @param ... Additional arguments
    #' @return Tibble with output, chat, metadata columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      rollout_id = NULL,
      ...
    ) {
      inputs <- normalize_forward_batch(batch)

      start_time <- Sys.time()
      attempts <- list()
      attempt_llm <- resolve_module_llm(
        self,
        .llm = .llm,
        extra_params = list(temperature = self$temperature)
      )

      # Phase 1: Generate M reasoning chains
      for (i in seq_len(self$M)) {
        # Clone chat per attempt so each chain starts with fresh state
        iter_llm <- clone_ellmer_chat(
          attempt_llm,
          arg = ".llm",
          reset_turns = TRUE
        )

        # Run inner module
        result <- tryCatch(
          {
            self$inner_module$forward(
              batch,
              .llm = iter_llm,
              trace = FALSE,
              .cache = .cache,
              rollout_id = compose_rollout_id(rollout_id, i),
              ...
            )
          },
          error = function(e) {
            cli::cli_warn(c(
              "Attempt {i} failed in MultiChainComparison",
              "i" = "{e$message}"
            ))
            NULL
          }
        )

        if (!is.null(result)) {
          prediction <- result$output[[1]]
          metadata <- result$metadata[[1]]

          attempts <- append(
            attempts,
            list(list(
              attempt = i,
              prediction = prediction,
              metadata = metadata
            ))
          )
        }
      }

      # Check we have at least one attempt
      if (length(attempts) == 0) {
        cli::cli_abort("All {self$M} attempts failed in MultiChainComparison")
      }

      # Phase 2: Synthesize best answer
      comparison_result <- private$run_comparison(
        inputs = inputs,
        attempts = attempts,
        .llm = .llm,
        .cache = .cache,
        rollout_id = rollout_id
      )

      comparison_metadata <- comparison_result$metadata[[1]]
      usage <- aggregate_module_usage_metadata(
        c(
          lapply(attempts, function(attempt) attempt$metadata),
          list(comparison_metadata)
        ),
        unknown_attempt = length(attempts) < self$M
      )

      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      # Build final result
      final_output <- comparison_result$output[[1]]

      # Create aggregated metadata
      final_metadata <- list(
        timestamp = end_time,
        model = comparison_metadata$model,
        M = self$M,
        n_successful_attempts = length(attempts),
        n_failed_attempts = self$M - length(attempts),
        provider_calls = usage$provider_calls,
        input_tokens = usage$input_tokens,
        output_tokens = usage$output_tokens,
        total_tokens = usage$total_tokens,
        cost = usage$cost,
        latency_ms = latency_ms
      )

      # Record trace
      if (trace) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = final_output,
          prompt = comparison_metadata$prompt %||% NA_character_,
          attempts = attempts,
          comparison_output = final_output,
          M = self$M,
          n_successful_attempts = length(attempts),
          n_failed_attempts = self$M - length(attempts),
          user_turn = comparison_metadata$user_turn %||% NULL,
          assistant_turn = comparison_metadata$assistant_turn %||% NULL,
          turns = comparison_metadata$turns %||% list(),
          latency_ms = latency_ms,
          tokens = list(
            input_tokens = usage$input_tokens,
            output_tokens = usage$output_tokens,
            total_tokens = usage$total_tokens
          ),
          cost = usage$cost,
          model = comparison_metadata$model
        )
        self$state$traces <- append(self$state$traces, list(trace_entry))
        self$state$attempts <- append(self$state$attempts, list(attempts))
      }

      tibble::tibble(
        output = list(final_output),
        chat = comparison_result$chat,
        metadata = list(final_metadata)
      )
    },

    #' @description
    #' Get attempts from last run or all runs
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
            prediction = list(a$prediction)
          )
        }
      )

      if (length(rows) == 0L) {
        return(tibble::tibble(
          run = integer(),
          attempt = integer(),
          prediction = list()
        ))
      }

      tibble::tibble(
        run = vapply(rows, function(r) r$run, integer(1)),
        attempt = vapply(rows, function(r) r$attempt, integer(1)),
        prediction = lapply(rows, function(r) r$prediction[[1]])
      )
    },

    #' @description
    #' Print the module
    print = function() {
      cli::cli_h2("MultiChainComparisonModule")
      cli::cli_text("M: {self$M} reasoning chains")
      cli::cli_text("Temperature: {self$temperature}")
      cli::cli_text("Inner module: {.cls {class(self$inner_module)[1]}}")

      if (length(self$state$traces) > 0) {
        last_trace <- self$state$traces[[length(self$state$traces)]]
        cli::cli_h3("Last Run")
        cli::cli_text(
          "  Successful attempts: {last_trace$n_successful_attempts}"
        )
      }

      invisible(self)
    },

    #' @description
    #' Create a reset copy of the module
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        MultiChainComparisonModule$new(
          signature = self$signature,
          inner_module = self$inner_module$reset_copy(),
          M = self$M,
          temperature = self$temperature,
          comparison_template = self$comparison_template,
          config = list(),
          chat = self$chat
        )
      )
    },

    #' @description
    #' Apply optimization parameters
    apply_optimization_params = function(params) {
      super$apply_optimization_params(params)

      if (!is.null(params$M)) {
        self$M <- as.integer(params$M)
      }
      if (!is.null(params$temperature)) {
        self$temperature <- params$temperature
        self$config$params <- self$config$params %||% list()
        self$config$params$temperature <- params$temperature
        self$config$temperature <- params$temperature
      }
      # Forward other params to inner module
      inner_params <- params[!names(params) %in% c("M", "temperature")]
      if (length(inner_params) > 0) {
        self$inner_module$apply_optimization_params(inner_params)
      }
      invisible(self)
    }
  ),

  private = list(
    #' Generate default comparison template
    default_comparison_template = function() {
      paste0(
        "You will evaluate {M} reasoning attempts for the same problem.\n\n",
        "{attempts_text}\n\n",
        "Based on all the reasoning attempts above, provide:\n",
        "1. Your refined reasoning that synthesizes the best insights\n",
        "2. The best final answer\n\n",
        "Consider which attempts have the most sound logic and arrive at ",
        "consistent conclusions."
      )
    },

    #' Format attempts for comparison prompt
    format_attempts = function(attempts) {
      attempt_texts <- vapply(
        seq_along(attempts),
        function(i) {
          a <- attempts[[i]]
          pred <- a$prediction

          # Format prediction
          if (is.list(pred)) {
            pred_lines <- vapply(
              names(pred),
              function(n) paste0("  ", n, ": ", pred[[n]]),
              character(1)
            )
            pred_text <- paste(pred_lines, collapse = "\n")
          } else {
            pred_text <- paste0("  ", as.character(pred))
          }

          paste0("=== Attempt ", i, " ===\n", pred_text)
        },
        character(1)
      )

      paste(attempt_texts, collapse = "\n\n")
    },

    #' Build comparison signature
    build_comparison_signature = function() {
      # Build a signature for the comparison step
      # Output should match the original signature's output

      # Add reasoning field if not already present
      if (has_reasoning(self$signature)) {
        # Already has reasoning, use as-is
        comparison_sig <- self$signature
      } else {
        # Add reasoning for synthesis
        comparison_sig <- with_reasoning(self$signature)
      }

      comparison_sig
    },

    #' Run the comparison step
    run_comparison = function(
      inputs,
      attempts,
      .llm = NULL,
      .cache = NULL,
      rollout_id = NULL
    ) {
      # Format attempts for prompt
      attempts_text <- private$format_attempts(attempts)

      # Build comparison prompt using template
      template_data <- c(
        inputs,
        list(
          M = length(attempts),
          attempts_text = attempts_text
        )
      )

      comparison_prompt <- tryCatch(
        {
          glue::glue_data(
            template_data,
            self$comparison_template,
            .open = "{",
            .close = "}"
          )
        },
        error = function(e) {
          cli::cli_warn("Failed to build comparison prompt: {e$message}")
          paste0(
            "Evaluate these ",
            length(attempts),
            " attempts and provide the best answer:\n\n",
            attempts_text
          )
        }
      )

      llm <- resolve_module_llm(self, .llm = .llm)
      turns_before <- batch_chat_turns(llm)
      cache_state <- new.env(parent = emptyenv())
      cache_state$status <- "unknown"
      cache_observer <- function(status, ...) {
        cache_state$status <- status
        invisible(NULL)
      }

      # Build comparison signature and canonical request payload
      comparison_sig <- private$build_comparison_signature()
      request <- build_prompt_request(
        prompt = as.character(comparison_prompt),
        instructions = comparison_sig@instructions %||% "",
        inputs = inputs
      )

      # Make comparison call through shared cached request pipeline
      start_time <- Sys.time()

      result <- call_llm_request(
        llm = llm,
        request = request,
        output_type = comparison_sig@output_type,
        .cache = .cache,
        rollout_id = rollout_id,
        .observer = cache_observer
      )

      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      usage <- extract_call_usage_metadata(
        llm = llm,
        turns_before = turns_before,
        cache_status = cache_state$status
      )
      model <- tryCatch(llm$get_model(), error = function(e) NA_character_)

      metadata <- list(
        timestamp = end_time,
        model = model,
        prompt = request$prompt,
        user_turn = usage$user_turn,
        assistant_turn = usage$assistant_turn,
        turns = usage$turns,
        input_tokens = usage$token_info$input_tokens,
        output_tokens = usage$token_info$output_tokens,
        cached_input_tokens = usage$token_info$cached_input_tokens,
        total_tokens = usage$token_info$total_tokens,
        cost = usage$cost,
        duration_s = usage$duration_s,
        cache = cache_state$status,
        provider_calls = usage$provider_calls,
        latency_ms = latency_ms
      )

      tibble::tibble(
        output = list(result),
        chat = list(llm),
        metadata = list(metadata)
      )
    }
  )
)

#' Compare several reasoning chains and synthesize an answer
#'
#' @description
#' `multi_chain_comparison()` builds a module that runs an inner module `M`
#' times, then makes one more call that reads all the attempts and writes a
#' final answer with its own reasoning (DSPy's MultiChainComparison).
#'
#' @param signature A signature from [signature()], or a signature string.
#' @param inner_module The module that produces each attempt. The default is
#'   `chain_of_thought(signature)`.
#' @param M Number of attempts.
#' @param temperature Temperature applied to the attempts, to make them
#'   differ; `NULL` sends none. Reasoning models may reject a temperature:
#'   gpt-6-luna accepts it only with `reasoning_effort = "none"`.
#' @param comparison_template A glue template for the comparison prompt. It
#'   can use `{M}`, `{attempts_text}` (each attempt's output fields under an
#'   "=== Attempt i ===" heading) and input fields such as `{question}`. The
#'   default shows the attempts but not the original inputs.
#' @param config,chat As in [module()].
#' @param ... Must be empty.
#'
#' @details
#' Without caching, [run()] makes `M` attempts and a comparison call.
#' A failed attempt gives a warning
#' and is left out; the module fails only if every attempt fails. The final
#' output has a `reasoning` field followed by the signature's output fields.
#' The returned module's `get_attempts()` method lists the attempts of the
#' last run.
#'
#' With the response cache on, each attempt gets its own cache partition, so
#' repeated calls can reuse each attempt while still allowing the `M` attempts
#' in one call to differ. Pass `.cache = FALSE` to [run()] to bypass the cache
#' for both the attempts and the comparison step.
#'
#' @return A module (an R6 object of class `MultiChainComparisonModule`).
#'
#' @export
#' @family program constructors
#' @examples
#' mcc <- multi_chain_comparison("question -> answer", M = 3L)
#' mcc
#'
#' # Let the comparison step see the question too
#' mcc_with_question <- multi_chain_comparison(
#'   "question -> answer",
#'   M = 3L,
#'   comparison_template = paste(
#'     "Question: {question}",
#'     "Here are {M} attempts:",
#'     "{attempts_text}",
#'     "Write the best final answer.",
#'     sep = "\n\n"
#'   )
#' )
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   run(
#'     mcc_with_question,
#'     question = "A bat and a ball cost $1.10. The bat costs $1 more. What does the ball cost?",
#'     .llm = ellmer::chat_openai(
#'       model = "gpt-6-luna",
#'       params = ellmer::params(reasoning_effort = "none")
#'     ),
#'     .cache = FALSE
#'   )
#' }
#' }
multi_chain_comparison <- function(
  signature,
  inner_module = NULL,
  M = 3L,
  temperature = 0.7,
  comparison_template = NULL,
  config = list(),
  chat = NULL,
  ...
) {
  reject_partial_argument_matches(sys.call(), sys.function())
  reject_constructor_arguments("multi_chain_comparison", ...)

  mod <- MultiChainComparisonModule$new(
    signature = signature,
    inner_module = inner_module,
    M = M,
    temperature = temperature,
    comparison_template = comparison_template,
    config = config,
    chat = chat
  )
  stamp_module_kind(mod, "multichain")
}
