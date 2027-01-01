#' R6 PredictModule Class
#'
#' @description
#' Prediction module for template-based LLM prompting with demonstrations.
#' Extends the base Module class with specific implementation for predict-type modules.
#'
#' @keywords internal
#' @noRd
PredictModule <- R6::R6Class(
  "PredictModule",
  inherit = Module,
  public = list(
    #' @field template Glue template for prompt generation
    template = NULL,

    #' @field demos List of demonstration examples
    demos = NULL,

    #' @description
    #' Initialize a new PredictModule
    #' @param signature S7 Signature object
    #' @param template Optional glue template string
    #' @param demos Optional list of demonstrations
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    initialize = function(
      signature,
      template = "",
      demos = list(),
      config = list(),
      chat = NULL
    ) {
      super$initialize(signature, config, chat)
      module_reasoning_mode(self)

      if (!rlang::is_string(template)) {
        cli::cli_abort("template must be a single character string")
      }

      if (!is.list(demos)) {
        cli::cli_abort("demos must be a list")
      }

      self$template <- template
      self$demos <- demos
    },

    #' @description
    #' Execute the module with given inputs
    #' @param batch Named list or one-row data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Logical or NULL. Per-call cache control. If NULL (default),
    #'   uses global cache configuration. If TRUE, attempts to use cache (no effect
    #'   if caching globally disabled). If FALSE, bypasses cache for this call.
    #' @param rollout_id Optional value for cache partitioning. When set, the
    #'   structured-output cache key includes it, so retries/attempts (e.g. from
    #'   BestOfN, Refine, Assert) get distinct keys and explore fresh responses.
    #' @param ... Additional arguments
    #' @return Tibble with result, .chat, .metadata columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      rollout_id = NULL,
      ...
    ) {
      reasoning_mode <- module_reasoning_mode(self)

      inputs <- single_row_forward_inputs(batch, self)

      request <- build_module_request(self, inputs)
      prompt <- request$prompt
      llm <- resolve_module_llm(self, .llm = .llm)
      llm <- prepare_chat_for_request(llm, request)
      collector <- dsprrr_context_get("bootstrap_trace_collector")
      system_prompt <- graph_rollout_system_prompt(collector, llm)
      turns_before <- batch_chat_turns(llm)
      cache_state <- new.env(parent = emptyenv())
      cache_state$status <- "unknown"
      cache_observer <- function(status, ...) {
        cache_state$status <- status
        invisible(NULL)
      }

      # Record start time
      start_time <- Sys.time()
      run_before <- chat_last_run_id(llm)

      # Make LLM call (pass inputs for multimodal support)
      decisions <- module_decisions(self)
      active_adapter <- resolve_module_adapter(self)
      if (!is.null(active_adapter)) {
        request$attempts <- new.env(parent = emptyenv())
      }
      adapter_meta <- NULL
      adapter_res <- NULL
      result <- tryCatch(
        {
          req_output_type <- decision_request_type(
            self$signature@output_type,
            decisions
          )
          if (!is.null(active_adapter)) {
            adapter_res <- adapter_call_llm(
              adapter = active_adapter,
              module = self,
              llm = llm,
              inputs = inputs,
              request = request,
              output_type = req_output_type,
              .cache = .cache,
              rollout_id = rollout_id,
              .observer = cache_observer
            )
            adapter_meta <- list(
              adapter = adapter_res$adapter,
              adapter_fallback = isTRUE(adapter_res$fallback),
              turns_before_replay = adapter_res$turns_before_replay
            )
            adapter_res$output
          } else {
            private$call_llm(
              llm = llm,
              request = request,
              output_type = req_output_type,
              .cache = .cache,
              rollout_id = rollout_id,
              .observer = cache_observer
            )
          }
        },
        error = function(e) {
          cli::cli_abort(
            "LLM call failed: {e$message}",
            class = "dsprrr_provider_error",
            parent = e
          )
        }
      )
      request <- adapter_completed_request(request)
      prompt <- request$prompt
      raw_result <- result
      # Decision fields are decoded after the cache, so their numeric
      # settings reinterpret cached evidence without new provider calls.
      decoded <- decision_decode_response(result, decisions)
      result <- decoded$output

      # Calculate metrics
      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      usage <- extract_call_usage_metadata(
        llm = llm,
        turns_before = turns_before,
        cache_status = cache_state$status,
        turns_before_replay = adapter_meta$turns_before_replay
      )
      assistant_turn <- usage$assistant_turn
      user_turn <- usage$user_turn
      turn_delta <- usage$turn_delta
      turns <- usage$turns
      token_info <- usage$token_info
      cost <- usage$cost
      duration_s <- usage$duration_s
      provider_calls <- adapter_usage(request, usage)$provider_calls

      model <- tryCatch(llm$get_model(), error = function(e) NA_character_)

      # Create metadata - leverage ellmer's tracking
      metadata <- list(
        timestamp = end_time,
        model = model,
        prompt = prompt, # Keep for convenience
        instructions = self$signature@instructions,
        prompt_length = nchar(prompt),
        input_tokens = token_info$input_tokens,
        output_tokens = token_info$output_tokens,
        cached_input_tokens = token_info$cached_input_tokens,
        total_tokens = token_info$total_tokens,
        cost = cost,
        duration_s = duration_s,
        latency_ms = latency_ms, # Our measured latency (includes R overhead)
        cache = cache_state$status,
        provider_calls = provider_calls
      )
      if (!is.null(reasoning_mode) && !identical(reasoning_mode, "rationale")) {
        metadata$reasoning_mode <- reasoning_mode
      }
      if (identical(reasoning_mode, "native")) {
        metadata$native_reasoning <- native_reasoning_from_turns(turn_delta)
      }
      if (!is.null(decoded$decisions)) {
        metadata$decisions <- decoded$decisions
      }
      if (!is.null(adapter_meta)) {
        metadata$adapter_prompts <- request$attempts$prompts
        metadata$adapter <- adapter_meta$adapter
        metadata$adapter_fallback <- adapter_meta$adapter_fallback
      }
      # A chat that records runs, such as a deputy Agent, made this call as one
      # of its runs.
      agent_run <- chat_new_run_receipt(llm, run_before)
      if (!is.null(agent_run)) {
        metadata$agent_run <- agent_run
      }

      # Record trace if requested - store ellmer turns directly
      if (trace) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = result,
          prompt = request$full_prompt,
          instructions = self$signature@instructions,
          user_turn = user_turn,
          assistant_turn = assistant_turn,
          turns = turns,
          latency_ms = latency_ms,
          tokens = token_info,
          cost = cost,
          model = model,
          cache = cache_state$status,
          provider_calls = provider_calls
        )
        trace_entry$adapter_prompts <- request$attempts$prompts
        if (
          !is.null(reasoning_mode) && !identical(reasoning_mode, "rationale")
        ) {
          trace_entry$reasoning_mode <- reasoning_mode
        }
        if (!is.null(agent_run)) {
          trace_entry$agent_run <- agent_run
        }

        # Optionally include full chat object for advanced replay
        if (isTRUE(self$config$store_chat_in_traces)) {
          trace_entry$chat <- llm
        }

        self$state$traces <- append(self$state$traces, list(trace_entry))
        # Also add to global prompt history for inspect_history()
        add_to_global_history(trace_entry, source = "PredictModule")
      }

      if (is.environment(collector)) {
        graph_record_predictor_trace(
          collector,
          self,
          inputs,
          result,
          raw_output = if (length(decisions) > 0L) raw_result else NULL,
          system_prompt = system_prompt,
          adapter_exchanges = adapter_res$exchanges
        )
      }

      # Return tibble format for consistency
      tibble::tibble(
        output = list(result),
        chat = list(llm),
        metadata = list(metadata)
      )
    },

    #' @description
    #' Print the module
    print = function() {
      cli::cli_h2("PredictModule")

      cli::cli_h3("Signature")
      print(self$signature)

      if (nchar(self$template) > 0) {
        cli::cli_h3("Template")
        cli::cli_code(self$template)
      }

      if (length(self$demos) > 0) {
        cli::cli_h3("Demos")
        cli::cli_text("{length(self$demos)} demonstration{?s} loaded")
      }

      if (self$is_compiled()) {
        cli::cli_h3("Compilation Status")
        cli::cli_text("{cli::symbol$tick} Compiled")
        if (!is.null(self$config$teleprompter)) {
          cli::cli_text("  Teleprompter: {self$config$teleprompter}")
        }
        if (!is.null(self$state$best_score)) {
          cli::cli_text("  Best score: {round(self$state$best_score, 3)}")
        }
      }

      # Cache status
      cache_config <- get_cache_config()
      if (cache_config$enable) {
        stats <- cache_stats()
        if (stats$hits > 0 || stats$misses > 0) {
          cli::cli_h3("Cache")
          hit_pct <- format(stats$hit_rate * 100, digits = 1)
          cli::cli_text(
            "  Hit rate: {hit_pct}% ({stats$hits} hits, {stats$misses} misses)"
          )
        }
      }

      trace_summary <- self$trace_summary()
      if (trace_summary$n_traces > 0) {
        cli::cli_h3("Traces")
        cli::cli_text("  {trace_summary$n_traces} trace{?s} recorded")
        cli::cli_text(
          "  Total tokens: {format_trace_tokens(trace_summary$total_tokens)} (in: {format_trace_tokens(trace_summary$total_input_tokens)}, out: {format_trace_tokens(trace_summary$total_output_tokens)})"
        )
        if (!is.na(trace_summary$total_cost) && trace_summary$total_cost > 0) {
          cli::cli_text(
            "  Total cost: ${format(trace_summary$total_cost, digits = 4)}"
          )
        }
        cli::cli_text(
          "  Total row latency: {format_trace_latency(trace_summary$total_latency_ms, seconds = TRUE)}"
        )
      }

      invisible(self)
    },

    #' @description
    #' Create a reset copy of the module
    #' @return New PredictModule with reset state
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        PredictModule$new(
          signature = self$signature,
          template = self$template,
          demos = list(),
          config = list(),
          chat = self$chat
        )
      )
    },

    #' @description
    #' Create a deep copy of the module
    #' @return New PredictModule with copied state
    deepcopy = function() {
      # Copy demos
      new_demos <- if (length(self$demos) > 0) {
        lapply(self$demos, function(x) x)
      } else {
        list()
      }

      # Copy config
      new_config <- if (length(self$config) > 0) {
        lapply(self$config, function(x) x)
      } else {
        list()
      }

      # Create new signature (S7 objects need special handling)
      new_signature <- Signature(
        inputs = self$signature@inputs,
        output_type = self$signature@output_type,
        instructions = self$signature@instructions
      )

      new_module <- PredictModule$new(
        signature = new_signature,
        template = self$template,
        demos = new_demos,
        config = new_config,
        chat = self$chat
      )

      # Copy state
      new_module$state <- lapply(self$state, function(x) x)

      artifact_copy_runtime(self, new_module)
    },

    #' @description
    #' Apply optimisation parameters (instructions/template) to the module
    apply_optimization_params = function(params) {
      validate_adapter(params[["adapter"]])
      super$apply_optimization_params(params)

      if (!is.null(params$id)) {
        self$config$current_variant <- params$id
      }

      # Exact lookups: `params$instructions` would partially match an
      # `instructions_suffix` column and replace the instructions with it.
      instructions <- params[["instructions", exact = TRUE]]
      if (!is.null(instructions) && !is.na(instructions)) {
        self$signature <- with_instructions(self$signature, instructions)
        self$config$base_instructions <- NULL
      }

      suffix <- params[["instructions_suffix", exact = TRUE]]
      if (!is.null(suffix) && !is.na(suffix)) {
        # Append to the instructions the module had before any suffix, as
        # GridSearchTeleprompter does, so repeated searches do not stack.
        base <- self$config$base_instructions %||% self$signature@instructions
        self$config$base_instructions <- base
        self$signature <- with_instructions(
          self$signature,
          paste(base, suffix)
        )
      }

      if (!is.null(params$template) && !is.na(params$template)) {
        self$template <- params$template
      }

      if (!is.null(params$prompt_style) && !is.na(params$prompt_style)) {
        self$config$prompt_style <- params$prompt_style
      }

      if ("adapter" %in% names(params)) {
        self$config$adapter <- params$adapter
      }

      invisible(self)
    }
  ),

  private = list(
    # Build prompt from inputs
    build_prompt = function(inputs) {
      build_prompt(self, inputs)
    },

    # Call LLM with structured output
    # Supports multimodal inputs (images, PDFs) via ellmer Content objects
    call_llm = function(
      llm,
      request,
      output_type,
      .cache = NULL,
      rollout_id = NULL,
      .observer = NULL
    ) {
      call_llm_request(
        llm = llm,
        request = request,
        output_type = output_type,
        .cache = .cache,
        rollout_id = rollout_id,
        .observer = .observer
      )
    }
  ),

  active = list(
    #' @field demo_table Active binding that returns demos as a tibble
    demo_table = function() {
      module_demos_as_tibble(self)
    }
  )
)

#' Convert module demonstrations to the public demo-table representation
#' @noRd
module_demos_as_tibble <- function(module) {
  if (!inherits(module, "Module")) {
    cli::cli_abort("{.arg module} must be a Module object")
  }

  demos <- module$demos
  if (is.null(demos) || length(demos) == 0) {
    return(tibble::tibble())
  }

  # Convert each demo to a flat row
  rows <- lapply(demos, function(demo) {
    row <- list()

    # Add inputs
    if (!is.null(demo$inputs) && is.list(demo$inputs)) {
      for (name in names(demo$inputs)) {
        row[[name]] <- demo$inputs[[name]]
      }
    }

    # Add output(s)
    output <- demo$output
    if (is.null(output)) {
      row[["output"]] <- NA
    } else if (is.list(output) && !is.null(names(output))) {
      # Nested output - flatten into separate columns
      for (name in names(output)) {
        row[[name]] <- output[[name]]
      }
    } else {
      # Simple output
      row[["output"]] <- output
    }

    row
  })

  # Combine into tibble
  tbl_rows <- lapply(rows, tibble::as_tibble_row)
  if (length(tbl_rows) == 0L) {
    return(tibble::tibble())
  }
  purrr::list_rbind(tbl_rows)
}
