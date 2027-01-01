#' R6 ReactModule Class
#'
#' @description
#' ReAct-style module that can use tools during execution.
#' Extends PredictModule with tool registration and multi-turn reasoning.
#'
#' The ReAct (Reasoning and Acting) pattern allows the LLM to:
#' 1. Reason about the problem
#' 2. Take actions via tool calls
#' 3. Observe results
#' 4. Continue until a final answer is reached
#'
#' @keywords internal
#' @noRd
ReactModule <- R6::R6Class(
  "ReactModule",
  inherit = PredictModule,

  public = list(
    #' @field tools List of ToolDef objects for the module
    tools = NULL,

    #' @field max_iterations Maximum number of ReAct tool iterations
    max_iterations = 10L,

    #' @description
    #' Initialize a new ReactModule
    #' @param signature S7 Signature object
    #' @param tools List of ellmer ToolDef objects
    #' @param max_iterations Maximum tool-call iterations. dsprrr installs an
    #'   ellmer tool-request guard when callbacks are available and validates the
    #'   native turn history before finalization.
    #' @param template Optional glue template string
    #' @param demos Optional list of demonstrations
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    #' @param finalization How to obtain the final output. `"structured"` makes
    #'   a structured follow-up request. `"submit"` accepts a schema-validated
    #'   `submit` tool call during the tool loop.
    initialize = function(
      signature,
      tools = list(),
      max_iterations = 10L,
      template = "",
      demos = list(),
      config = list(),
      chat = NULL,
      finalization = "structured"
    ) {
      super$initialize(signature, template, demos, config, chat)

      validate_react_tools(tools)
      finalization <- validate_react_finalization(
        config$.react_finalization %||% finalization
      )
      if (identical(finalization, "submit")) {
        validate_react_submit_tool_names(tools)
        react_submit_tool(signature@output_type)
      }
      self$config$.react_finalization <- finalization

      max_iterations <- as.integer(max_iterations)
      if (
        length(max_iterations) != 1L ||
          is.na(max_iterations) ||
          max_iterations < 1L
      ) {
        cli::cli_abort("max_iterations must be a positive integer")
      }

      self$tools <- tools
      self$max_iterations <- max_iterations
    },

    #' @description
    #' Add a tool to the module
    #' @param tool An ellmer ToolDef object
    #' @param replace If `FALSE` (the default), a tool with the same name is
    #'   an error. If `TRUE`, the new tool replaces it in place.
    #' @return The module (invisibly), for chaining
    add_tool = function(tool, replace = FALSE) {
      if (!inherits(tool, "ellmer::ToolDef")) {
        cli::cli_abort(
          "tool must be an ellmer ToolDef object",
          class = "dsprrr_react_tools_error"
        )
      }
      if (!rlang::is_bool(replace)) {
        cli::cli_abort("{.arg replace} must be TRUE or FALSE")
      }

      existing <- match(tool@name, self$list_tools())
      if (is.na(existing)) {
        self$tools <- c(self$tools, list(tool))
      } else if (replace) {
        self$tools[[existing]] <- tool
      } else {
        cli::cli_abort(
          c(
            "The module already has a tool named {.val {tool@name}}",
            "i" = "Use {.code add_tool(tool, replace = TRUE)} to replace it."
          ),
          class = "dsprrr_react_tools_error"
        )
      }

      # Also register on stored Chat if present
      if (!is.null(self$chat)) {
        self$chat$register_tool(tool)
      }

      invisible(self)
    },

    #' @description
    #' Remove a tool from the module
    #' @param name The name of the tool to remove
    #' @return The module (invisibly), for chaining
    remove_tool = function(name) {
      tool_names <- vapply(self$tools, function(t) t@name, character(1))
      idx <- match(name, tool_names)

      if (is.na(idx)) {
        cli::cli_warn("Tool {.val {name}} not found in module")
      } else {
        self$tools <- self$tools[-idx]
      }

      invisible(self)
    },

    #' @description
    #' List registered tools
    #' @return Character vector of tool names
    list_tools = function() {
      if (length(self$tools) == 0) {
        return(character(0))
      }
      vapply(self$tools, function(t) t@name, character(1))
    },

    #' @description
    #' Execute the module with given inputs
    #' @param batch Named list or one-row data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Logical or NULL for cache control. ReAct tool loops
    #'   always bypass the response cache.
    #' @param ... Additional arguments
    #' @return Tibble with result, .chat, .metadata columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      ...,
      .history = NULL
    ) {
      validate_cache_arg(.cache)
      assert_explicit_react_history(
        self,
        .history,
        entrypoint = "ReactModule$forward()"
      )
      if (
        !is.null(.history) &&
          is.data.frame(batch) &&
          nrow(batch) != 1L
      ) {
        assert_explicit_history_scalar(
          .history,
          list(kind = "batch"),
          "ReactModule$forward()"
        )
      }
      inputs <- single_row_forward_inputs(batch, self)

      if (!is.null(.history)) {
        assert_explicit_history_scalar(
          .history,
          module_input_contract(self, inputs),
          "ReactModule$forward()"
        )
      }

      request <- build_module_request(self, inputs)
      llm <- resolve_module_llm(self, .llm = .llm)
      if (!is.null(.history)) {
        llm <- react_history_prepare(llm, .history)
      }
      llm <- prepare_chat_for_request(llm, request)
      active_adapter <- resolve_module_adapter(self)
      if (
        !is.null(active_adapter) &&
          isFALSE(active_adapter@use_native_function_calling)
      ) {
        validate_react_tools(self$tools)
        return(react_forward_text_tools(
          module = self,
          inputs = inputs,
          request = request,
          llm = llm,
          adapter = active_adapter,
          trace = trace,
          .history = .history
        ))
      }
      finalization <- validate_react_finalization(
        self$config$.react_finalization %||% "structured"
      )
      validate_react_tools(self$tools)
      start_turn_count <- tryCatch(
        length(llm$get_turns()),
        error = function(e) 0L
      )

      submit_runtime <- NULL
      remove_submit_callback <- NULL
      submit_invocation_marker <- if (identical(finalization, "submit")) {
        new.env(parent = emptyenv())
      } else {
        NULL
      }
      if (identical(finalization, "submit")) {
        submit_runtime <- react_submit_prepare(
          llm,
          self$tools,
          self$signature@output_type
        )
        on.exit(
          react_submit_cleanup(
            llm,
            submit_runtime,
            remove_submit_callback
          ),
          add = TRUE
        )
      }

      # Register all tools on the Chat. `tools` is a public field, so check
      # again that no tool would replace another of the same name.
      if (!identical(finalization, "submit")) {
        for (tool in self$tools) {
          llm$register_tool(tool)
        }
      }

      prompt <- request$full_prompt
      collector <- dsprrr_context_get("bootstrap_trace_collector")
      system_prompt <- graph_rollout_system_prompt(collector, llm)

      start_time <- Sys.time()

      get_turns_safe <- function(chat) {
        tryCatch(
          {
            fn <- chat$get_turns
            if (!is.function(fn)) {
              return(list())
            }
            fn()
          },
          error = function(e) list()
        )
      }

      count_tool_iterations <- function(turns) {
        sum(vapply(
          turns,
          function(turn) {
            inherits(turn, "ellmer::AssistantTurn") &&
              any(vapply(
                turn@contents,
                inherits,
                logical(1),
                "ellmer::ContentToolRequest"
              ))
          },
          logical(1)
        ))
      }

      if (identical(finalization, "submit")) {
        remove_submit_callback <- react_submit_on_request_end(
          llm,
          function(turn) {
            if (!inherits(turn, "ellmer::AssistantTurn")) {
              return(invisible(NULL))
            }

            current_turns <- get_turns_safe(llm)
            current_run_turns <- if (length(current_turns) > start_turn_count) {
              current_turns[
                seq.int(start_turn_count + 1L, length(current_turns))
              ]
            } else {
              list(turn)
            }
            iteration_count <- count_tool_iterations(current_run_turns)
            if (iteration_count > self$max_iterations) {
              cli::cli_abort(
                "ReAct exceeded max_iterations ({self$max_iterations})",
                class = "dsprrr_react_iteration_limit"
              )
            }

            requests <- Filter(
              function(content) {
                inherits(content, "ellmer::ContentToolRequest")
              },
              turn@contents
            )
            submit_requests <- Filter(
              function(request) identical(request@name, "submit"),
              requests
            )
            if (length(submit_requests) == 0L) {
              return(invisible(NULL))
            }
            if (length(requests) != 1L || length(submit_requests) != 1L) {
              cli::cli_abort(
                c(
                  "A ReAct submit request cannot share a turn with other tools",
                  "i" = "The request was rejected before any tool was run."
                ),
                class = "dsprrr_react_submit_mixed_tools"
              )
            }

            submit_request <- submit_requests[[1L]]
            submitted_value <- tryCatch(
              react_submit_validate(
                submit_request@arguments,
                self$signature@output_type,
                !inherits(
                  self$signature@output_type,
                  "ellmer::TypeObject"
                )
              ),
              dsprrr_react_submit_validation_error = function(error) error
            )
            if (
              inherits(
                submitted_value,
                "dsprrr_react_submit_validation_error"
              )
            ) {
              submit_runtime$validation_state$invalid_submit <- submitted_value
              return(invisible(NULL))
            }
            react_submit_completed(
              submit_request,
              submitted_value,
              submit_invocation_marker
            )
          }
        )
      }

      # ellmer's callback fires before executing a tool. The returned remover
      # keeps this per-run guard from leaking into subsequent conversations.
      active_tool_spans <- new.env(parent = emptyenv())
      if (is.function(llm$on_tool_request)) {
        remove_iteration_guard <- llm$on_tool_request(function(request) {
          current_turns <- get_turns_safe(llm)
          current_run_turns <- if (length(current_turns) > start_turn_count) {
            current_turns[seq.int(start_turn_count + 1L, length(current_turns))]
          } else {
            list()
          }
          iteration_count <- count_tool_iterations(current_run_turns)
          if (iteration_count > self$max_iterations) {
            cli::cli_abort(
              "ReAct exceeded max_iterations ({self$max_iterations})",
              class = "dsprrr_react_iteration_limit"
            )
          }
          tool_name <- tryCatch(request@name, error = function(e) "tool")
          tool_id <- tryCatch(request@id, error = function(e) NULL)
          tool_args <- tryCatch(request@arguments, error = function(e) NULL)
          tool_span <- lifecycle_start_span(
            component_kind = "tool",
            component_name = tool_name,
            attributes = list(
              tool_name = tool_name,
              tool_id = tool_id,
              iteration = iteration_count
            ),
            payload = list(arguments = tool_args)
          )
          key <- if (
            is.character(tool_id) && length(tool_id) == 1L && nzchar(tool_id)
          ) {
            tool_id
          } else {
            tool_span$call_id
          }
          assign(key, tool_span, envir = active_tool_spans)
          invisible(NULL)
        })
        if (is.function(remove_iteration_guard)) {
          on.exit(remove_iteration_guard(), add = TRUE)
        }
      }
      if (is.function(llm$on_tool_result)) {
        remove_tool_result_observer <- llm$on_tool_result(function(result) {
          request <- tryCatch(result@request, error = function(e) NULL)
          tool_id <- tryCatch(request@id, error = function(e) NULL)
          tool_name <- tryCatch(request@name, error = function(e) "tool")
          tool_error <- tryCatch(result@error, error = function(e) NULL)
          tool_value <- tryCatch(result@value, error = function(e) NULL)
          tool_span <- if (
            is.character(tool_id) &&
              length(tool_id) == 1L &&
              exists(tool_id, envir = active_tool_spans, inherits = FALSE)
          ) {
            sp <- get(tool_id, envir = active_tool_spans, inherits = FALSE)
            rm(list = tool_id, envir = active_tool_spans)
            sp
          } else {
            NULL
          }
          if (!is.null(tool_span)) {
            if (!is.null(tool_error)) {
              lifecycle_error_span(
                tool_span,
                error = tool_error,
                payload = list(result = tool_value)
              )
            } else {
              lifecycle_end_span(
                tool_span,
                payload = list(result = tool_value)
              )
            }
          } else {
            lifecycle_emit(
              component_kind = "tool",
              component_name = tool_name,
              phase = if (is.null(tool_error)) "end" else "error",
              status = if (is.null(tool_error)) "ok" else "error",
              error = tool_error,
              attributes = list(tool_name = tool_name, tool_id = tool_id),
              payload = list(result = tool_value)
            )
          }
          invisible(NULL)
        })
        if (is.function(remove_tool_result_observer)) {
          on.exit(remove_tool_result_observer(), add = TRUE)
        }
      }

      n_turns_before <- length(get_turns_safe(llm))
      submit_completion <- NULL
      user_turn_before_completion <- NULL
      final_turn_before_completion <- NULL

      lifecycle_with_span(
        component_kind = "provider",
        component_name = "chat",
        expr = tryCatch(
          {
            do.call(
              llm$chat,
              c(prompt_parts(request$payload), list(echo = "none"))
            )
          },
          dsprrr_react_submit_completed = function(error) {
            if (
              !identical(finalization, "submit") ||
                is.null(submit_invocation_marker) ||
                !identical(
                  error$invocation_marker,
                  submit_invocation_marker
                )
            ) {
              rlang::cnd_signal(error)
            }
            submit_completion <<- error
            invisible(NULL)
          },
          error = function(e) {
            if (
              inherits(
                e,
                c(
                  "dsprrr_react_iteration_limit",
                  "dsprrr_react_submit_mixed_tools"
                )
              )
            ) {
              rlang::cnd_signal(e)
            }
            cli::cli_abort(
              "LLM call failed in ReAct loop: {e$message}",
              class = "dsprrr_provider_error",
              parent = e
            )
          }
        ),
        attributes = list(
          model = tryCatch(llm$get_model(), error = function(e) {
            NA_character_
          }),
          provider = tryCatch(
            detect_provider_name(llm),
            error = function(e) NA_character_
          ),
          react = TRUE
        ),
        payload = list(prompt = request$payload)
      )

      if (!is.null(submit_completion)) {
        user_turn_before_completion <- tryCatch(
          llm$last_turn(role = "user"),
          error = function(e) NULL
        )
        final_turn_before_completion <- tryCatch(
          llm$last_turn(role = "assistant"),
          error = function(e) NULL
        )
        react_submit_complete(
          llm,
          submit_completion$request,
          submit_completion$value
        )
      } else if (identical(finalization, "submit")) {
        cli::cli_abort(
          c(
            "ReAct submit finalization requires a valid submit tool call",
            "i" = "The model returned without submitting the declared output."
          ),
          class = "dsprrr_react_submit_missing"
        )
      }

      all_conversation_turns <- get_turns_safe(llm)
      n_turns_after <- length(all_conversation_turns)

      new_turns <- if (n_turns_after > n_turns_before) {
        all_conversation_turns[seq(n_turns_before + 1L, n_turns_after)]
      } else {
        list()
      }

      tool_calls <- list()
      iterations <- 0L
      all_turns <- list()

      for (turn in new_turns) {
        if (turn@role != "assistant") {
          next
        }
        all_turns <- c(all_turns, list(turn))

        turn_tool_calls <- list()
        for (content in turn@contents) {
          if (inherits(content, "ellmer::ContentToolRequest")) {
            turn_tool_calls <- c(
              turn_tool_calls,
              list(list(
                iteration = iterations + 1L,
                tool_name = content@name,
                tool_id = content@id,
                arguments = content@arguments
              ))
            )
          }
        }

        if (length(turn_tool_calls) > 0) {
          iterations <- iterations + 1L
          tool_calls <- c(tool_calls, turn_tool_calls)
        }
      }

      if (iterations == 0L) {
        iterations <- 1L
      }

      if (iterations > self$max_iterations) {
        cli::cli_abort(
          c(
            "ReAct exceeded max_iterations ({self$max_iterations})",
            "x" = "The model produced {iterations} tool-call iterations.",
            "i" = "Increase max_iterations if more reasoning steps are needed."
          ),
          class = "dsprrr_react_iteration_limit"
        )
      }

      adapter_res <- NULL
      result <- if (!is.null(submit_completion)) {
        submit_completion$value
      } else if (!is.null(active_adapter)) {
        tryCatch(
          {
            final_request <- build_prompt_request(
              prompt = "Based on the conversation above, provide your final answer.",
              instructions = self$signature@instructions %||% "",
              inputs = inputs
            )
            adapter_res <- adapter_call_llm(
              adapter = active_adapter,
              module = self,
              llm = llm,
              inputs = inputs,
              request = final_request,
              output_type = self$signature@output_type,
              .cache = FALSE,
              use_template = FALSE
            )
            adapter_res$output
          },
          error = function(e) {
            cli::cli_abort(
              "Failed to get structured output: {e$message}",
              parent = e
            )
          }
        )
      } else {
        tryCatch(
          {
            llm$chat_structured(
              "Based on the conversation above, provide your final answer.",
              type = self$signature@output_type,
              echo = "none"
            )
          },
          error = function(e) {
            cli::cli_abort(
              "Failed to get structured output: {e$message}",
              parent = e
            )
          }
        )
      }

      # Capture every assistant turn added during finalization (including any
      # fallback attempts made by an active adapter) so usage totals and traces
      # account for all finalization provider calls.
      if (is.null(submit_completion)) {
        post_final_turns <- get_turns_safe(llm)
        if (length(post_final_turns) > n_turns_after) {
          finalization_turns <- Filter(
            function(turn) identical(turn@role, "assistant"),
            post_final_turns[seq(n_turns_after + 1L, length(post_final_turns))]
          )
          if (length(finalization_turns) > 0L) {
            all_turns <- c(all_turns, finalization_turns)
          }
        }
      }

      # Calculate metrics
      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      # Get the final assistant turn
      final_turn <- tryCatch(
        final_turn_before_completion %||% llm$last_turn(role = "assistant"),
        error = function(e) NULL
      )

      # Get the initial user turn
      new_user_turns <- Filter(
        function(turn) identical(turn@role, "user"),
        new_turns
      )
      user_turn <- tryCatch(
        if (length(new_user_turns) > 0L) {
          new_user_turns[[1L]]
        } else {
          user_turn_before_completion %||% llm$last_turn(role = "user")
        },
        error = function(e) NULL
      )
      turns <- tryCatch(
        {
          current_turns <- llm$get_turns()
          new_start <- start_turn_count + 1L
          if (new_start <= length(current_turns)) {
            current_turns[seq.int(new_start, length(current_turns))]
          } else {
            list()
          }
        },
        error = function(e) c(list(user_turn), all_turns, list(final_turn))
      )

      # Aggregate token info from all turns
      total_input <- 0
      total_output <- 0
      total_cached <- 0
      turn_costs <- numeric()
      total_duration <- 0

      for (turn in all_turns) {
        if (!is.null(turn@tokens)) {
          total_input <- total_input + (turn@tokens[1] %||% 0)
          total_output <- total_output + (turn@tokens[2] %||% 0)
          total_cached <- total_cached + (turn@tokens[3] %||% 0)
        }
        turn_costs <- c(turn_costs, turn@cost %||% NA_real_)
        total_duration <- total_duration + (turn@duration %||% 0)
      }

      # Add final turn metrics
      final_turn_in_all_turns <- !is.null(final_turn) &&
        any(vapply(
          all_turns,
          identical,
          logical(1),
          final_turn
        ))
      if (
        !is.null(final_turn) &&
          !final_turn_in_all_turns &&
          !is.null(final_turn@tokens)
      ) {
        total_input <- total_input + (final_turn@tokens[1] %||% 0)
        total_output <- total_output + (final_turn@tokens[2] %||% 0)
        total_cached <- total_cached + (final_turn@tokens[3] %||% 0)
        turn_costs <- c(turn_costs, final_turn@cost %||% NA_real_)
        total_duration <- total_duration + (final_turn@duration %||% 0)
      }
      total_cost <- sum_cost_values(turn_costs)

      model <- tryCatch(llm$get_model(), error = function(e) NA_character_)

      conversation_history <- if (!is.null(.history)) {
        react_history_finish(llm, .history)
      } else {
        NULL
      }

      full_trajectory <- is.environment(collector) &&
        isTRUE(collector$full_trajectory)
      sampled_steps <- react_extract_trajectory(
        turns,
        tool_calls,
        exclude_submit = identical(finalization, "submit"),
        truncate = !full_trajectory
      )
      # Keep the public summary compact even when training needs full results.
      trajectory <- if (full_trajectory) {
        react_normalize_trajectory(sampled_steps)
      } else {
        sampled_steps
      }

      # Create metadata
      metadata <- list(
        timestamp = end_time,
        model = model,
        prompt = prompt,
        instructions = self$signature@instructions,
        input_tokens = total_input,
        output_tokens = total_output,
        cached_input_tokens = total_cached,
        total_tokens = total_input + total_output,
        cost = total_cost,
        duration_s = total_duration,
        latency_ms = latency_ms,
        iterations = iterations,
        tool_calls = tool_calls,
        trajectory = trajectory,
        history = turns,
        finalization = if (!is.null(submit_completion)) {
          "submit"
        } else {
          "structured-followup"
        },
        termination_reason = if (!is.null(submit_completion)) {
          "submitted"
        } else {
          "structured"
        },
        tools_used = unique(vapply(
          tool_calls,
          function(x) x$tool_name,
          character(1)
        ))
      )
      if (!is.null(.history)) {
        metadata$conversation_history <- conversation_history
      }

      # Record trace if requested
      if (trace) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = result,
          prompt = request$full_prompt,
          instructions = self$signature@instructions,
          user_turn = user_turn,
          assistant_turn = final_turn,
          turns = turns,
          all_turns = all_turns,
          tool_calls = tool_calls,
          trajectory = trajectory,
          iterations = iterations,
          finalization = metadata$finalization,
          termination_reason = metadata$termination_reason,
          latency_ms = latency_ms,
          tokens = list(
            input_tokens = total_input,
            output_tokens = total_output,
            cached_input_tokens = total_cached,
            total_tokens = total_input + total_output
          ),
          cost = total_cost,
          model = model
        )

        if (isTRUE(self$config$store_chat_in_traces)) {
          trace_entry$chat <- llm
        }

        self$state$traces <- append(self$state$traces, list(trace_entry))

        # Also add to global prompt history for inspect_history()
        add_to_global_history(trace_entry, source = "ReactModule")
      }

      if (is.environment(collector)) {
        graph_record_predictor_trace(
          collector,
          self,
          inputs,
          result,
          trajectory = sampled_steps,
          system_prompt = system_prompt,
          adapter_exchanges = adapter_res$exchanges,
          react_prompt = request$payload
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
      cli::cli_h2("ReactModule")

      cli::cli_h3("Signature")
      print(self$signature)

      if (length(self$tools) > 0) {
        cli::cli_h3("Tools")
        tool_names <- self$list_tools()
        for (name in tool_names) {
          cli::cli_text("  {cli::symbol$bullet} {name}")
        }
        cli::cli_text("  Max iterations: {self$max_iterations}")
      }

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
    #' @return New ReactModule with reset state
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        ReactModule$new(
          signature = self$signature,
          tools = self$tools,
          max_iterations = self$max_iterations,
          finalization = self$config$.react_finalization %||% "structured",
          template = self$template,
          demos = list(),
          config = list(),
          chat = self$chat
        )
      )
    },

    #' @description
    #' Create a deep copy of the module
    #' @return New ReactModule with copied state
    deepcopy = function() {
      new_demos <- if (length(self$demos) > 0) {
        lapply(self$demos, function(x) x)
      } else {
        list()
      }

      new_config <- if (length(self$config) > 0) {
        lapply(self$config, function(x) x)
      } else {
        list()
      }

      new_signature <- Signature(
        inputs = self$signature@inputs,
        output_type = self$signature@output_type,
        instructions = self$signature@instructions
      )

      new_module <- ReactModule$new(
        signature = new_signature,
        tools = self$tools, # Tools are immutable ToolDef objects
        max_iterations = self$max_iterations,
        finalization = self$config$.react_finalization %||% "structured",
        template = self$template,
        demos = new_demos,
        config = new_config,
        chat = self$chat
      )

      new_module$state <- lapply(self$state, function(x) x)

      artifact_copy_runtime(self, new_module)
    }
  )
)


#' Extract a plain-data ReAct trajectory from native turns and tool calls
#' @noRd
react_extract_trajectory <- function(
  turns = list(),
  tool_calls = list(),
  exclude_submit = FALSE,
  truncate = TRUE
) {
  if (!is.list(turns) || length(turns) == 0L) {
    return(list())
  }

  # Index tool results by request ID across UserTurns
  results_by_id <- list()
  for (turn in turns) {
    contents <- tryCatch(turn@contents, error = function(e) list())
    for (content in contents) {
      if (inherits(content, "ellmer::ContentToolResult")) {
        req_id <- tryCatch(content@request@id, error = function(e) NULL)
        if (is.character(req_id) && length(req_id) == 1L && nzchar(req_id)) {
          err <- tryCatch(content@error, error = function(e) NULL)
          val <- tryCatch(content@value, error = function(e) NULL)
          obs_text <- if (!is.null(err)) {
            paste0("Error: ", paste(as.character(err), collapse = " "))
          } else {
            react_trajectory_plain_text(val, truncate = truncate)
          }
          results_by_id[[req_id]] <- obs_text
        }
      }
    }
  }

  steps <- list()
  for (turn in turns) {
    if (!inherits(turn, "ellmer::AssistantTurn")) {
      next
    }
    contents <- tryCatch(turn@contents, error = function(e) list())
    text_parts <- character()
    requests <- list()
    for (content in contents) {
      if (inherits(content, "ellmer::ContentText")) {
        txt <- trimws(as.character(content@text %||% ""))
        if (nzchar(txt)) {
          text_parts <- c(text_parts, txt)
        }
      } else if (inherits(content, "ellmer::ContentToolRequest")) {
        requests[[length(requests) + 1L]] <- content
      }
    }
    if (length(requests) == 0L) {
      next
    }
    thought_text <- paste(text_parts, collapse = " ")
    for (req in requests) {
      tool_name <- tryCatch(as.character(req@name), error = function(e) "")
      if (isTRUE(exclude_submit) && identical(tool_name, "submit")) {
        next
      }
      req_id <- tryCatch(as.character(req@id), error = function(e) "")
      args_val <- tryCatch(req@arguments, error = function(e) list())
      args_json <- tryCatch(
        as.character(jsonlite::toJSON(
          args_val,
          auto_unbox = TRUE,
          null = "null"
        )),
        error = function(e) "{}"
      )
      obs <- if (nzchar(req_id) && req_id %in% names(results_by_id)) {
        results_by_id[[req_id]]
      } else {
        ""
      }
      steps[[length(steps) + 1L]] <- list(
        step = as.integer(length(steps) + 1L),
        thought = thought_text,
        tool_name = tool_name,
        arguments = args_json,
        observation = obs
      )
      thought_text <- ""
    }
  }

  steps
}

react_trajectory_plain_text <- function(
  value,
  max_chars = 400L,
  truncate = TRUE
) {
  if (is.null(value)) {
    return("")
  }
  txt <- if (is.atomic(value)) {
    paste(as.character(value), collapse = ", ")
  } else {
    tryCatch(
      as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null")),
      error = function(e) paste(as.character(value), collapse = " ")
    )
  }
  if (truncate && nchar(txt) > max_chars) {
    paste0(substr(txt, 1L, max_chars - 3L), "...")
  } else {
    txt
  }
}

react_normalize_trajectory_step <- function(step, index = 1L, truncate = TRUE) {
  if (!is.list(step)) {
    return(NULL)
  }
  step_num <- as.integer(step$step %||% step$iteration %||% index)
  thought <- if (
    is.character(step$thought) &&
      length(step$thought) == 1L &&
      !is.na(step$thought)
  ) {
    step$thought
  } else {
    ""
  }
  tool_raw <- step$tool_name %||% step$action %||% ""
  tool_name <- if (
    is.character(tool_raw) && length(tool_raw) >= 1L && !is.na(tool_raw[[1L]])
  ) {
    tool_raw[[1L]]
  } else {
    ""
  }
  raw_args <- if (!is.null(step$arguments)) {
    step$arguments
  } else {
    step$action_input
  }
  arguments <- if (is.null(raw_args)) {
    "{}"
  } else if (is.list(raw_args)) {
    tryCatch(
      as.character(jsonlite::toJSON(
        raw_args,
        auto_unbox = TRUE,
        null = "null"
      )),
      error = function(e) "{}"
    )
  } else {
    val <- as.character(raw_args)[[1L]]
    if (is.na(val) || !nzchar(trimws(val))) "{}" else val
  }
  observation <- if (is.null(step$observation)) {
    ""
  } else {
    react_trajectory_plain_text(step$observation, truncate = truncate)
  }
  list(
    step = step_num,
    thought = thought,
    tool_name = tool_name,
    arguments = arguments,
    observation = observation
  )
}

react_normalize_trajectory <- function(trajectory, truncate = TRUE) {
  if (!is.list(trajectory) || length(trajectory) == 0L) {
    return(list())
  }
  steps <- list()
  for (i in seq_along(trajectory)) {
    norm <- react_normalize_trajectory_step(
      trajectory[[i]],
      index = i,
      truncate = truncate
    )
    if (!is.null(norm)) {
      steps[[length(steps) + 1L]] <- norm
    }
  }
  steps
}

react_format_trajectory_lines <- function(trajectory) {
  steps <- react_normalize_trajectory(trajectory)
  if (length(steps) == 0L) {
    return(character())
  }
  lines <- "Trajectory:"
  for (i in seq_along(steps)) {
    step <- steps[[i]]
    lines <- c(lines, paste0("  Step ", step$step %||% i, ":"))
    if (nzchar(step$thought)) {
      lines <- c(lines, paste0("    Thought: ", step$thought))
    }
    if (nzchar(step$tool_name)) {
      action_str <- if (
        identical(tolower(step$tool_name), "finish") &&
          identical(step$arguments, "{}") &&
          !nzchar(step$observation)
      ) {
        "finish"
      } else {
        paste0(step$tool_name, "(", step$arguments, ")")
      }
      lines <- c(lines, paste0("    Action: ", action_str))
    }
    if (nzchar(step$observation)) {
      lines <- c(lines, paste0("    Observation: ", step$observation))
    }
  }
  lines
}

react_format_trajectory_inline <- function(trajectory) {
  steps <- react_normalize_trajectory(trajectory)
  if (length(steps) == 0L) {
    return("")
  }
  parts <- vapply(
    steps,
    function(step) {
      tool <- step$tool_name %||% ""
      args <- step$arguments %||% "{}"
      obs <- step$observation %||% ""
      if (!nzchar(tool)) {
        return("")
      }
      if (identical(tolower(tool), "finish") && !nzchar(obs)) {
        return("")
      }
      paste0(tool, "(", args, ") -> ", obs)
    },
    character(1)
  )
  parts <- parts[nzchar(parts)]
  paste(parts, collapse = "; ")
}

#' Check a ReAct tool list
#'
#' ellmer registers tools on a Chat by name and silently replaces an existing
#' tool with the same name, so a duplicate would shadow an earlier tool while
#' the module still listed both.
#' @noRd
validate_react_tools <- function(tools) {
  if (!is.list(tools)) {
    cli::cli_abort(
      "tools must be a list of ToolDef objects",
      class = "dsprrr_react_tools_error"
    )
  }
  for (i in seq_along(tools)) {
    if (!inherits(tools[[i]], "ellmer::ToolDef")) {
      cli::cli_abort(
        c(
          "All tools must be ellmer ToolDef objects",
          "x" = "tools[[{i}]] is a {.cls {class(tools[[i]])[1]}}"
        ),
        class = "dsprrr_react_tools_error"
      )
    }
  }
  tool_names <- vapply(tools, function(tool) tool@name, character(1))
  duplicates <- unique(tool_names[duplicated(tool_names)])
  if (length(duplicates) > 0L) {
    cli::cli_abort(
      c(
        "ReAct tool names must be unique",
        "x" = "Duplicate name{?s}: {.val {duplicates}}",
        "i" = "A later tool would replace an earlier one on the chat."
      ),
      class = "dsprrr_react_tools_error"
    )
  }
  invisible(tools)
}


#' Create a tool-using ReAct module
#'
#' @description
#' `react()` builds an agent that alternates between reasoning and calling
#' tools until it can answer, then returns an answer that follows the signature
#' (the ReAct pattern).
#'
#' @param signature A signature from [signature()], or a signature string.
#' @param tools A list of ellmer tool definitions, made with
#'   [ellmer::tool()], [ragnar_tool()], [create_search_tool()] or
#'   [as_ellmer_tool()]. Their names must be unique. The module's
#'   `$add_tool(tool, replace = FALSE)` adds one later; with `replace = TRUE`
#'   it replaces the tool of the same name.
#' @param max_iterations Maximum number of tool-calling rounds. Several tool
#'   calls in one model turn count as one round. Exceeding the limit is an
#'   error.
#' @param chat,template,demos,config As in [module()].
#' @param finalization How to obtain the final output. `"structured"` (the
#'   default) makes a structured follow-up request. `"submit"` adds a reserved
#'   `submit` tool and returns a valid submission from the tool loop.
#' @param ... Must be empty.
#'
#' @details
#' ellmer runs the tool-calling loop: the model's tool requests are executed
#' and their results sent back, keeping ellmer's turn history and tool-call
#' IDs. With `finalization = "structured"`, one more request asks for the final
#' answer in the signature's output format. With `finalization = "submit"`,
#' the model calls the schema-derived `submit` tool to finish within the same
#' loop. The submission is validated against the signature, and no additional
#' provider request is made after it. Submit finalization requires an ellmer
#' Chat with public request-end callbacks and tool-registry methods.
#'
#' ReAct always runs its tool loop and bypasses the response cache, even when
#' you pass `.cache = TRUE` to [run()].
#'
#' [run()] accepts one input at a time for this module; use [run_dataset()]
#' for several. With `.return_format = "structured"`, the metadata records
#' `iterations`, `tool_calls` and `tools_used`.
#'
#' @return A module (an R6 object of class `ReactModule`) to use with [run()]
#'   and [run_dataset()].
#' @export
#' @family program constructors
#' @examples
#' lookup_population <- ellmer::tool(
#'   function(city) {
#'     switch(city, Paris = "2.1 million", Lyon = "0.5 million", "unknown")
#'   },
#'   name = "lookup_population",
#'   description = "Look up the population of a French city.",
#'   arguments = list(city = ellmer::type_string("City name"))
#' )
#'
#' agent <- react(
#'   "question -> answer",
#'   tools = list(lookup_population),
#'   max_iterations = 5L
#' )
#' submit_agent <- react("question -> answer", finalization = "submit")
#' agent
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   llm <- ellmer::chat_openai(model = "gpt-6-luna")
#'   run(
#'     agent,
#'     question = "How many more people live in Paris than in Lyon?",
#'     .llm = llm
#'   )
#'
#'   questions <- data.frame(
#'     question = c("Population of Paris?", "Population of Lyon?")
#'   )
#'   run_dataset(agent, questions, .llm = llm)
#' }
#' }
react <- function(
  signature,
  tools = list(),
  max_iterations = 10L,
  chat = NULL,
  template = "",
  demos = list(),
  config = list(),
  finalization = c("structured", "submit"),
  ...
) {
  reject_partial_argument_matches(sys.call(), sys.function())
  reject_constructor_arguments(
    "react",
    ...,
    hint = "Use code_act() for tools plus code execution."
  )

  if (is.character(signature)) {
    signature <- signature(signature)
  }
  if (!S7::S7_inherits(signature, Signature)) {
    cli::cli_abort(c(
      "`signature` must be a Signature object or string notation",
      "x" = "You provided: {.cls {class(signature)[1]}}"
    ))
  }
  assert_ellmer_chat(chat, arg = "chat", allow_null = TRUE)

  finalization <- tryCatch(
    match.arg(finalization),
    error = function(error) {
      cli::cli_abort(
        "{.arg finalization} must be {.val structured} or {.val submit}",
        class = "dsprrr_react_finalization_error",
        parent = error
      )
    }
  )
  if (is.null(config)) {
    config <- list()
  }
  if (!is.list(config)) {
    cli::cli_abort("{.arg config} must be a list")
  }
  config$.react_finalization <- finalization

  mod <- ReactModule$new(
    signature = signature,
    tools = tools,
    max_iterations = max_iterations,
    finalization = finalization,
    template = template,
    demos = demos,
    config = config,
    chat = chat
  )
  stamp_module_kind(mod, "react")
}

#' Parse and execute a single text-based ReAct tool invocation
#' @noRd
react_execute_text_tool <- function(
  tool_map,
  action_name,
  action_input,
  iteration,
  request_index,
  async_state = NULL
) {
  tool <- tool_map[[action_name]]
  if (is.null(tool)) {
    return(paste0("Error: Unknown tool '", action_name, "'."))
  }

  parsed_args <- if (!is.null(action_input) && nzchar(trimws(action_input))) {
    tryCatch(
      list(
        ok = TRUE,
        value = adapter_parse_json_text(action_input, repair = TRUE)
      ),
      error = function(e) {
        list(ok = FALSE, message = conditionMessage(e))
      }
    )
  } else {
    list(ok = TRUE, value = list())
  }

  if (!isTRUE(parsed_args$ok)) {
    return(paste0("Error: Invalid Action Input JSON: ", parsed_args$message))
  }

  args <- parsed_args$value
  if (is.null(args)) {
    args <- list()
  } else if (!is.list(args)) {
    args <- list(args)
  }

  span <- lifecycle_start_span(
    component_kind = "tool",
    component_name = action_name,
    attributes = list(
      tool_name = action_name,
      iteration = iteration,
      request_index = request_index
    ),
    payload = list(arguments = args)
  )
  if (!is.null(async_state)) {
    async_state$tool_span <- span
  }
  failure <- function(error) {
    lifecycle_error_span(span, error = error)
    paste0("Tool error: ", conditionMessage(error))
  }
  observe <- function(value) {
    if (isTRUE(span$closed)) {
      return(NULL)
    }
    text <- if (rlang::is_string(value)) {
      value
    } else {
      as.character(jsonlite::toJSON(value, auto_unbox = TRUE))
    }
    lifecycle_end_span(span, payload = list(result = value))
    text
  }
  tryCatch(
    {
      value <- with_dsprrr_context_sync(
        list(lifecycle_call_id = span$call_id),
        do.call(tool, args)
      )
      if (!is.null(async_state) && promises::is.promise(value)) {
        return(promises::then(
          value,
          function(x) tryCatch(observe(x), error = failure),
          failure
        ))
      }
      observe(value)
    },
    interrupt = function(condition) {
      lifecycle_end_span(span, status = "interrupted")
      resignal_condition(condition)
    },
    error = failure
  )
}

#' Reject submit finalization when native function calling is disabled
#' @noRd
assert_react_text_tools_finalization <- function(module) {
  finalization <- validate_react_finalization(
    module$config$.react_finalization %||% "structured"
  )
  if (identical(finalization, "submit")) {
    cli::cli_abort(
      c(
        "ReAct {.code finalization = \"submit\"} requires native function calling",
        "x" = "The active adapter sets {.code use_native_function_calling = FALSE}.",
        "i" = "Use {.code finalization = \"structured\"} or enable native function calling on the adapter."
      ),
      class = "dsprrr_react_finalization_error"
    )
  }
  invisible(finalization)
}

#' Temporarily clear native tools registered on a Chat during text-tool ReAct
#' @noRd
adapter_suspend_native_tools <- function(llm) {
  get_tools <- tryCatch(llm[["get_tools"]], error = function(e) NULL)
  set_tools <- tryCatch(llm[["set_tools"]], error = function(e) NULL)
  if (!is.function(get_tools) || !is.function(set_tools)) {
    return(function() invisible(NULL))
  }
  original_tools <- tryCatch(get_tools(), error = function(e) NULL)
  if (is.null(original_tools) || length(original_tools) == 0L) {
    return(function() invisible(NULL))
  }
  set_tools(list())
  restored <- FALSE
  function() {
    if (!restored) {
      restored <<- TRUE
      tryCatch(set_tools(original_tools), error = function(e) NULL)
    }
    invisible(NULL)
  }
}

react_forward_text_tools <- function(
  module,
  inputs,
  request,
  llm,
  adapter,
  trace = TRUE,
  .history = NULL
) {
  assert_react_text_tools_finalization(module)
  restore_tools <- adapter_suspend_native_tools(llm)
  on.exit(restore_tools(), add = TRUE)
  collector <- dsprrr_context_get("bootstrap_trace_collector")
  system_prompt <- graph_rollout_system_prompt(collector, llm)
  start_time <- Sys.time()
  turns_before <- batch_chat_turns(llm)
  tool_map <- stats::setNames(
    module$tools,
    vapply(module$tools, function(t) t@name, character(1))
  )

  tool_instructions <- paste(
    c(
      request$full_prompt,
      "",
      "Available tools:",
      adapter_format_react_tools(module$tools),
      "",
      "On each step, respond using:",
      "Thought: <your reasoning>",
      "Action: <tool_name or finish>",
      "Action Input: <JSON object of tool arguments, or {}>"
    ),
    collapse = "\n"
  )

  trajectory <- list()
  initial_prompt <- adapter_build_payload(tool_instructions, inputs)
  current_prompt <- initial_prompt
  iterations <- 0L

  for (step in seq_len(module$max_iterations + 1L)) {
    reply <- adapter_chat_text(llm, current_prompt)
    parsed <- adapter_parse_react_action(reply)
    action_name <- trimws(parsed$action %||% "finish")

    if (
      identical(tolower(action_name), "finish") ||
        !nzchar(action_name) ||
        length(tool_map) == 0L
    ) {
      trajectory <- append(
        trajectory,
        list(list(
          iteration = step,
          thought = parsed$thought,
          action = "finish",
          observation = NULL
        ))
      )
      break
    }

    iterations <- iterations + 1L
    if (iterations > module$max_iterations) {
      cli::cli_abort(
        "ReAct exceeded max_iterations ({module$max_iterations})",
        class = "dsprrr_react_iteration_limit"
      )
    }

    observation <- react_execute_text_tool(
      tool_map,
      action_name,
      parsed$action_input,
      iteration = iterations,
      request_index = step
    )

    trajectory <- append(
      trajectory,
      list(list(
        iteration = step,
        thought = parsed$thought,
        action = action_name,
        action_input = parsed$action_input,
        observation = observation
      ))
    )

    current_prompt <- paste0(
      "Observation: ",
      observation,
      "\nContinue with Thought / Action / Action Input (use Action: finish when ready)."
    )
  }

  # Finalize through the active adapter
  final_res <- adapter_call_llm(
    adapter = adapter,
    module = module,
    llm = llm,
    inputs = inputs,
    request = build_prompt_request(
      prompt = "Based on the trajectory above, provide the final structured answer.",
      instructions = module$signature@instructions %||% "",
      inputs = inputs
    ),
    use_template = FALSE,
    output_type = module$signature@output_type,
    .cache = FALSE
  )

  end_time <- Sys.time()
  latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
    1000
  usage <- chat_usage_metadata(llm, turns_before = turns_before)
  model <- tryCatch(llm$get_model(), error = function(e) NA_character_)
  conversation_history <- if (!is.null(.history)) {
    react_history_finish(llm, .history)
  } else {
    NULL
  }

  metadata <- list(
    timestamp = end_time,
    model = model,
    prompt = request$prompt,
    instructions = module$signature@instructions,
    iterations = iterations,
    trajectory = trajectory,
    native_function_calling = FALSE,
    adapter = final_res$adapter,
    adapter_fallback = isTRUE(final_res$fallback),
    input_tokens = usage$input_tokens,
    output_tokens = usage$output_tokens,
    cached_input_tokens = usage$cached_input_tokens,
    total_tokens = usage$total_tokens,
    cost = usage$cost,
    latency_ms = latency_ms
  )
  if (!is.null(.history)) {
    metadata$conversation_history <- conversation_history
  }
  metadata <- trace_context_annotate_metadata(metadata)

  if (trace) {
    trace_entry <- trace_context_annotate_event(list(
      timestamp = end_time,
      inputs = inputs,
      output = final_res$output,
      prompt = request$full_prompt,
      instructions = module$signature@instructions,
      iterations = iterations,
      trajectory = trajectory,
      adapter = final_res$adapter,
      latency_ms = latency_ms,
      tokens = usage,
      cost = usage$cost,
      model = model
    ))
    module$state$traces <- append(module$state$traces, list(trace_entry))
    add_to_global_history(trace_entry, source = "ReactModule")
  }

  if (is.environment(collector)) {
    graph_record_predictor_trace(
      collector,
      module,
      inputs,
      final_res$output,
      system_prompt = system_prompt,
      adapter_exchanges = final_res$exchanges,
      react_prompt = initial_prompt,
      trajectory = if (isTRUE(collector$full_trajectory)) {
        trajectory
      } else {
        react_normalize_trajectory(trajectory)
      }
    )
  }

  tibble::tibble(
    output = list(final_res$output),
    chat = list(llm),
    metadata = list(metadata)
  )
}
