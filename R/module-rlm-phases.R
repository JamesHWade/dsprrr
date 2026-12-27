# Prepare inputs and the interpreter, execute the trajectory, and record its result.

rlm_prepare_invocation_phase <- function(
  module,
  batch,
  .llm = NULL,
  .cache = NULL,
  .history = NULL
) {
  validate_cache_arg(.cache)

  supplied_history <- NULL
  prior_context <- ""
  if (!is.null(.history)) {
    supplied_history <- rlm_history_validate(.history)
    if (is.null(module$interpreter_factory) || !is.null(module$runner)) {
      cli::cli_abort(
        c(
          "Explicit RLM history requires an invocation-owned interpreter factory",
          "x" = "This module has a caller-owned runner or no factory.",
          "i" = "Create the module with {.arg interpreter_factory}; each call must start in a fresh interpreter."
        ),
        class = c(
          "dsprrr_rlm_history_factory_error",
          "dsprrr_history_error"
        ),
        call = rlang::caller_env()
      )
    }
    prior_context <- history_render_rlm(supplied_history)
  }

  reasoning_mode <- module_reasoning_mode(module)
  validate_rlm_predictor_children(
    list(
      generate_action = module$generate_action,
      extract = module$extract
    ),
    module$signature@output_type,
    reasoning_mode = reasoning_mode
  )

  inputs <- if (is.data.frame(batch)) {
    if (nrow(batch) != 1L) {
      cli::cli_abort(
        c(
          "RLM forward() accepts exactly one data-frame row",
          "x" = "Received {nrow(batch)} rows.",
          "i" = "Use {.fn run} with an interpreter factory for isolated batch execution."
        ),
        class = "dsprrr_rlm_batch_error",
        call = rlang::caller_env()
      )
    }
    as.list(batch[1, , drop = FALSE])
  } else {
    batch
  }

  expected_inputs <- vapply(
    module$signature@inputs,
    function(input) input$name,
    character(1)
  )
  valid_empty_inputs <- is.list(inputs) &&
    length(inputs) == 0L &&
    length(expected_inputs) == 0L
  if (
    !is.list(inputs) ||
      (!valid_empty_inputs && is.null(names(inputs))) ||
      anyNA(names(inputs)) ||
      !all(nzchar(names(inputs))) ||
      anyDuplicated(names(inputs))
  ) {
    cli::cli_abort(
      "RLM inputs must be supplied as a named list or data frame",
      class = "dsprrr_rlm_input_error",
      call = rlang::caller_env()
    )
  }
  required_inputs <- vapply(
    module$signature@inputs,
    function(input) {
      tryCatch(isTRUE(input$type@required), error = function(e) TRUE)
    },
    logical(1)
  )
  missing_inputs <- setdiff(
    expected_inputs[required_inputs],
    names(inputs)
  )
  unexpected_inputs <- setdiff(names(inputs), expected_inputs)
  if (length(missing_inputs) > 0L || length(unexpected_inputs) > 0L) {
    cli::cli_abort(
      c(
        "RLM inputs must match declared signature fields",
        if (length(missing_inputs) > 0L) {
          c("x" = "Missing: {.field {missing_inputs}}")
        },
        if (length(unexpected_inputs) > 0L) {
          c("x" = "Unexpected: {.field {unexpected_inputs}}")
        }
      ),
      class = "dsprrr_rlm_input_error",
      call = rlang::caller_env()
    )
  }

  base_llm <- resolve_module_llm(module, .llm = .llm)
  list(
    inputs = inputs,
    supplied_history = supplied_history,
    prior_context = prior_context,
    reasoning_mode = reasoning_mode,
    cache = .cache,
    base_llm = base_llm,
    llm = clone_rlm_chat(base_llm),
    sub_lm = module$sub_lm %||% base_llm
  )
}

rlm_prepare_runner <- function(runner, lease, inputs) {
  if (!isTRUE(lease$policy$persistent)) {
    cli::cli_abort(
      c(
        "RLM requires a persistent interpreter",
        "x" = "The selected runner starts a fresh execution state for each turn.",
        "i" = "Use {.code r_code_runner(persistent = TRUE)} for trusted inputs or {.fn mcp_repl_runner} for managed execution."
      ),
      class = "dsprrr_rlm_persistent_runner_error",
      call = rlang::caller_env()
    )
  }

  call_counter <- new.env(parent = rlang::caller_env())
  call_counter$count <- 0L
  call_counter$provider_calls <- 0L
  call_counter$provider_calls_known <- TRUE
  call_counter$usage <- list()

  prepare_context <- tryCatch(
    runner[["prepare_context"]],
    error = function(e) NULL
  )
  context_prepared <- FALSE
  if (isTRUE(lease$policy$persistent) && is.function(prepare_context)) {
    prepare_context(inputs)
    context_prepared <- TRUE
  }

  list(call_counter = call_counter, context_prepared = context_prepared)
}

rlm_execute_invocation_phase <- function(
  module,
  prepared,
  runner,
  lease,
  operations,
  session,
  session_state_id,
  start_time,
  trace
) {
  context_desc <- operations$describe_context(prepared$inputs)
  task_text <- if (!is.null(prepared$supplied_history)) {
    history_rlm_task_text(
      module$signature@instructions,
      context_desc
    )
  } else {
    NULL
  }
  system_prompt <- operations$build_system_prompt(
    context_desc,
    has_sub_lm = module$max_llm_calls > 0L,
    prior_context = prepared$prior_context
  )

  history <- list()
  final_answer <- NULL
  fallback_metadata <- NULL
  result_chat <- prepared$llm

  for (iter in seq_len(module$max_iterations)) {
    if (module$verbose) {
      cli::cli_alert_info("RLM Iteration {iter}/{module$max_iterations}")
    }

    prompt <- operations$build_iteration_prompt(system_prompt, history, iter)
    response <- operations$get_code_response(
      prepared$base_llm,
      prompt,
      trace = trace,
      .cache = prepared$cache
    )
    result_chat <- response$chat

    if (module$verbose) {
      cli::cli_alert(
        "Code generated: {substr(response$code, 1, 100)}..."
      )
    }

    exec_result <- operations$execute_with_rlm_tools(
      response$code,
      prepared$inputs,
      session$call_counter,
      runner,
      lease$policy,
      sub_lm = prepared$sub_lm,
      context_prepared = session$context_prepared,
      session_state_id = session_state_id
    )

    action_history <- list(iteration = iter)
    if (identical(prepared$reasoning_mode, "rationale")) {
      action_history$reasoning <- response$reasoning
    } else if (identical(prepared$reasoning_mode, "plan")) {
      action_history$plan <- response$plan
    }
    action_history$code <- response$code
    action_history$output <- exec_result$formatted_output
    action_history$success <- exec_result$success
    action_history$is_final <- exec_result$is_final
    action_history$action_metadata <- operations$compact_action_metadata(
      response$metadata
    )
    action_history$execution_metadata <- list(
      duration_ms = exec_result$raw_result$duration_ms %||% NA_real_,
      error_type = exec_result$raw_result$error_type %||% NULL
    )
    history[[iter]] <- action_history

    if (isTRUE(exec_result$success) && isTRUE(exec_result$is_final)) {
      final_answer <- exec_result$final_value
      if (module$verbose) {
        cli::cli_alert_success("SUBMIT called with answer")
      }
      break
    }

    if (!exec_result$success) {
      if (module$verbose) {
        cli::cli_alert_warning(
          "Iteration {iter}: Code execution failed - {exec_result$error}"
        )
      }
      next
    }

    if (module$verbose) {
      cli::cli_alert(
        "Output: {substr(exec_result$formatted_output, 1, 200)}..."
      )
    }
  }

  final_source <- "submit"
  if (is.null(final_answer)) {
    final_source <- "fallback"
    cli::cli_warn(
      c(
        "RLM reached max_iterations ({module$max_iterations}) without SUBMIT()",
        "i" = "Using fallback extraction from trajectory",
        "i" = "Consider increasing max_iterations or simplifying the query"
      ),
      call = rlang::caller_env()
    )
    fallback_result <- operations$extract_fallback(
      prepared$inputs,
      history,
      prepared$base_llm,
      trace = trace,
      .cache = prepared$cache,
      prior_context = prepared$prior_context,
      context_desc = if (!is.null(prepared$supplied_history)) {
        context_desc
      } else {
        NULL
      }
    )
    final_answer <- fallback_result$value
    fallback_metadata <- fallback_result$metadata
    result_chat <- fallback_result$chat
  }

  list(
    start_time = start_time,
    history = history,
    final_answer = final_answer,
    final_source = final_source,
    fallback_metadata = fallback_metadata,
    result_chat = result_chat,
    call_counter = session$call_counter,
    task_text = task_text,
    lease = lease
  )
}

rlm_finalize_invocation_phase <- function(
  module,
  prepared,
  execution,
  operations,
  trace,
  backend = NULL,
  trace_fields = NULL
) {
  output <- operations$build_output(
    execution$final_answer,
    source = execution$final_source
  )
  next_history <- if (is.null(prepared$supplied_history)) {
    NULL
  } else {
    portable_trajectory <- lapply(execution$history, function(step) {
      list(
        iteration = as.integer(step$iteration),
        code = step$code,
        output = step$output,
        success = isTRUE(step$success),
        is_final = isTRUE(step$is_final)
      )
    })
    history_append_rlm(
      prepared$supplied_history,
      task_text = execution$task_text,
      trajectory = portable_trajectory,
      output = output,
      output_source = execution$final_source
    )
  }

  call_counter <- execution$call_counter
  usage <- operations$summarize_action_usage(
    execution$history,
    fallback_metadata = execution$fallback_metadata,
    recursive_metadata = call_counter$usage
  )
  action_calls <- length(execution$history)
  extraction_calls <- as.integer(identical(execution$final_source, "fallback"))
  action_provider_calls <- operations$summarize_provider_calls(
    lapply(execution$history, function(entry) entry$action_metadata %||% list())
  )
  extraction_provider_calls <- if (extraction_calls == 1L) {
    operations$metadata_provider_calls(execution$fallback_metadata)
  } else {
    0L
  }
  recursive_provider_calls <- if (isTRUE(call_counter$provider_calls_known)) {
    as.integer(call_counter$provider_calls)
  } else {
    NA_integer_
  }
  provider_calls <- operations$sum_provider_call_counts(c(
    action_provider_calls,
    recursive_provider_calls,
    extraction_provider_calls
  ))

  if (trace) {
    module$state$trace_sequence <- module$state$trace_sequence + 1
    input_summary <- operations$summarize_trace_inputs(prepared$inputs)
    module$state$repl_history <- operations$append_bounded_trace(
      module$state$repl_history,
      list(
        timestamp = execution$start_time,
        inputs = input_summary,
        history = execution$history,
        final_answer = output,
        iterations_used = length(execution$history),
        llm_calls_used = call_counter$count
      )
    )
    trace_entry <- list(
      timestamp = execution$start_time,
      inputs = input_summary,
      output = output,
      history = execution$history,
      latency_ms = as.numeric(difftime(
        Sys.time(),
        execution$start_time,
        units = "secs"
      )) *
        1000,
      tokens = usage,
      input_tokens = usage$input_tokens,
      cached_input_tokens = usage$cached_input_tokens,
      output_tokens = usage$output_tokens,
      total_tokens = usage$total_tokens,
      cost = usage$cost,
      provider_calls = provider_calls,
      action_calls = action_calls,
      action_provider_calls = action_provider_calls,
      recursive_calls = call_counter$count,
      recursive_provider_calls = recursive_provider_calls,
      extraction_calls = extraction_calls,
      extraction_provider_calls = extraction_provider_calls,
      model = operations$rlm_model_name(prepared$base_llm),
      output_source = execution$final_source
    )
    if (!is.null(backend)) {
      trace_entry$backend <- backend
    }
    if (!is.null(trace_fields)) {
      trace_entry$trace_context <- trace_fields$trace_context
      trace_entry$program_artifact_id <- trace_fields$program_artifact_id
    }
    module$state$traces <- operations$append_bounded_trace(
      module$state$traces,
      trace_entry
    )
    add_to_global_history(trace_entry, source = "RLMModule")
  }

  duration_ms <- as.numeric(difftime(
    Sys.time(),
    execution$start_time,
    units = "secs"
  )) *
    1000

  metadata <- list(
    model = "rlm",
    iterations = length(execution$history),
    max_iterations = module$max_iterations,
    llm_calls = call_counter$count,
    max_llm_calls = module$max_llm_calls,
    output_source = execution$final_source,
    duration_ms = round(duration_ms, 2),
    repl_history = execution$history,
    input_tokens = usage$input_tokens,
    cached_input_tokens = usage$cached_input_tokens,
    output_tokens = usage$output_tokens,
    total_tokens = usage$total_tokens,
    cost = usage$cost,
    provider_calls = provider_calls,
    action_calls = action_calls,
    action_provider_calls = action_provider_calls,
    recursive_calls = call_counter$count,
    recursive_provider_calls = recursive_provider_calls,
    extraction_calls = extraction_calls,
    extraction_provider_calls = extraction_provider_calls,
    runner_policy = execution$lease$policy_summary,
    runner_lifecycle = if (execution$lease$owned) {
      "invocation-owned"
    } else {
      "caller-owned"
    }
  )
  if (!is.null(next_history)) {
    metadata$conversation_history <- next_history
  }
  if (!identical(prepared$reasoning_mode, "rationale")) {
    metadata$reasoning_mode <- prepared$reasoning_mode
  }
  if (identical(prepared$reasoning_mode, "native")) {
    native_reasoning <- operations$aggregate_native_reasoning(execution$history)
    metadata["native_reasoning"] <- list(native_reasoning$contents)
    metadata["native_reasoning_action_indices"] <- list(
      native_reasoning$action_indices
    )
  }
  if (!is.null(backend)) {
    metadata$backend <- backend
  }
  if (!is.null(trace_fields)) {
    metadata$trace_context <- trace_fields$trace_context
    metadata$program_artifact_id <- trace_fields$program_artifact_id
  }

  tibble::tibble(
    output = list(output),
    chat = list(execution$result_chat),
    metadata = list(metadata)
  )
}

rlm_predictor_forward_async <- function(
  predictor,
  inputs,
  llm,
  .cache = NULL
) {
  normalize_child_result <- function(res) {
    if (
      is.data.frame(res) && all(c("output", "chat", "metadata") %in% names(res))
    ) {
      list(
        output = res$output[[1L]],
        chat = res$chat[[1L]],
        metadata = res$metadata[[1L]] %||% list()
      )
    } else if (is.list(res) && "output" %in% names(res)) {
      list(
        output = res$output,
        chat = res$chat %||% llm,
        metadata = res$metadata %||% list()
      )
    } else {
      list(output = res, chat = llm, metadata = list())
    }
  }

  # Preserve custom predictor dispatch (e.g. module_fn() or custom Module subclasses)
  child_forward_async <- tryCatch(
    predictor$forward_async,
    error = function(e) NULL
  )
  if (is.function(child_forward_async)) {
    child_promise <- tryCatch(
      {
        res <- child_forward_async(
          inputs,
          .llm = llm,
          trace = FALSE,
          .cache = .cache
        )
        if (inherits(res, "promise")) res else promises::promise_resolve(res)
      },
      error = function(e) promises::promise_reject(e)
    )
    return(promises::then(child_promise, normalize_child_result))
  }

  if (!inherits(predictor, "PredictModule")) {
    return(tryCatch(
      {
        res <- predictor$forward(
          inputs,
          .llm = llm,
          trace = FALSE,
          .cache = .cache
        )
        promises::promise_resolve(normalize_child_result(res))
      },
      error = function(e) promises::promise_reject(e)
    ))
  }

  llm <- resolve_module_llm(predictor, .llm = llm)
  request <- build_module_request(predictor, inputs)
  llm <- prepare_chat_for_request(llm, request)
  decisions <- module_decisions(predictor)
  type <- decision_request_type(predictor$signature@output_type, decisions)
  turns_before <- batch_chat_turns(llm)
  started_at <- Sys.time()
  reasoning_mode <- module_reasoning_mode(predictor)
  active_adapter <- resolve_module_adapter(predictor)

  lookup <- list(status = "bypass")
  call_promise <- if (!is.null(active_adapter)) {
    promises::then(
      adapter_call_llm_async(
        adapter = active_adapter,
        module = predictor,
        llm = llm,
        inputs = inputs,
        request = request,
        output_type = type,
        .cache = .cache
      ),
      function(adapter_res) {
        if (!is.null(adapter_res$lookup)) {
          lookup <<- adapter_res$lookup
        }
        adapter_res$output
      }
    )
  } else {
    lookup <- cache_structured_lookup(
      llm,
      request$payload,
      type,
      .cache = .cache,
      async = TRUE
    )
    if (identical(lookup$status, "hit")) {
      promises::promise_resolve(lookup$result)
    } else {
      args <- c(prompt_parts(request$payload), list(type = type))
      run_context <- chat_run_context(llm, "chat_structured_async")
      if (!is.null(run_context)) {
        args$run_context <- run_context
      }
      res <- do.call(llm$chat_structured_async, args)
      if (inherits(res, "promise")) res else promises::promise_resolve(res)
    }
  }

  promises::then(
    call_promise,
    function(output) {
      if (identical(lookup$status, "miss") && !is.null(lookup$key)) {
        cache_structured_store(
          lookup = lookup,
          llm = llm,
          result = output
        )
      }
      decoded <- decision_decode_response(output, decisions)
      output <- decoded$output
      ended_at <- Sys.time()
      usage <- if (identical(lookup$status, "hit")) {
        list(provider_calls = 0L)
      } else {
        chat_usage_metadata(llm, turns_before = turns_before)
      }
      metadata <- canonical_run_metadata(
        request = request,
        started_at = started_at,
        ended_at = ended_at,
        usage = usage,
        model = tryCatch(llm$get_model(), error = function(e) NA_character_),
        backend = "async",
        cache = lookup$status
      )
      if (!is.null(decoded$decisions)) {
        metadata$decisions <- decoded$decisions
      }
      metadata$provider_calls <- usage$provider_calls
      metadata$usage$provider_calls <- usage$provider_calls
      if (!is.null(reasoning_mode) && !identical(reasoning_mode, "rationale")) {
        metadata$reasoning_mode <- reasoning_mode
      }
      if (identical(reasoning_mode, "native")) {
        metadata$native_reasoning <- native_reasoning_from_turns(
          verified_chat_turn_delta(llm, turns_before)
        )
      }
      list(
        output = output,
        chat = llm,
        metadata = metadata
      )
    }
  )
}

rlm_execute_invocation_phase_async <- function(
  module,
  prepared,
  runner,
  lease,
  operations,
  session,
  session_state_id,
  start_time,
  trace
) {
  context_desc <- operations$describe_context(prepared$inputs)
  task_text <- if (!is.null(prepared$supplied_history)) {
    history_rlm_task_text(
      module$signature@instructions,
      context_desc
    )
  } else {
    NULL
  }
  system_prompt <- operations$build_system_prompt(
    context_desc,
    has_sub_lm = module$max_llm_calls > 0L,
    prior_context = prepared$prior_context
  )

  loop_state <- new.env(parent = emptyenv())
  loop_state$history <- list()
  loop_state$final_answer <- NULL
  loop_state$fallback_metadata <- NULL
  loop_state$result_chat <- prepared$llm

  run_fallback <- function() {
    cli::cli_warn(
      c(
        "RLM reached max_iterations ({module$max_iterations}) without SUBMIT()",
        "i" = "Using fallback extraction from trajectory",
        "i" = "Consider increasing max_iterations or simplifying the query"
      )
    )
    promises::then(
      operations$extract_fallback_async(
        prepared$inputs,
        loop_state$history,
        prepared$base_llm,
        trace = trace,
        .cache = prepared$cache,
        prior_context = prepared$prior_context,
        context_desc = if (!is.null(prepared$supplied_history)) {
          context_desc
        } else {
          NULL
        }
      ),
      function(fallback_result) {
        list(
          start_time = start_time,
          history = loop_state$history,
          final_answer = fallback_result$value,
          final_source = "fallback",
          fallback_metadata = fallback_result$metadata,
          result_chat = fallback_result$chat,
          call_counter = session$call_counter,
          task_text = task_text,
          lease = lease
        )
      }
    )
  }

  run_iter <- function(iter) {
    if (module$verbose) {
      cli::cli_alert_info("RLM Iteration {iter}/{module$max_iterations}")
    }
    prompt <- operations$build_iteration_prompt(
      system_prompt,
      loop_state$history,
      iter
    )
    promises::then(
      operations$get_code_response_async(
        prepared$base_llm,
        prompt,
        trace = trace,
        .cache = prepared$cache
      ),
      function(response) {
        loop_state$result_chat <- response$chat
        if (module$verbose) {
          cli::cli_alert(
            "Code generated: {substr(response$code, 1, 100)}..."
          )
        }
        exec_promise <- if (
          is.function(operations$execute_with_rlm_tools_async)
        ) {
          operations$execute_with_rlm_tools_async(
            response$code,
            prepared$inputs,
            session$call_counter,
            runner,
            lease$policy,
            sub_lm = prepared$sub_lm,
            context_prepared = session$context_prepared,
            session_state_id = session_state_id
          )
        } else {
          promises::promise_resolve(operations$execute_with_rlm_tools(
            response$code,
            prepared$inputs,
            session$call_counter,
            runner,
            lease$policy,
            sub_lm = prepared$sub_lm,
            context_prepared = session$context_prepared,
            session_state_id = session_state_id
          ))
        }
        promises::then(
          exec_promise,
          function(exec_result) {
            action_history <- list(iteration = iter)
            if (identical(prepared$reasoning_mode, "rationale")) {
              action_history$reasoning <- response$reasoning
            } else if (identical(prepared$reasoning_mode, "plan")) {
              action_history$plan <- response$plan
            }
            action_history$code <- response$code
            action_history$output <- exec_result$formatted_output
            action_history$success <- exec_result$success
            action_history$is_final <- exec_result$is_final
            action_history$action_metadata <- operations$compact_action_metadata(
              response$metadata
            )
            action_history$execution_metadata <- list(
              duration_ms = exec_result$raw_result$duration_ms %||% NA_real_,
              error_type = exec_result$raw_result$error_type %||% NULL
            )
            loop_state$history[[iter]] <- action_history

            if (isTRUE(exec_result$success) && isTRUE(exec_result$is_final)) {
              if (module$verbose) {
                cli::cli_alert_success("SUBMIT called with answer")
              }
              return(list(
                start_time = start_time,
                history = loop_state$history,
                final_answer = exec_result$final_value,
                final_source = "submit",
                fallback_metadata = NULL,
                result_chat = loop_state$result_chat,
                call_counter = session$call_counter,
                task_text = task_text,
                lease = lease
              ))
            }

            if (!exec_result$success && module$verbose) {
              cli::cli_alert_warning(
                "Iteration {iter}: Code execution failed - {exec_result$error}"
              )
            } else if (module$verbose) {
              cli::cli_alert(
                "Output: {substr(exec_result$formatted_output, 1, 200)}..."
              )
            }

            if (iter < module$max_iterations) {
              return(run_iter(iter + 1L))
            }
            run_fallback()
          }
        )
      }
    )
  }

  run_iter(1L)
}

rlm_run_async <- function(
  module,
  inputs,
  llm = NULL,
  return_format = c("simple", "structured"),
  trace_fields = NULL,
  cache = NULL,
  history = NULL
) {
  return_format <- match.arg(return_format)
  rlang::check_installed("promises", reason = "for asynchronous execution")

  invocation_context <- capture_async_execution_context(
    trace_fields,
    module = module
  )
  module_span <- with_dsprrr_context_sync(
    invocation_context,
    lifecycle_start_span(
      component_kind = "module",
      component_name = class(module)[1L],
      attributes = list(
        module_class = class(module)[1L],
        return_format = return_format,
        backend = "async"
      ),
      payload = list(inputs = inputs),
      module = module,
      parent_id = invocation_context$lifecycle_call_id %||% NA_character_,
      listeners = invocation_context$lifecycle_listeners %||% list()
    )
  )
  invocation_context$lifecycle_call_id <- module_span$call_id
  if (length(module_span$listeners) > 0L) {
    invocation_context$lifecycle_listeners <- module_span$listeners
  }

  forward_promise <- tryCatch(
    with_dsprrr_context(
      invocation_context,
      module$forward_async(
        inputs,
        .llm = llm,
        trace = TRUE,
        .cache = cache,
        .history = history,
        .trace_fields = trace_fields
      )
    ),
    error = function(error) {
      with_dsprrr_context_sync(
        invocation_context,
        lifecycle_error_span(module_span, error = error)
      )
      resignal_condition(error)
    }
  )

  result_promise <- promises::then(
    forward_promise,
    onFulfilled = function(forward_tbl) {
      output <- forward_tbl$output[[1L]]
      result_chat <- forward_tbl$chat[[1L]]
      metadata <- forward_tbl$metadata[[1L]] %||% list()
      metadata$backend <- "async"
      if (!is.null(trace_fields)) {
        metadata$trace_context <- trace_fields$trace_context
        metadata$program_artifact_id <- trace_fields$program_artifact_id
      }
      with_dsprrr_context_sync(
        invocation_context,
        lifecycle_end_span(
          module_span,
          usage = lifecycle_build_usage(
            metadata = metadata,
            chat = result_chat
          ),
          payload = list(output = output)
        )
      )
      if (identical(return_format, "simple")) {
        output
      } else {
        structure(
          list(output = output, chat = result_chat, metadata = metadata),
          class = "dsprrr_result"
        )
      }
    },
    onRejected = function(error) {
      with_dsprrr_context_sync(
        invocation_context,
        lifecycle_error_span(module_span, error = error)
      )
      resignal_condition(error)
    }
  )
  if (!is.null(trace_fields)) {
    attr(result_promise, "dsprrr_trace_context") <- trace_fields
  }
  result_promise
}

rlm_format_excerpt <- function(text, max_chars) {
  if (is.null(text) || length(text) == 0L) {
    return("")
  }
  text <- paste(as.character(text), collapse = "\n")
  total <- nchar(text, type = "chars")
  if (total <= max_chars) {
    return(text)
  }
  marker <- paste0("\n... [", total, " total characters] ...\n")
  if (nchar(marker) + 2L > max_chars) {
    return(substr(text, 1L, max_chars))
  }
  omitted <- total
  for (iteration in seq_len(10L)) {
    marker <- paste0(
      "\n... [",
      omitted,
      " characters omitted; total ",
      total,
      "] ...\n"
    )
    if (nchar(marker) + 2L > max_chars) {
      return(substr(text, 1L, max_chars))
    }
    visible <- max_chars - nchar(marker)
    head_chars <- ceiling(visible / 2)
    tail_chars <- floor(visible / 2)
    next_omitted <- total - head_chars - tail_chars
    if (identical(next_omitted, omitted)) {
      break
    }
    omitted <- next_omitted
  }
  paste0(
    substr(text, 1L, head_chars),
    marker,
    substr(text, total - tail_chars + 1L, total)
  )
}

rlm_format_execution_output <- function(result, max_output_chars) {
  parts <- character()

  # Safely check stdout (may be NULL or missing)
  stdout_val <- result$stdout
  if (
    !is.null(stdout_val) &&
      is.character(stdout_val) &&
      nchar(stdout_val) > 0
  ) {
    parts <- c(parts, paste0("stdout:\n", stdout_val))
  }

  # Safely check messages (may be NULL or missing)
  messages_val <- result$messages
  if (
    !is.null(messages_val) &&
      is.character(messages_val) &&
      nchar(messages_val) > 0
  ) {
    parts <- c(parts, paste0("messages:\n", messages_val))
  }

  # Safely check warnings (may be NULL or missing)
  warnings_val <- result$warnings
  if (
    !is.null(warnings_val) &&
      is.character(warnings_val) &&
      nchar(warnings_val) > 0
  ) {
    parts <- c(parts, paste0("warnings:\n", warnings_val))
  }

  if (!is.null(result$result)) {
    result_str <- tryCatch(
      {
        if (is.data.frame(result$result)) {
          rows <- nrow(result$result)
          shown <- if (rows <= 20L) {
            result$result
          } else {
            rbind(
              utils::head(result$result, 10L),
              utils::tail(result$result, 10L)
            )
          }
          rendered <- paste(
            utils::capture.output(print(shown)),
            collapse = "\n"
          )
          if (rows > 20L) {
            paste0(
              rendered,
              "\n... [",
              rows - 20L,
              " data-frame rows omitted; ",
              rows,
              " total]"
            )
          } else {
            rendered
          }
        } else if (is.atomic(result$result) && length(result$result) <= 10) {
          paste(result$result, collapse = ", ")
        } else {
          paste(
            utils::capture.output(utils::str(result$result)),
            collapse = "\n"
          )
        }
      },
      error = function(e) deparse(result$result)[1]
    )
    parts <- c(parts, paste0("result:\n", result_str))
  }

  if (length(parts) == 0) {
    return("[No output]")
  }

  rlm_format_excerpt(paste(parts, collapse = "\n\n"), max_output_chars)
}

# Decode and validate a runner response before either driver dispatches
# another host effect. Only requests advance the replay ledger.
rlm_replay_step <- function(
  replay,
  result,
  normalize,
  max_output_chars,
  tool_names
) {
  control_replay <- replay$context[[rlm_control_replay_field()]]
  control_value <- NULL
  for (candidate in list(
    result$result,
    result$stdout,
    result$stderr,
    result$error
  )) {
    if (!isTRUE(result$success) && !is.character(candidate)) {
      next
    }
    decoded <- tryCatch(
      decode_rlm_control(
        candidate,
        replay$nonce,
        max_bytes = replay$max_bytes
      ),
      dsprrr_rlm_control_frame_size_error = identity
    )
    if (inherits(decoded, "dsprrr_rlm_control_frame_size_error")) {
      return(list(output = rlm_replay_error(result, decoded)))
    }
    if (!is.null(decoded)) {
      control_value <- decoded
      break
    }
  }
  if (
    !is_rlm_host_tool_request(control_value) &&
      !is_rlm_query_request(control_value)
  ) {
    if (is_rlm_final(control_value)) {
      control_index <- attr(
        control_value,
        "rlm_control_index",
        exact = TRUE
      )
      if (!identical(control_index, length(control_replay) + 1L)) {
        cli::cli_abort(
          "RLM final control diverged from the recorded replay sequence",
          class = "dsprrr_rlm_control_error"
        )
      }
    }
    return(list(
      output = rlm_replay_output(
        result,
        control_value,
        normalize,
        max_output_chars
      )
    ))
  }

  if (!identical(control_value$index, length(control_replay) + 1L)) {
    cli::cli_abort(
      "RLM controls were returned out of replay order",
      class = "dsprrr_rlm_control_error"
    )
  }

  if (is_rlm_host_tool_request(control_value)) {
    tool_calls <- sum(vapply(
      control_replay,
      function(record) identical(record$kind, "host_tool"),
      logical(1)
    ))
    if (tool_calls >= 1000L) {
      cli::cli_abort(
        "RLM exceeded the per-iteration host-tool bridge limit",
        class = "dsprrr_rlm_host_tool_limit_error"
      )
    }
    if (!control_value$name %in% tool_names) {
      cli::cli_abort(
        "RLM requested unknown host tool {.val {control_value$name}}",
        class = "dsprrr_rlm_host_tool_protocol_error"
      )
    }
  }
  list(request = control_value)
}

rlm_record_replay <- function(replay, request, outcome) {
  field <- rlm_control_replay_field()
  index <- length(replay$context[[field]]) + 1L
  replay$context[[field]][[index]] <- list(
    kind = if (is_rlm_query_request(request)) "query" else "host_tool",
    request = unclass(request),
    success = outcome$success,
    value = outcome$value,
    error = outcome$error
  )
  invisible(NULL)
}
