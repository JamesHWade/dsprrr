# Sub-LM query batching and trace/usage accounting helpers for RLMModule

#' Build a sub-LM query prompt with optional multimodal context slices
#' @noRd
rlm_build_query_prompt <- function(query, context_slice) {
  if (is.null(context_slice)) {
    return(query)
  }
  if (is.character(context_slice)) {
    return(paste0(
      "Context:\n",
      context_slice,
      "\n\nQuestion: ",
      query
    ))
  }

  content <- lapply(context_slice, rlm_query_content_to_ellmer)
  c(
    list(ellmer::ContentText("Context:\n")),
    content,
    list(ellmer::ContentText(paste0("\n\nQuestion: ", query)))
  )
}

#' Process a single or batched sub-LM query request from RLM code
#' @noRd
rlm_process_query <- function(
  request,
  call_counter,
  sub_lm,
  max_llm_calls,
  max_output_chars
) {
  call_counter$provider_calls <- call_counter$provider_calls %||% 0L
  call_counter$provider_calls_known <-
    call_counter$provider_calls_known %||% TRUE

  if (isTRUE(request$batch)) {
    return(rlm_process_query_batch(
      request = request,
      call_counter = call_counter,
      sub_lm = sub_lm,
      max_llm_calls = max_llm_calls,
      max_output_chars = max_output_chars
    ))
  }

  if (call_counter$count >= max_llm_calls) {
    error_msg <- paste0(
      "Maximum LLM calls (",
      max_llm_calls,
      ") exceeded"
    )
    cli::cli_warn(error_msg)
    return(list(
      success = FALSE,
      value = NULL,
      formatted_output = paste0("Error: ", error_msg),
      error = error_msg
    ))
  }

  call_counter$count <- call_counter$count + 1L

  query <- request$query
  context_slice <- request$context
  prompt <- rlm_build_query_prompt(query, context_slice)

  query_llm <- clone_rlm_chat(sub_lm)
  turns_before <- batch_chat_turns(query_llm)
  result <- tryCatch(
    {
      response <- rlm_chat_prompt(query_llm, prompt)
      text <- normalize_rlm_sub_lm_text(response)
      list(
        success = TRUE,
        value = text,
        formatted_output = paste0(
          "Query result: ",
          rlm_format_excerpt(text, max_output_chars)
        ),
        error = NULL,
        metadata = chat_usage_metadata(query_llm, turns_before)
      )
    },
    error = function(e) {
      if (inherits(e, "dsprrr_rlm_sub_lm_response_error")) {
        resignal_condition(e)
      }
      if (!is_rlm_provider_error(e)) {
        resignal_condition(e)
      }
      cli::cli_warn(c(
        "Recursive LLM query failed",
        "x" = "Error: {e$message}",
        "i" = "Query: {substr(query, 1, 100)}..."
      ))
      list(
        success = FALSE,
        value = NULL,
        formatted_output = paste0("Query error: ", e$message),
        error = e$message,
        metadata = c(
          canonical_usage_metadata(),
          list(provider_calls = NA_integer_)
        )
      )
    }
  )
  rlm_record_recursive_provider_calls(call_counter, result$metadata)
  call_counter$usage <- append(
    call_counter$usage,
    list(result$metadata %||% canonical_usage_metadata())
  )

  result
}

#' Process batched sub-LM query requests from RLM code
#' @noRd
rlm_process_query_batch <- function(
  request,
  call_counter,
  sub_lm,
  max_llm_calls,
  max_output_chars
) {
  call_counter$provider_calls <- call_counter$provider_calls %||% 0L
  call_counter$provider_calls_known <-
    call_counter$provider_calls_known %||% TRUE

  queries <- request$queries
  slices <- request$slices
  n_queries <- length(queries)

  remaining_calls <- max_llm_calls - call_counter$count
  if (n_queries > remaining_calls) {
    error_msg <- paste0(
      "Batch of ",
      n_queries,
      " queries would exceed limit. ",
      "Remaining calls: ",
      remaining_calls
    )
    cli::cli_warn(error_msg)
    return(list(
      success = FALSE,
      value = NULL,
      formatted_output = paste0("Error: ", error_msg),
      error = error_msg
    ))
  }

  if (n_queries == 0L) {
    return(list(
      success = TRUE,
      value = character(),
      formatted_output = "",
      error = NULL
    ))
  }

  call_counter$count <- call_counter$count + n_queries

  prompts <- lapply(
    seq_len(n_queries),
    function(i) {
      query <- queries[[i]]
      context_slice <- if (!is.null(slices)) slices[[i]] else NULL
      rlm_build_query_prompt(query, context_slice)
    }
  )

  batch_result <- rlm_run_batched_sub_lm_queries(prompts, sub_lm)
  results <- batch_result$results
  errors <- batch_result$errors
  if (isTRUE(batch_result$provider_calls_known)) {
    call_counter$provider_calls <- call_counter$provider_calls +
      batch_result$provider_calls
  } else {
    call_counter$provider_calls_known <- FALSE
  }
  call_counter$usage <- append(
    call_counter$usage,
    batch_result$usage %||%
      rep(
        list(canonical_usage_metadata()),
        n_queries
      )
  )

  if (length(errors) > 0) {
    cli::cli_warn(c(
      "Some batch queries failed",
      "x" = errors
    ))
  }

  formatted_output <- paste(
    vapply(
      seq_len(n_queries),
      function(index) {
        value <- results[[index]] %||% ""
        paste0(
          "Query ",
          index,
          " result: ",
          rlm_format_excerpt(value, max_output_chars)
        )
      },
      character(1)
    ),
    collapse = "\n\n"
  )

  list(
    success = TRUE,
    value = vapply(results, as.character, character(1)),
    formatted_output = rlm_format_excerpt(
      formatted_output,
      max_output_chars
    ),
    error = NULL,
    errors = errors
  )
}

#' Process a single or batched sub-LM query asynchronously
#' @noRd
rlm_process_query_async <- function(
  request,
  call_counter,
  sub_lm,
  max_llm_calls,
  max_output_chars
) {
  call_counter$provider_calls <- call_counter$provider_calls %||% 0L
  call_counter$provider_calls_known <-
    call_counter$provider_calls_known %||% TRUE

  if (isTRUE(request$batch)) {
    return(rlm_process_query_batch_async(
      request = request,
      call_counter = call_counter,
      sub_lm = sub_lm,
      max_llm_calls = max_llm_calls,
      max_output_chars = max_output_chars
    ))
  }

  if (call_counter$count >= max_llm_calls) {
    error_msg <- paste0(
      "Maximum LLM calls (",
      max_llm_calls,
      ") exceeded"
    )
    cli::cli_warn(error_msg)
    return(promises::promise_resolve(list(
      success = FALSE,
      value = NULL,
      formatted_output = paste0("Error: ", error_msg),
      error = error_msg
    )))
  }

  call_counter$count <- call_counter$count + 1L

  query <- request$query
  context_slice <- request$context
  prompt <- rlm_build_query_prompt(query, context_slice)

  query_llm <- clone_rlm_chat(sub_lm)
  turns_before <- batch_chat_turns(query_llm)

  raw_promise <- tryCatch(
    rlm_chat_prompt_async(query_llm, prompt),
    error = function(e) promises::promise_reject(e)
  )

  promises::then(
    raw_promise,
    onFulfilled = function(response) {
      text <- normalize_rlm_sub_lm_text(response)
      result <- list(
        success = TRUE,
        value = text,
        formatted_output = paste0(
          "Query result: ",
          rlm_format_excerpt(text, max_output_chars)
        ),
        error = NULL,
        metadata = chat_usage_metadata(query_llm, turns_before)
      )
      rlm_record_recursive_provider_calls(call_counter, result$metadata)
      call_counter$usage <- append(
        call_counter$usage,
        list(result$metadata %||% canonical_usage_metadata())
      )
      result
    },
    onRejected = function(e) {
      if (inherits(e, "dsprrr_rlm_sub_lm_response_error")) {
        resignal_condition(e)
      }
      if (!is_rlm_provider_error(e)) {
        resignal_condition(e)
      }
      cli::cli_warn(c(
        "Recursive LLM query failed",
        "x" = "Error: {e$message}",
        "i" = "Query: {substr(query, 1, 100)}..."
      ))
      result <- list(
        success = FALSE,
        value = NULL,
        formatted_output = paste0("Query error: ", e$message),
        error = e$message,
        metadata = c(
          canonical_usage_metadata(),
          list(provider_calls = NA_integer_)
        )
      )
      rlm_record_recursive_provider_calls(call_counter, result$metadata)
      call_counter$usage <- append(
        call_counter$usage,
        list(result$metadata %||% canonical_usage_metadata())
      )
      result
    }
  )
}

#' Process batched sub-LM query requests asynchronously
#' @noRd
rlm_process_query_batch_async <- function(
  request,
  call_counter,
  sub_lm,
  max_llm_calls,
  max_output_chars
) {
  call_counter$provider_calls <- call_counter$provider_calls %||% 0L
  call_counter$provider_calls_known <-
    call_counter$provider_calls_known %||% TRUE

  queries <- request$queries
  slices <- request$slices
  n_queries <- length(queries)

  remaining_calls <- max_llm_calls - call_counter$count
  if (n_queries > remaining_calls) {
    error_msg <- paste0(
      "Batch of ",
      n_queries,
      " queries would exceed limit. ",
      "Remaining calls: ",
      remaining_calls
    )
    cli::cli_warn(error_msg)
    return(promises::promise_resolve(list(
      success = FALSE,
      value = NULL,
      formatted_output = paste0("Error: ", error_msg),
      error = error_msg
    )))
  }

  if (n_queries == 0L) {
    return(promises::promise_resolve(list(
      success = TRUE,
      value = character(),
      formatted_output = "",
      error = NULL
    )))
  }

  call_counter$count <- call_counter$count + n_queries
  max_active <- rlm_batch_max_active(n_queries)

  run_one_query <- function(i) {
    query <- queries[[i]]
    context_slice <- if (!is.null(slices)) slices[[i]] else NULL
    prompt <- rlm_build_query_prompt(query, context_slice)
    query_llm <- clone_rlm_chat(sub_lm)
    turns_before <- batch_chat_turns(query_llm)
    raw_p <- tryCatch(
      rlm_chat_prompt_async(query_llm, prompt),
      error = function(e) promises::promise_reject(e)
    )
    promises::then(
      raw_p,
      onFulfilled = function(response) {
        text <- normalize_rlm_sub_lm_text(response)
        list(
          ok = TRUE,
          value = text,
          error = NULL,
          metadata = chat_usage_metadata(query_llm, turns_before)
        )
      },
      onRejected = function(e) {
        if (inherits(e, "dsprrr_rlm_sub_lm_response_error")) {
          resignal_condition(e)
        }
        if (!is_rlm_provider_error(e)) {
          resignal_condition(e)
        }
        list(
          ok = FALSE,
          value = paste0("Error: ", e$message),
          error = paste0("Query ", i, ": ", e$message),
          metadata = c(
            canonical_usage_metadata(),
            list(provider_calls = NA_integer_)
          )
        )
      }
    )
  }

  batch_promise <- promises::promise(function(resolve, reject) {
    items <- vector("list", n_queries)
    state <- new.env(parent = emptyenv())
    state$next_index <- 1L
    state$completed <- 0L
    state$failed <- FALSE

    launch_next <- function() {
      if (isTRUE(state$failed) || state$next_index > n_queries) {
        return(invisible(NULL))
      }
      idx <- state$next_index
      state$next_index <- idx + 1L
      query_p <- tryCatch(
        run_one_query(idx),
        error = function(e) promises::promise_reject(e)
      )
      promises::then(
        query_p,
        onFulfilled = function(item) {
          if (isTRUE(state$failed)) {
            return(invisible(NULL))
          }
          items[[idx]] <<- item
          state$completed <- state$completed + 1L
          if (state$completed == n_queries) {
            resolve(items)
          } else {
            launch_next()
          }
          invisible(NULL)
        },
        onRejected = function(e) {
          if (!isTRUE(state$failed)) {
            state$failed <- TRUE
            reject(e)
          }
          invisible(NULL)
        }
      )
      invisible(NULL)
    }

    for (slot in seq_len(max_active)) {
      launch_next()
    }
  })

  promises::then(
    batch_promise,
    function(items) {
      results <- vapply(
        items,
        function(item) as.character(item$value %||% ""),
        character(1)
      )
      errors <- unlist(
        lapply(items, function(item) item$error),
        use.names = FALSE
      ) %||%
        character()
      for (item in items) {
        rlm_record_recursive_provider_calls(call_counter, item$metadata)
        call_counter$usage <- append(
          call_counter$usage,
          list(item$metadata %||% canonical_usage_metadata())
        )
      }
      if (length(errors) > 0L) {
        cli::cli_warn(c(
          "Some batch queries failed",
          "x" = errors
        ))
      }
      formatted_output <- paste(
        vapply(
          seq_len(n_queries),
          function(index) {
            paste0(
              "Query ",
              index,
              " result: ",
              rlm_format_excerpt(results[[index]], max_output_chars)
            )
          },
          character(1)
        ),
        collapse = "\n\n"
      )
      list(
        success = TRUE,
        value = results,
        formatted_output = rlm_format_excerpt(
          formatted_output,
          max_output_chars
        ),
        error = NULL,
        errors = errors
      )
    }
  )
}

#' Run a batch of sub-LM prompts with bounded parallelism
#' @noRd
rlm_run_batched_sub_lm_queries <- function(prompts, sub_lm) {
  n_queries <- length(prompts)

  if (n_queries <= 1L) {
    return(rlm_run_batched_sub_lm_queries_sequential(prompts, sub_lm))
  }

  has_parallel_chat <- ellmer_function_available("parallel_chat")

  if (!has_parallel_chat) {
    cli::cli_inform(c(
      "i" = "Falling back to sequential batch queries.",
      "i" = "{.fn ellmer::parallel_chat} not available; upgrade ellmer for parallel execution."
    ))
    return(rlm_run_batched_sub_lm_queries_sequential(prompts, sub_lm))
  }

  max_active <- rlm_batch_max_active(n_queries)
  batch_llm <- clone_rlm_chat(sub_lm)
  turns_before <- batch_chat_turns(batch_llm)

  parallel_turns <- tryCatch(
    {
      ellmer::parallel_chat(
        chat = batch_llm,
        prompts = as.list(prompts),
        max_active = max_active,
        on_error = "continue"
      )
    },
    interrupt = function(i) resignal_condition(i),
    error = function(e) {
      e
    }
  )

  if (inherits(parallel_turns, "error")) {
    cli::cli_abort(
      c(
        "Recursive LLM batch transport failed",
        "x" = conditionMessage(parallel_turns)
      ),
      class = "dsprrr_rlm_batch_transport_error",
      parent = parallel_turns
    )
  }

  if (
    is.null(parallel_turns) ||
      !is.list(parallel_turns) ||
      length(parallel_turns) != n_queries
  ) {
    cli::cli_abort(
      "Recursive LLM batch returned an invalid response shape",
      class = "dsprrr_rlm_batch_transport_error"
    )
  }

  results <- vector("list", n_queries)
  errors <- character()
  usage <- vector("list", n_queries)

  for (i in seq_len(n_queries)) {
    parsed <- rlm_extract_parallel_query_result(
      parallel_turns[[i]],
      i,
      turns_before = turns_before
    )
    results[[i]] <- parsed$result
    usage[[i]] <- parsed$metadata
    if (!is.null(parsed$error)) {
      errors <- c(errors, parsed$error)
    }
  }

  provider_calls <- rlm_summarize_provider_calls(usage)
  list(
    results = results,
    errors = errors,
    usage = usage,
    provider_calls = provider_calls,
    provider_calls_known = !is.na(provider_calls)
  )
}

#' Sequential fallback for batched sub-LM queries
#' @noRd
rlm_run_batched_sub_lm_queries_sequential <- function(prompts, sub_lm) {
  n_queries <- length(prompts)
  results <- vector("list", n_queries)
  errors <- character()
  usage <- vector("list", n_queries)

  for (i in seq_len(n_queries)) {
    query_llm <- clone_rlm_chat(sub_lm)
    turns_before <- batch_chat_turns(query_llm)
    query_failed <- FALSE
    results[[i]] <- tryCatch(
      {
        normalize_rlm_sub_lm_text(
          rlm_chat_prompt(query_llm, prompts[[i]])
        )
      },
      error = function(e) {
        if (inherits(e, "dsprrr_rlm_sub_lm_response_error")) {
          resignal_condition(e)
        }
        if (!is_rlm_provider_error(e)) {
          resignal_condition(e)
        }
        query_failed <<- TRUE
        errors <<- c(errors, paste0("Query ", i, ": ", e$message))
        paste0("[ERROR] ", e$message)
      }
    )
    usage[[i]] <- if (query_failed) {
      c(
        canonical_usage_metadata(),
        list(provider_calls = NA_integer_)
      )
    } else {
      chat_usage_metadata(query_llm, turns_before)
    }
  }

  provider_calls <- rlm_summarize_provider_calls(usage)
  list(
    results = results,
    errors = errors,
    usage = usage,
    provider_calls = provider_calls,
    provider_calls_known = !is.na(provider_calls)
  )
}

#' Extract a text result from ellmer::parallel_chat() output
#' @noRd
rlm_extract_parallel_query_result <- function(
  turn_or_error,
  index,
  turns_before = NULL
) {
  if (is.null(turn_or_error)) {
    cli::cli_abort(
      "Recursive LLM batch returned a missing result at position {index}",
      class = "dsprrr_rlm_batch_transport_error"
    )
  }
  if (inherits(turn_or_error, "error")) {
    if (!is_rlm_provider_error(turn_or_error)) {
      cli::cli_abort(
        c(
          "Recursive LLM batch returned an unexpected error at position {index}",
          "x" = conditionMessage(turn_or_error)
        ),
        class = "dsprrr_rlm_batch_transport_error",
        parent = turn_or_error
      )
    }
    msg <- conditionMessage(turn_or_error)
    return(list(
      result = paste0("[ERROR] ", msg),
      error = paste0("Query ", index, ": ", msg),
      metadata = c(
        canonical_usage_metadata(),
        list(provider_calls = NA_integer_)
      )
    ))
  }

  text <- tryCatch(
    {
      turn <- turn_or_error$last_turn()
      if (inherits(turn, "S7_object")) {
        turn@text
      } else if (is.list(turn) && !is.null(turn$text)) {
        turn$text
      } else if (is.character(turn)) {
        turn[[1]]
      } else {
        NULL
      }
    },
    error = function(e) {
      cli::cli_warn(c(
        "Failed to extract text from parallel query result {index}.",
        "x" = "{e$message}"
      ))
      NULL
    }
  )

  list(
    result = normalize_rlm_sub_lm_text(text),
    error = NULL,
    metadata = chat_usage_metadata(turn_or_error, turns_before)
  )
}

#' Determine bounded parallelism for RLM batch calls
#' @noRd
rlm_batch_max_active <- function(n_queries) {
  max_active <- getOption("dsprrr.rlm_batch_max_active", 10L)
  if (
    !is.numeric(max_active) ||
      length(max_active) != 1L ||
      is.na(max_active) ||
      max_active < 1
  ) {
    max_active <- 10L
  }
  as.integer(min(n_queries, floor(max_active)))
}

#' Format RLM inputs for fallback prompt display
#' @noRd
rlm_format_inputs_for_prompt <- function(inputs) {
  parts <- vapply(
    names(inputs),
    function(name) {
      val <- inputs[[name]]
      if (is.character(val) && length(val) == 1) {
        if (nchar(val) > 500) {
          val <- paste0(substr(val, 1, 500), "... [truncated]")
        }
        paste0(name, ": ", val)
      } else {
        paste0(name, ": ", deparse(val, width.cutoff = 500)[1])
      }
    },
    character(1)
  )
  paste(parts, collapse = "\n")
}

#' Summarize context without retaining source values in module state
#' @noRd
rlm_summarize_trace_inputs <- function(inputs) {
  lapply(inputs, function(value) {
    list(
      class = class(value),
      length = length(value),
      bytes = as.numeric(utils::object.size(value)),
      sha256 = digest::digest(value, algo = "sha256")
    )
  })
}

#' Append one RLM trace while keeping module state bounded
#' @noRd
rlm_append_bounded_trace <- function(records, record) {
  limit <- getOption("dsprrr.rlm_trace_limit", 100L)
  if (
    !is.numeric(limit) ||
      length(limit) != 1L ||
      is.na(limit) ||
      !is.finite(limit) ||
      limit < 1L
  ) {
    limit <- 100L
  }
  records <- append(records, list(record))
  if (length(records) > floor(limit)) {
    records <- utils::tail(records, floor(limit))
  }
  records
}

#' Aggregate action, fallback, and recursive usage into the standard contract
#' @noRd
rlm_summarize_action_usage <- function(
  history,
  fallback_metadata = NULL,
  recursive_metadata = list()
) {
  metadata <- lapply(history, function(entry) {
    entry$action_metadata %||% list()
  })
  if (!is.null(fallback_metadata)) {
    metadata <- append(metadata, list(fallback_metadata))
  }
  metadata <- append(metadata, recursive_metadata)
  usage_fields <- c(
    "input_tokens",
    "cached_input_tokens",
    "output_tokens",
    "total_tokens",
    "cost"
  )
  metadata <- lapply(metadata, function(entry) {
    if (identical(entry$cache %||% NULL, "hit")) {
      entry[usage_fields] <- list(0L, 0L, 0L, 0L, 0)
    }
    entry
  })
  sum_field <- function(field, integer = FALSE) {
    values <- vapply(
      metadata,
      function(entry) {
        value <- entry[[field]] %||% NA_real_
        if (!is.numeric(value) || length(value) != 1L) NA_real_ else value
      },
      numeric(1)
    )
    total <- if (length(values) == 0L || anyNA(values)) {
      NA_real_
    } else {
      sum(values, na.rm = TRUE)
    }
    if (integer && !is.na(total)) as.integer(total) else total
  }
  list(
    input_tokens = sum_field("input_tokens", integer = TRUE),
    cached_input_tokens = sum_field("cached_input_tokens", integer = TRUE),
    output_tokens = sum_field("output_tokens", integer = TRUE),
    total_tokens = sum_field("total_tokens", integer = TRUE),
    cost = sum_field("cost")
  )
}

#' Read a verified provider-call count from child metadata
#' @noRd
rlm_metadata_provider_calls <- function(metadata) {
  if (!is.list(metadata)) {
    return(NA_integer_)
  }
  explicit <- metadata$provider_calls
  if (
    is.numeric(explicit) &&
      length(explicit) == 1L &&
      !is.na(explicit) &&
      is.finite(explicit) &&
      explicit >= 0 &&
      explicit == floor(explicit) &&
      explicit <= .Machine$integer.max
  ) {
    return(as.integer(explicit))
  }
  cache <- metadata$cache
  if (
    !is.character(cache) ||
      length(cache) != 1L ||
      is.na(cache)
  ) {
    return(NA_integer_)
  }
  switch(
    cache,
    hit = 0L,
    miss = 1L,
    bypass = 1L,
    NA_integer_
  )
}

#' Attach predictor-aware provider accounting before compacting metadata
#' @noRd
rlm_normalize_predictor_metadata <- function(module, metadata) {
  if (!is.list(metadata)) {
    metadata <- list()
  }
  metadata$provider_calls <- optimizer_metadata_provider_calls(
    module,
    metadata
  )
  metadata
}

#' Sum provider-call counts while preserving unknown and overflow states
#' @noRd
rlm_sum_provider_call_counts <- function(counts) {
  if (length(counts) == 0L) {
    return(0L)
  }
  valid <- is.numeric(counts) &&
    !anyNA(counts) &&
    all(is.finite(counts)) &&
    all(counts >= 0) &&
    all(counts == floor(counts))
  if (!valid) {
    return(NA_integer_)
  }
  total <- sum(as.double(counts))
  if (total > .Machine$integer.max) {
    return(NA_integer_)
  }
  as.integer(total)
}

#' Sum provider-call evidence from a list of metadata records
#' @noRd
rlm_summarize_provider_calls <- function(metadata) {
  counts <- vapply(
    metadata,
    rlm_metadata_provider_calls,
    integer(1)
  )
  rlm_sum_provider_call_counts(counts)
}

#' Add recursive provider calls or mark the aggregate unknown
#' @noRd
rlm_record_recursive_provider_calls <- function(call_counter, metadata) {
  count <- rlm_metadata_provider_calls(metadata)
  total <- rlm_sum_provider_call_counts(c(
    call_counter$provider_calls %||% 0L,
    count
  ))
  if (is.na(total)) {
    call_counter$provider_calls_known <- FALSE
  } else {
    call_counter$provider_calls <- total
  }
  invisible(call_counter)
}

#' Keep usage evidence without retaining repeated model-visible prompts
#' @noRd
rlm_compact_action_metadata <- function(metadata) {
  fields <- c(
    "model",
    "prompt_length",
    "input_tokens",
    "cached_input_tokens",
    "output_tokens",
    "total_tokens",
    "cost",
    "duration_s",
    "latency_ms",
    "cache",
    "provider_calls",
    "reasoning_mode",
    "native_reasoning"
  )
  metadata[intersect(fields, names(metadata))]
}

#' Flatten provider thinking blocks and retain their action positions
#' @noRd
rlm_aggregate_native_reasoning <- function(history) {
  contents <- list()
  action_indices <- integer()
  for (i in seq_along(history)) {
    blocks <- history[[i]]$action_metadata$native_reasoning
    if (!is.list(blocks) || length(blocks) == 0L) {
      next
    }
    blocks <- Filter(
      function(block) inherits(block, "ellmer::ContentThinking"),
      blocks
    )
    if (length(blocks) == 0L) {
      next
    }
    contents <- c(contents, blocks)
    action_indices <- c(action_indices, rep.int(i, length(blocks)))
  }
  list(
    contents = if (length(contents) == 0L) NULL else contents,
    action_indices = if (length(action_indices) == 0L) {
      NULL
    } else {
      action_indices
    }
  )
}

#' Get a model name without making model metadata mandatory for test doubles
#' @noRd
rlm_model_name <- function(llm) {
  get_model <- tryCatch(llm[["get_model"]], error = function(e) NULL)
  if (!is.function(get_model)) {
    return(NA_character_)
  }
  model <- tryCatch(get_model(), error = function(e) NA_character_)
  if (!is.character(model) || length(model) != 1L) NA_character_ else model
}
