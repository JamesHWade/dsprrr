#' Prompt visibility and inspection
#'
#' The user-facing functions are [get_last_prompt()], [inspect_history()] and
#' [clear_prompt_history()].
#'
#' @name prompt-visibility
#' @noRd
NULL

# Initialize global prompt history in .dsprrr_env (done in chat-default.R)
# .dsprrr_env$prompt_history <- list()
# .dsprrr_env$prompt_history_max <- 100

#' Show the most recent prompt and response
#'
#' @description
#' `get_last_prompt()` returns the most recent model call in the prompt
#' history: the prompt that was sent, the response, and the model, tokens,
#' cost and duration. Printing it shows a "Prompt Inspection" block with
#' Prompt, Response and Metadata sections (long prompts and responses are cut
#' at 500 characters). Use it to see exactly what a module sent.
#'
#' @return A list of class `dsprrr_prompt_inspection` with `prompt` (the full
#'   prompt, including the instructions), `response`, `model`, `tokens_in`,
#'   `tokens_out`, `cost` (in US dollars, when known), `duration_s`,
#'   `timestamp`, `source` (the module class that made the call),
#'   `program_artifact_id` and `trace_context`. If no call has been recorded,
#'   `NULL`, invisibly, with a message.
#'
#' @export
#' @family inspection
#' @examples
#' # Returns NULL until a module has called a model
#' get_last_prompt()
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   qa <- module(signature("question -> answer"))
#'   run(
#'     qa,
#'     question = "What is 2 + 2?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   get_last_prompt()
#'   get_last_prompt()$prompt
#' }
#' }
get_last_prompt <- function() {
  store <- active_prompt_history_store()
  history <- store$prompt_history
  if (is.null(history) || length(history) == 0) {
    cli::cli_inform("No LLM calls recorded yet")
    return(invisible(NULL))
  }

  # Get the most recent entry
  entry <- history[[length(history)]]
  create_prompt_inspection(entry)
}

#' List recent model calls
#'
#' @description
#' `inspect_history()` returns the most recent model calls of the session as
#' a tibble, across all modules, like DSPy's `dspy.inspect_history()`. It can
#' also write them to a plain-text transcript.
#'
#' @details
#' The history is kept in memory for the session and holds the most recent
#' 100 calls by default (`options(dsprrr.prompt_history_max = )`). Prediction
#' modules ([module()], [chain_of_thought()]) and [rag_module()], [react()],
#' [rlm_module()] and [flex()] modules (including via [run_async()]) add their
#' calls to it, as do [program_of_thought()] and [code_act()] modules when run
#' with [run()] (one entry per run). Calls made inside wrappers and pipelines,
#' and by [run_stream()], are not recorded. [clear_prompt_history()] empties it.
#'
#' @param n Number of recent calls to return.
#' @param include_prompts If `TRUE` (the default), include the full prompt
#'   text.
#' @param include_responses If `TRUE` (the default), include the full
#'   response text.
#' @param file A file path or writable connection. If given, the selected
#'   calls are also written there as a plain-text transcript.
#'
#' @return A tibble with one row per call and columns `timestamp`, `source`
#'   (the module class that made the call), `model`, `tokens_in`,
#'   `tokens_out`, `cost` (in US dollars, when known), `duration_s`,
#'   `program_artifact_id`, `trace_context`, and `prompt` and `response`
#'   when requested. With no recorded calls, an empty tibble and a message.
#'
#' @export
#' @family inspection
#' @examples
#' # Empty until a module has called a model
#' inspect_history(n = 5)
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   qa <- module(signature("question -> answer"))
#'   run(
#'     qa,
#'     question = "What is 2 + 2?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'
#'   history <- inspect_history(n = 20)
#'   sum(history$cost, na.rm = TRUE)
#'
#'   # A plain-text transcript for sharing
#'   transcript <- tempfile(fileext = ".txt")
#'   inspect_history(n = 20, file = transcript)
#'   unlink(transcript)
#' }
#' }
inspect_history <- function(
  n = 10,
  include_prompts = TRUE,
  include_responses = TRUE,
  file = NULL
) {
  store <- active_prompt_history_store()
  history <- store$prompt_history
  if (is.null(history) || length(history) == 0) {
    cli::cli_inform("No LLM calls recorded yet")
    return(tibble::tibble())
  }

  # Get the last n entries (or all if fewer)
  n_available <- length(history)
  if (length(n) != 1L || is.na(n) || n <= 0) {
    return(tibble::tibble())
  }
  n_to_get <- as.integer(min(n, n_available))
  start_idx <- n_available - n_to_get + 1L
  entries <- history[start_idx:n_available]

  if (!is.null(file)) {
    write_history_transcript(entries, file = file)
  }

  # Build tibble from entries
  result <- tibble::tibble(
    timestamp = vapply(
      entries,
      function(e) format(e$timestamp, "%Y-%m-%d %H:%M:%S"),
      character(1)
    ),
    source = vapply(
      entries,
      function(e) e$source %||% "unknown",
      character(1)
    ),
    model = vapply(
      entries,
      function(e) e$model %||% NA_character_,
      character(1)
    ),
    tokens_in = vapply(
      entries,
      function(e) e$tokens_in %||% NA_integer_,
      integer(1)
    ),
    tokens_out = vapply(
      entries,
      function(e) e$tokens_out %||% NA_integer_,
      integer(1)
    ),
    cost = vapply(
      entries,
      function(e) e$cost %||% NA_real_,
      numeric(1)
    ),
    duration_s = vapply(
      entries,
      function(e) e$duration_s %||% NA_real_,
      numeric(1)
    ),
    program_artifact_id = vapply(
      entries,
      function(entry) {
        id <- entry$program_artifact_id %||% NA_character_
        if (
          !is.character(id) ||
            length(id) != 1L ||
            is.na(id)
        ) {
          return(NA_character_)
        }
        id
      },
      character(1)
    ),
    trace_context = lapply(
      entries,
      function(entry) entry$trace_context %||% list()
    )
  )

  if (include_prompts) {
    result$prompt <- vapply(
      entries,
      function(e) e$prompt %||% NA_character_,
      character(1)
    )
  }

  if (include_responses) {
    result$response <- vapply(
      entries,
      function(e) e$response %||% NA_character_,
      character(1)
    )
  }

  result
}

# Internal: Write selected history entries to a file path or connection
write_history_transcript <- function(entries, file) {
  transcript <- format_history_transcript(entries)

  if (inherits(file, "connection")) {
    writeLines(transcript, con = file)
    return(invisible(file))
  }

  if (!rlang::is_string(file) || !nzchar(file)) {
    cli::cli_abort("{.arg file} must be a file path or writable connection")
  }

  con <- withr::local_connection(base::file(
    file,
    open = "w",
    encoding = "UTF-8"
  ))
  writeLines(transcript, con = con)
  invisible(file)
}

# Internal: Format prompt history as a plain transcript
format_history_transcript <- function(entries) {
  if (length(entries) == 0) {
    return(character())
  }

  blocks <- lapply(entries, function(entry) {
    timestamp <- entry$timestamp %||% Sys.time()
    timestamp <- format(timestamp, "%Y-%m-%d %H:%M:%S")
    source <- entry$source %||% "unknown"
    model <- entry$model %||% NA_character_

    lines <- c(
      paste0("[", timestamp, "] ", source),
      if (!is.na(model)) paste0("Model: ", model) else NULL
    )

    prompt <- entry$prompt %||% NA_character_
    if (!is.na(prompt) && nzchar(prompt)) {
      lines <- c(lines, "", "Prompt:", prompt)
    }

    response <- entry$response %||% NA_character_
    if (!is.na(response) && nzchar(response)) {
      lines <- c(lines, "", "Response:", response)
    }

    cost <- entry$cost %||% NA_real_
    tokens_in <- entry$tokens_in %||% NA_integer_
    tokens_out <- entry$tokens_out %||% NA_integer_
    if (!is.na(cost) || (!is.na(tokens_in) && !is.na(tokens_out))) {
      metadata <- character()
      if (!is.na(tokens_in) && !is.na(tokens_out)) {
        metadata <- c(
          metadata,
          paste0("Tokens: ", tokens_in, " in, ", tokens_out, " out")
        )
      }
      if (!is.na(cost)) {
        metadata <- c(metadata, paste0("Cost: $", format(cost, digits = 4)))
      }
      lines <- c(lines, "", "Metadata:", paste(metadata, collapse = " | "))
    }

    paste(lines, collapse = "\n")
  })

  paste(blocks, collapse = "\n\n---\n\n")
}

#' Clear the prompt history
#'
#' @description
#' `clear_prompt_history()` empties the session's prompt history, which
#' [get_last_prompt()], [inspect_history()] and [session_cost()] read. Module
#' traces are kept; see [clear_traces()] for those.
#'
#' @return The number of entries removed, invisibly. A message reports it
#'   when the history was not empty.
#'
#' @export
#' @family inspection
#' @examples
#' removed <- clear_prompt_history()
#' removed
clear_prompt_history <- function() {
  store <- active_prompt_history_store()
  n_cleared <- length(store$prompt_history %||% list())
  store$prompt_history <- list()
  store$prompt_history_generation <- 0

  if (n_cleared > 0) {
    cli::cli_inform("Cleared {n_cleared} prompt history entr{?y/ies}")
  }

  invisible(n_cleared)
}

# Largest consecutive integer exactly representable by an R double.
prompt_history_generation_max <- 2^53 - 1

# Internal: read a valid append-generation token.
prompt_history_generation <- function(store = active_prompt_history_store()) {
  generation <- store$prompt_history_generation
  valid <- is.numeric(generation) &&
    length(generation) == 1L &&
    !is.na(generation) &&
    is.finite(generation) &&
    generation >= 0 &&
    generation <= prompt_history_generation_max &&
    generation == floor(generation)
  if (valid) as.numeric(generation) else 0
}

# Internal: advance only after an entry has been appended successfully.
advance_prompt_history_generation <- function(
  store = active_prompt_history_store()
) {
  generation <- prompt_history_generation(store)
  next_generation <- if (generation >= prompt_history_generation_max) {
    0
  } else {
    generation + 1
  }
  store$prompt_history_generation <- next_generation
  next_generation
}

# Internal: count successful appends across one possible counter wrap.
prompt_history_generation_delta <- function(before, after) {
  before <- as.numeric(before)
  after <- as.numeric(after)
  if (after >= before) {
    after - before
  } else {
    (prompt_history_generation_max - before) + after + 1
  }
}

# Internal: Add an entry to the active prompt history store from module execution.
add_to_global_history <- function(trace, source = "unknown") {
  tryCatch(
    {
      trace <- trace_context_annotate_event(trace)
      store <- active_prompt_history_store()

      # Initialize history if needed
      if (is.null(store$prompt_history)) {
        store$prompt_history <- list()
      }

      # Extract data from trace
      entry <- extract_history_entry(trace, source)

      # Append to history
      store$prompt_history <- append(
        store$prompt_history,
        list(entry)
      )
      advance_prompt_history_generation(store)

      # Prune if needed (ring buffer behavior)
      max_history <- prompt_history_limit(store)
      if (length(store$prompt_history) > max_history) {
        store$prompt_history <- utils::tail(
          store$prompt_history,
          max_history
        )
      }

      invisible(NULL)
    },
    error = function(e) {
      # Always warn about history capture failures so users know something is wrong
      # Use a condition class so advanced users can catch/suppress if needed
      # Use "regularly" frequency so repeated errors are visible
      cli::cli_warn(
        c(
          "Failed to capture prompt history",
          "i" = "Error: {e$message}",
          "i" = "This is a non-critical error; your code will continue to work.",
          "i" = "Set {.code options(dsprrr.verbose = TRUE)} for more details."
        ),
        class = "dsprrr_history_capture_warning",
        .frequency = "regularly",
        .frequency_id = "add_history_error"
      )
      invisible(NULL)
    }
  )
}

# Internal: Extract a standardized history entry from a trace
extract_history_entry <- function(trace, source) {
  entry <- list(
    timestamp = trace$timestamp %||% Sys.time(),
    source = source
  )

  # Extract prompt - try multiple sources
  if (!is.null(trace$prompt)) {
    entry$prompt <- trace$prompt
  } else if (!is.null(trace$user_turn)) {
    # Extract from ellmer UserTurn object
    entry$prompt <- extract_turn_text(trace$user_turn)
  }

  # Extract response
  if (!is.null(trace$output)) {
    entry$response <- format_output_for_history(trace$output)
  } else if (!is.null(trace$assistant_turn)) {
    entry$response <- extract_turn_text(trace$assistant_turn)
  }

  # Extract metadata from assistant_turn if available
  # Wrap in tryCatch since S7 slot access can fail for incompatible objects
  if (!is.null(trace$assistant_turn)) {
    at <- trace$assistant_turn
    tryCatch(
      {
        # ellmer AssistantTurn stores tokens as c(input, output, cached)
        if (
          !is.null(at@tokens) &&
            is.numeric(at@tokens) &&
            length(at@tokens) >= 2
        ) {
          entry$tokens_in <- as.integer(at@tokens[1])
          entry$tokens_out <- as.integer(at@tokens[2])
        }
        if (!is.null(at@cost)) {
          entry$cost <- at@cost
        }
        if (!is.null(at@duration)) {
          entry$duration_s <- at@duration
        }
      },
      error = function(e) {
        # S7 slot access failed - object may not be compatible
        # This is non-critical, just skip metadata extraction
        if (getOption("dsprrr.verbose", FALSE)) {
          cli::cli_warn(
            "Failed to extract metadata from assistant turn: {e$message}",
            .frequency = "once",
            .frequency_id = "extract_turn_metadata_error"
          )
        }
      }
    )
  }

  metadata <- trace$metadata %||% list()
  if (
    (is.null(entry$tokens_in) || is.na(entry$tokens_in)) &&
      !is.null(metadata$input_tokens) &&
      !is.na(metadata$input_tokens)
  ) {
    entry$tokens_in <- as.integer(metadata$input_tokens)
  }
  if (
    (is.null(entry$tokens_out) || is.na(entry$tokens_out)) &&
      !is.null(metadata$output_tokens) &&
      !is.na(metadata$output_tokens)
  ) {
    entry$tokens_out <- as.integer(metadata$output_tokens)
  }
  if (
    (is.null(entry$cost) || is.na(entry$cost)) &&
      !is.null(metadata$cost) &&
      !is.na(metadata$cost)
  ) {
    entry$cost <- metadata$cost
  }
  if (
    (is.null(entry$duration_s) || is.na(entry$duration_s)) &&
      !is.null(metadata$duration_s) &&
      !is.na(metadata$duration_s)
  ) {
    entry$duration_s <- metadata$duration_s
  }

  # Extract model name
  entry$model <- trace$model %||% NA_character_
  entry$program_artifact_id <- trace$program_artifact_id %||%
    current_trace_program_artifact_id()
  entry$trace_context <- trace$trace_context %||% current_trace_context()
  entry$metadata <- trace_context_annotate_metadata(metadata)

  entry
}

# Internal: Extract text content from an ellmer Turn object
extract_turn_text <- function(turn) {
  if (is.null(turn)) {
    return(NA_character_)
  }

  tryCatch(
    render_turn_text(turn),
    error = function(e) {
      # Warn in verbose mode to help with debugging during development
      if (getOption("dsprrr.verbose", FALSE)) {
        cli::cli_warn(
          "Failed to extract text from Turn object: {e$message}",
          .frequency = "once",
          .frequency_id = "extract_turn_text_error"
        )
      }
      NA_character_
    }
  )
}

# Internal: Format output for history storage
format_output_for_history <- function(output) {
  if (is.null(output)) {
    return(NA_character_)
  }

  tryCatch(
    {
      if (is.character(output) && length(output) == 1L) {
        output
      } else if (is.list(output)) {
        as.character(jsonlite::toJSON(
          output,
          auto_unbox = TRUE,
          pretty = FALSE
        ))
      } else if (length(output) == 0L) {
        NA_character_
      } else if (length(output) == 1L) {
        as.character(output)
      } else {
        paste(as.character(output), collapse = ", ")
      }
    },
    error = function(e) {
      # Warn in verbose mode to help with debugging during development
      if (getOption("dsprrr.verbose", FALSE)) {
        cli::cli_warn(
          "Failed to format output for history: {e$message}",
          .frequency = "once",
          .frequency_id = "format_output_error"
        )
      }
      tryCatch(
        paste(as.character(output), collapse = ", "),
        error = function(e2) NA_character_
      )
    }
  )
}

# Internal: Create a prompt inspection object
create_prompt_inspection <- function(entry) {
  structure(
    list(
      prompt = entry$prompt %||% NA_character_,
      response = entry$response %||% NA_character_,
      model = entry$model %||% NA_character_,
      tokens_in = entry$tokens_in %||% NA_integer_,
      tokens_out = entry$tokens_out %||% NA_integer_,
      cost = entry$cost %||% NA_real_,
      duration_s = entry$duration_s %||% NA_real_,
      timestamp = entry$timestamp %||% Sys.time(),
      source = entry$source %||% "unknown",
      program_artifact_id = entry$program_artifact_id %||% NA_character_,
      trace_context = entry$trace_context %||% list()
    ),
    class = "dsprrr_prompt_inspection"
  )
}

#' @export
print.dsprrr_prompt_inspection <- function(x, ...) {
  cli::cli_h2("Prompt Inspection")

  # Source and timestamp
  cli::cli_text(
    "{.emph {x$source}} at {format(x$timestamp, '%Y-%m-%d %H:%M:%S')}"
  )
  cli::cat_line()

  # Prompt section
  cli::cli_h3("Prompt")
  if (!is.na(x$prompt) && nzchar(x$prompt)) {
    # Truncate if very long
    prompt_display <- if (nchar(x$prompt) > 500) {
      paste0(substr(x$prompt, 1, 500), "\n... (truncated)")
    } else {
      x$prompt
    }
    cli::cat_line(prompt_display)
  } else {
    cli::cli_text("{.emph No prompt available}")
  }
  cli::cat_line()

  # Response section
  cli::cli_h3("Response")
  if (!is.na(x$response) && nzchar(x$response)) {
    response_display <- if (nchar(x$response) > 500) {
      paste0(substr(x$response, 1, 500), "\n... (truncated)")
    } else {
      x$response
    }
    cli::cat_line(response_display)
  } else {
    cli::cli_text("{.emph No response available}")
  }
  cli::cat_line()

  # Metadata section
  cli::cli_h3("Metadata")
  metadata_parts <- character()

  if (!is.na(x$model)) {
    metadata_parts <- c(metadata_parts, paste("Model:", x$model))
  }

  if (!is.na(x$tokens_in) && !is.na(x$tokens_out)) {
    metadata_parts <- c(
      metadata_parts,
      paste0("Tokens: ", x$tokens_in, " in, ", x$tokens_out, " out")
    )
  }

  if (!is.na(x$cost) && x$cost > 0) {
    metadata_parts <- c(
      metadata_parts,
      paste0("Cost: $", format(x$cost, digits = 4, scientific = FALSE))
    )
  }

  if (!is.na(x$duration_s)) {
    metadata_parts <- c(
      metadata_parts,
      paste0("Duration: ", round(x$duration_s, 2), "s")
    )
  }

  if (length(metadata_parts) > 0) {
    cli::cli_text(paste(metadata_parts, collapse = " | "))
  } else {
    cli::cli_text("{.emph No metadata available}")
  }

  invisible(x)
}
