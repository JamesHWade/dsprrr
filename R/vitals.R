#' Use a dsprrr module as a vitals solver
#'
#' @description
#' `as_vitals_solver()` wraps a module in a function that a vitals `Task` can
#' call as its solver. The solver runs the module with [run_dataset()], so the
#' module's demonstrations, template and input descriptions are used as usual.
#' [as_vitals_task()] builds the whole task in one step.
#'
#' @details
#' vitals passes the solver a list of inputs. For a module with several
#' inputs, each element must be a one-row data frame or list with fields named
#' after the signature inputs; [as_vitals_task()] creates that structure from
#' a flat data set.
#'
#' String and enum outputs, including a single string or enum field, are
#' returned as plain text, which string scorers such as
#' `vitals::detect_match()` can compare. A missing or zero-length prediction
#' for a text field gives `NA_character_` for that row. Other outputs use JSON,
#' together with per-row metadata. Rows run one after another unless
#' `.concurrency` asks for more.
#'
#' @param module A module, such as one created with [module()].
#' @param .llm An ellmer Chat. `NULL` (the default) uses the module's own chat
#'   or the default chat from [get_default_chat()], resolved when the solver is
#'   created. Each batch runs on a fresh clone.
#' @param .concurrency Optional policy from [concurrency_control()].
#' @param ... Further arguments passed to [run_dataset()].
#'
#' @return A function `function(inputs, ..., solver_chat)` that returns a list
#'   with `result` (character vector), `solver_chat` (the chats used) and, for
#'   non-text outputs, `solver_metadata`.
#' @family integrations
#' @examplesIf rlang::is_installed("vitals")
#' solver <- as_vitals_solver(
#'   module(signature("question -> answer")),
#'   .llm = ellmer::chat_openai(model = "gpt-6-luna")
#' )
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   tsk <- vitals::Task$new(
#'     dataset = tibble::tibble(input = "What is 2 + 2?", target = "4"),
#'     solver = solver,
#'     scorer = vitals::detect_includes(),
#'     dir = tempdir()
#'   )
#'   tsk$eval()
#' }
#' }
#' @export
as_vitals_solver <- function(
  module,
  .llm = NULL,
  .concurrency = NULL,
  ...
) {
  if (!inherits(module, "Module")) {
    cli::cli_abort("as_vitals_solver() requires an R6 Module object")
  }

  # Resolve and validate the canonical Chat once when creating the solver.
  .llm <- resolve_module_llm(module, .llm = .llm)

  # Get signature info for extracting inputs from nested vitals format

  sig_inputs <- caller_input_specs(module)
  sig_input_names <- vapply(sig_inputs, function(x) x$name, character(1))
  output_type <- module$signature@output_type

  # Check if output type produces a scalar string value that can be compared
  # directly by vitals scorers like detect_match(). Types that produce scalar
  # strings don't need JSON serialization; complex types (multi-field objects)
  # are JSON-encoded for scorer compatibility.
  is_scalar_string_type <- function(type) {
    inherits(type, "ellmer::TypeEnum") ||
      (inherits(type, "ellmer::TypeBasic") &&
        identical(type@type, "string"))
  }
  is_scalar_output <- is_scalar_string_type(output_type)

  if (!is_scalar_output && inherits(output_type, "ellmer::TypeObject")) {
    props <- output_type@properties
    if (length(props) == 1) {
      # Signatures like "text -> sentiment: enum(...)" compile to a single
      # object field; unwrap it so detect_match() compares plain values.
      is_scalar_output <- is_scalar_string_type(props[[1]])
    }
  }

  # Capture extra args for run_dataset
  extra_args <- list(...)

  function(inputs, ..., solver_chat = .llm) {
    # Convert vitals nested inputs back to flat data frame for run_dataset
    # Each element in `inputs` is a tibble/list with signature input fields
    rows <- lapply(inputs, function(inp) {
      if (is.data.frame(inp)) {
        as.list(inp[1, sig_input_names, drop = FALSE])
      } else if (is.list(inp)) {
        inp[sig_input_names]
      } else {
        stats::setNames(list(inp), sig_input_names[[1]])
      }
    })

    # Build tibble column-wise so list/S7 Content cells are preserved safely
    cols <- stats::setNames(
      lapply(sig_input_names, function(col_name) {
        vals <- lapply(rows, function(row) row[[col_name]])
        if (
          all(vapply(
            vals,
            function(v) is.atomic(v) && !is.null(v) && length(v) == 1L,
            logical(1)
          ))
        ) {
          unlist(vals, recursive = FALSE, use.names = FALSE)
        } else {
          vals
        }
      }),
      sig_input_names
    )
    data <- tibble::new_tibble(cols, nrow = length(rows))

    # Each batch gets an independent, history-free Chat.
    ch <- clone_ellmer_chat(
      solver_chat,
      arg = "solver_chat",
      reset_turns = TRUE
    )

    call_args <- list(
      module = module,
      data = data,
      .llm = ch,
      .concurrency = .concurrency,
      .return_format = "structured",
      .progress = FALSE
    )

    # Call run_dataset which properly uses demos, templates, and descriptions
    results <- do.call(
      run_dataset,
      c(call_args, extra_args, list(...))
    )

    # Extract results in vitals format
    if (is_scalar_output) {
      # For scalar outputs (strings, enums), extract the value directly
      result_values <- vapply(
        results$result,
        function(r) {
          if (is.list(r) && length(r) == 1) {
            r <- r[[1]]
          }
          if (length(r) == 0L) {
            return(NA_character_)
          }
          as.character(r)
        },
        character(1)
      )

      list(
        result = result_values,
        solver_chat = results$.chat
      )
    } else {
      # For structured outputs, JSON-serialize for scorer compatibility
      result_strings <- vapply(
        results$result,
        function(r) as.character(jsonlite::toJSON(r, auto_unbox = TRUE)),
        character(1)
      )

      list(
        result = result_strings,
        solver_chat = results$.chat,
        solver_metadata = results$.metadata
      )
    }
  }
}


#' Build a vitals Task from a module and a data set
#'
#' @description
#' `as_vitals_task()` creates a vitals `Task` that uses the module as its
#' solver (see [as_vitals_solver()]), so you can evaluate the module with
#' vitals' scoring, logging and viewer. Call the task's `$eval()` method to
#' run it and `$view()` to browse the results.
#'
#' @details
#' `dataset` needs one column per signature input and a `target` column. The
#' input columns are nested into the `input` list-column that vitals expects;
#' other columns are kept.
#'
#' @param module A module, such as one created with [module()].
#' @param dataset A data frame with the signature's input columns and a
#'   `target` column.
#' @param scorer A vitals scorer, such as `vitals::detect_includes()`. The
#'   default, `vitals::model_graded_qa()`, asks the solver's chat to grade.
#' @param .llm An ellmer Chat for the solver. `NULL` (the default) uses the
#'   module's own chat or the default chat, resolved when the task is created.
#' @param name Task name. Defaults to the expression passed as `dataset`.
#' @param epochs Integer number of times each sample is run (default `1L`).
#' @param metrics Optional named list of functions that summarize a vector of
#'   scores into one number.
#' @param dir Directory for the evaluation logs. Defaults to
#'   `vitals::vitals_log_dir()`.
#' @param .concurrency Optional policy from [concurrency_control()].
#' @param ... Further arguments passed to [as_vitals_solver()].
#'
#' @return A vitals `Task` object.
#' @family integrations
#' @export
#' @examplesIf rlang::is_installed("vitals")
#' qa <- module(signature("question -> answer"))
#' test_data <- data.frame(
#'   question = c("What is 2+2?", "Capital of France?"),
#'   target = c("4", "Paris")
#' )
#' tsk <- as_vitals_task(
#'   qa,
#'   test_data,
#'   scorer = vitals::detect_includes(),
#'   .llm = ellmer::chat_openai(model = "gpt-6-luna"),
#'   dir = tempdir()
#' )
#' tsk
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   tsk$eval()
#'   tsk$get_cost()
#' }
#' }
as_vitals_task <- function(
  module,
  dataset,
  scorer = NULL,
  .llm = NULL,
  name = NULL,
  epochs = 1L,
  metrics = NULL,
  dir = NULL,
  .concurrency = NULL,
  ...
) {
  rlang::check_installed("vitals", reason = "for Task creation")

  if (!inherits(module, "Module")) {
    cli::cli_abort(c(
      "as_vitals_task() requires a dsprrr Module",
      "x" = "Got: {.cls {class(module)[1]}}"
    ))
  }

  if (!is.data.frame(dataset)) {
    cli::cli_abort(c(
      "dataset must be a data frame or tibble",
      "x" = "Got: {.cls {class(dataset)[1]}}"
    ))
  }

  # Get required input columns from module's signature
  sig_input_names <- vapply(
    caller_input_specs(module),
    function(x) x$name,
    character(1)
  )

  # Require signature inputs + "target" for scoring
  required_cols <- c(sig_input_names, "target")
  missing_cols <- setdiff(required_cols, names(dataset))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "dataset must have columns matching signature inputs plus 'target'",
      "i" = "Signature inputs: {.field {sig_input_names}}",
      "x" = "Missing: {.field {missing_cols}}"
    ))
  }

  # Nest signature input columns into a single `input` list column for vitals
  # Each element is a tibble with all signature inputs for that row
  input_list <- lapply(seq_len(nrow(dataset)), function(i) {
    dataset[i, sig_input_names, drop = FALSE]
  })

  vitals_dataset <- tibble::tibble(
    input = input_list,
    target = dataset$target
  )

  # Preserve any extra columns (excluding signature inputs and target)
  extra_cols <- setdiff(names(dataset), c(sig_input_names, "target"))
  for (col in extra_cols) {
    vitals_dataset[[col]] <- dataset[[col]]
  }

  # Default scorer
  scorer <- scorer %||% vitals::model_graded_qa()

  # Create solver from module
  solver <- as_vitals_solver(
    module = module,
    .llm = .llm,
    .concurrency = .concurrency,
    ...
  )

  # Use default name if not provided
  name <- name %||% deparse(substitute(dataset))

  # Use default log directory if not provided
  dir <- dir %||% vitals::vitals_log_dir()

  # Create and return the Task
  tryCatch(
    vitals::Task$new(
      dataset = vitals_dataset,
      solver = solver,
      scorer = scorer,
      metrics = metrics,
      epochs = epochs,
      name = name,
      dir = dir
    ),
    error = function(e) {
      cli::cli_abort(
        c(
          "Failed to create vitals Task",
          "i" = "Check that your scorer and module are compatible",
          "x" = conditionMessage(e)
        ),
        parent = e
      )
    }
  )
}

#' Convert dsprrr traces to vitals samples
#'
#' @description
#' `as_vitals_samples()` reshapes a traces data frame into the samples format
#' that a vitals `Task`'s `$get_samples()` returns, for example to combine
#' dsprrr runs with vitals results using `vitals::vitals_bind()`.
#' [as_dsprrr_traces()] converts the other way.
#'
#' @param traces A traces data frame, such as [export_traces()] output. Export
#'   with `include_prompts = TRUE` and `include_outputs = TRUE`; otherwise
#'   `input` and `result` are empty.
#' @param input_column Name of the column to use as `input`. `NULL` (the
#'   default) uses `prompt`.
#' @param include_chats Whether to keep a `solver_chat` column when `traces`
#'   has one (default `FALSE`).
#'
#' @return A tibble with columns `id` (`"trace_0001"`, ...), `input`,
#'   `result` (list-column from the `output` column), `solver_metadata`
#'   (list-column with latency, tokens, cost and timestamp), `model` and
#'   `epoch` (always 1).
#'
#' @family integrations
#' @export
#' @examples
#' traces <- tibble::tibble(
#'   prompt = c("question: What is 2+2?", "question: Capital of France?"),
#'   output = list(list(answer = "4"), list(answer = "Paris")),
#'   model = "gpt-6-luna",
#'   latency_ms = c(820, 640),
#'   input_tokens = c(52L, 55L),
#'   output_tokens = c(6L, 7L),
#'   cost = c(0.0001, 0.0001)
#' )
#' as_vitals_samples(traces)
#'
#' # Convert exported traces from a module run
#' shout <- module_fn("text -> reply", function(text) toupper(text))
#' run(shout, text = "hello")
#' as_vitals_samples(
#'   export_traces(shout, include_prompts = TRUE, include_outputs = TRUE)
#' )
as_vitals_samples <- function(
  traces,
  input_column = NULL,
  include_chats = FALSE
) {
  if (!is.data.frame(traces)) {
    cli::cli_abort(c(
      "traces must be a data frame",
      "x" = "Got: {.cls {class(traces)[1]}}"
    ))
  }

  if (nrow(traces) == 0) {
    return(tibble::tibble(
      id = character(0),
      input = character(0),
      result = list(),
      solver_metadata = list(),
      model = character(0),
      epoch = integer(0)
    ))
  }

  # Generate IDs
  n <- nrow(traces)
  ids <- sprintf("trace_%04d", seq_len(n))

  # Extract input from prompt field if not specified
  inputs <- if (!is.null(input_column) && input_column %in% names(traces)) {
    traces[[input_column]]
  } else if ("prompt" %in% names(traces)) {
    traces$prompt
  } else {
    rep(NA_character_, n)
  }

  # Extract results from output field if present
  results <- if ("output" %in% names(traces)) {
    as.list(traces$output)
  } else {
    replicate(n, NULL, simplify = FALSE)
  }

  # Build solver_metadata from trace fields
  solver_metadata <- lapply(seq_len(n), function(i) {
    meta <- list()
    if ("latency_ms" %in% names(traces)) {
      meta$latency_ms <- traces$latency_ms[i]
    }
    if ("input_tokens" %in% names(traces)) {
      meta$input_tokens <- traces$input_tokens[i]
    }
    if ("output_tokens" %in% names(traces)) {
      meta$output_tokens <- traces$output_tokens[i]
    }
    if ("total_tokens" %in% names(traces)) {
      meta$total_tokens <- traces$total_tokens[i]
    }
    if ("cost" %in% names(traces)) {
      meta$cost <- traces$cost[i]
    }
    if ("timestamp" %in% names(traces)) {
      meta$timestamp <- traces$timestamp[i]
    }
    meta
  })

  # Build result tibble
  result <- tibble::tibble(
    id = ids,
    input = inputs,
    result = results,
    solver_metadata = solver_metadata,
    model = if ("model" %in% names(traces)) traces$model else NA_character_,
    epoch = rep(1L, n)
  )

  # Optionally include chat objects if present
  if (include_chats && "solver_chat" %in% names(traces)) {
    result$solver_chat <- traces$solver_chat
  }

  result
}

#' Convert vitals samples to dsprrr traces
#'
#' @description
#' `as_dsprrr_traces()` reshapes vitals samples (from a `Task`'s
#' `$get_samples()` or from [as_vitals_samples()]) into the traces format, so
#' that [summarize_traces_df()] and other trace tools can analyze them.
#'
#' @details
#' Latency, token counts, cost and timestamp are read from the
#' `solver_metadata` (or `metadata`) list-column; missing values are `NA` and
#' missing timestamps are set to the current time.
#'
#' @param samples A samples tibble.
#' @param include_prompts Whether to add a `prompt` column from `input`
#'   (default `TRUE`).
#' @param include_outputs Whether to add an `output` list-column from `result`
#'   (default `TRUE`).
#'
#' @return A tibble with columns `timestamp`, `latency_ms`, `input_tokens`,
#'   `output_tokens`, `total_tokens`, `cost`, `model` and `prompt_length`,
#'   plus `prompt` and `output` when requested.
#'
#' @family integrations
#' @export
#' @examples
#' samples <- as_vitals_samples(tibble::tibble(
#'   prompt = "question: What is 2+2?",
#'   output = list(list(answer = "4")),
#'   model = "gpt-6-luna",
#'   input_tokens = 52L,
#'   output_tokens = 6L,
#'   cost = 0.0001
#' ))
#' traces <- as_dsprrr_traces(samples)
#' summarize_traces_df(traces)
as_dsprrr_traces <- function(
  samples,
  include_prompts = TRUE,
  include_outputs = TRUE
) {
  if (!is.data.frame(samples)) {
    cli::cli_abort(c(
      "samples must be a data frame",
      "x" = "Got: {.cls {class(samples)[1]}}"
    ))
  }

  if (nrow(samples) == 0) {
    result <- tibble::tibble(
      timestamp = as.POSIXct(character(0)),
      latency_ms = numeric(0),
      input_tokens = integer(0),
      output_tokens = integer(0),
      total_tokens = integer(0),
      cost = numeric(0),
      model = character(0),
      prompt_length = integer(0)
    )
    if (include_prompts) {
      result$prompt <- character(0)
    }
    if (include_outputs) {
      result$output <- list()
    }
    return(result)
  }

  n <- nrow(samples)

  # Extract metadata from solver_metadata or metadata column
  metadata_col <- if ("solver_metadata" %in% names(samples)) {
    samples$solver_metadata
  } else if ("metadata" %in% names(samples)) {
    samples$metadata
  } else {
    replicate(n, list(), simplify = FALSE)
  }

  # Extract values from metadata
  extract_meta <- function(field, default = NA) {
    vapply(
      metadata_col,
      function(m) {
        if (is.list(m) && field %in% names(m)) {
          m[[field]]
        } else {
          default
        }
      },
      FUN.VALUE = default
    )
  }

  # Build base trace tibble
  result <- tibble::tibble(
    timestamp = as.POSIXct(
      extract_meta("timestamp", NA_real_),
      origin = "1970-01-01"
    ),
    latency_ms = as.numeric(extract_meta("latency_ms", NA_real_)),
    input_tokens = as.integer(extract_meta("input_tokens", NA_integer_)),
    output_tokens = as.integer(extract_meta("output_tokens", NA_integer_)),
    total_tokens = NA_integer_,
    cost = as.numeric(extract_meta("cost", NA_real_)),
    model = if ("model" %in% names(samples)) {
      samples$model
    } else {
      NA_character_
    },
    prompt_length = NA_integer_
  )

  # Calculate total_tokens
  result$total_tokens <- ifelse(
    !is.na(result$input_tokens) & !is.na(result$output_tokens),
    result$input_tokens + result$output_tokens,
    as.integer(extract_meta("total_tokens", NA_integer_))
  )

  # Replace NA timestamps with current time
  # Use vectorized replacement instead of ifelse() to preserve POSIXct class
  na_timestamps <- is.na(result$timestamp)
  if (any(na_timestamps)) {
    result$timestamp[na_timestamps] <- Sys.time()
  }

  # Add prompts if requested
  if (include_prompts && "input" %in% names(samples)) {
    result$prompt <- as.character(samples$input)
    result$prompt_length <- nchar(result$prompt)
  }

  # Add outputs if requested
  if (include_outputs && "result" %in% names(samples)) {
    result$output <- as.list(samples$result)
  }

  result
}
