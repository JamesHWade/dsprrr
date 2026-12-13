#' R6 RAGModule Class
#'
#' @description
#' Retrieval-Augmented Generation module that combines document retrieval
#' with LLM generation. Integrates with ragnar for vector store operations.
#'
#' @details
#' RAGModule extends the base Module class to automatically retrieve relevant
#' context from a document store before generating responses. This enables
#' grounded generation based on a knowledge base.
#'
#' The module supports:
#' - ragnar stores for vector-based retrieval
#' - Custom retriever functions for flexible retrieval strategies
#' - Configurable number of retrieved documents (k)
#' - Context formatting for prompt construction
#'
#' @keywords internal
#' @noRd
RAGModule <- R6::R6Class(
  "RAGModule",
  inherit = Module,
  public = list(
    #' @field store ragnar store for document retrieval
    store = NULL,

    #' @field retriever Custom retriever function (optional)
    retriever = NULL,

    #' @field k Number of documents to retrieve
    k = 5L,

    #' @field context_format Format string for retrieved context
    context_format = "relevant_context",

    #' @description
    #' Initialize a new RAGModule
    #' @param signature S7 Signature object
    #' @param store Optional ragnar store
    #' @param retriever Optional custom retriever function
    #' @param k Number of documents to retrieve (default 5)
    #' @param context_format Field name for context in prompt (default "relevant_context")
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    initialize = function(
      signature,
      store = NULL,
      retriever = NULL,
      k = 5L,
      context_format = "relevant_context",
      config = list(),
      chat = NULL
    ) {
      super$initialize(signature, config, chat)

      if (!is.null(store) && !is.null(retriever)) {
        cli::cli_warn(c(
          "Both {.arg store} and {.arg retriever} provided",
          "i" = "{.arg retriever} will be used, {.arg store} will be ignored"
        ))
      }

      self$store <- store
      self$retriever <- retriever
      self$k <- as.integer(k)
      self$context_format <- context_format
    },

    #' @description
    #' The context field is filled in by retrieval, so callers never pass it.
    #' @return A character vector.
    supplied_inputs = function() {
      self$context_format
    },

    #' @description
    #' Execute the module with given inputs
    #' @param batch Named list or data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Optional cache override
    #' @param rollout_id Optional cache rollout identifier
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

      # Extract query from inputs for retrieval
      query <- private$extract_query(inputs)

      # Retrieve relevant context
      context <- private$retrieve_context(query)

      # Add context to inputs
      inputs[[self$context_format]] <- context

      # Build prompt and canonical request payload (supports multimodal inputs)
      prompt <- private$build_prompt(inputs)
      request <- build_prompt_request(
        prompt = prompt,
        instructions = self$signature@instructions %||% "",
        inputs = inputs
      )

      # Resolve the invocation Chat through the package-wide contract.
      llm <- resolve_module_llm(self, .llm = .llm)
      turns_before <- batch_chat_turns(llm)
      cache_state <- new.env(parent = emptyenv())
      cache_state$status <- "unknown"
      cache_observer <- function(status, ...) {
        cache_state$status <- status
        invisible(NULL)
      }

      # Record start time
      start_time <- Sys.time()

      # Make LLM call through shared cached request pipeline
      result <- tryCatch(
        {
          call_llm_request(
            llm = llm,
            request = request,
            output_type = self$signature@output_type,
            .cache = .cache,
            rollout_id = rollout_id,
            .observer = cache_observer
          )
        },
        error = function(e) {
          cli::cli_abort(
            "LLM call failed: {e$message}",
            class = "dsprrr_provider_error",
            parent = e
          )
        }
      )

      # Calculate metrics
      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      usage <- extract_call_usage_metadata(
        llm = llm,
        turns_before = turns_before,
        cache_status = cache_state$status
      )
      assistant_turn <- usage$assistant_turn
      user_turn <- usage$user_turn
      token_info <- usage$token_info
      cost <- usage$cost
      duration_s <- usage$duration_s
      provider_calls <- usage$provider_calls

      model <- tryCatch(llm$get_model(), error = function(e) NA_character_)

      # Create metadata with RAG-specific info
      metadata <- list(
        timestamp = end_time,
        model = model,
        prompt = prompt,
        instructions = self$signature@instructions,
        prompt_length = nchar(prompt),
        input_tokens = token_info$input_tokens,
        output_tokens = token_info$output_tokens,
        cached_input_tokens = token_info$cached_input_tokens,
        total_tokens = token_info$total_tokens,
        cost = cost,
        duration_s = duration_s,
        latency_ms = latency_ms,
        cache = cache_state$status,
        provider_calls = provider_calls,
        # RAG-specific metadata
        retrieved_context = context,
        k = self$k,
        query = query
      )

      # Record trace if requested
      if (trace) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = result,
          user_turn = user_turn,
          assistant_turn = assistant_turn,
          turns = usage$turns,
          tokens = token_info,
          cost = cost,
          model = model,
          retrieved_context = context,
          query = query
        )
        self$state$traces <- append(self$state$traces, list(trace_entry))
        trace_entry$prompt <- request$full_prompt
        add_to_global_history(trace_entry, source = "RAGModule")
      }

      # Return tibble format
      tibble::tibble(
        output = list(result),
        chat = list(llm),
        metadata = list(metadata)
      )
    },

    #' @description
    #' Print the module
    print = function() {
      cli::cli_h2("RAGModule")

      cli::cli_h3("Signature")
      print(self$signature)

      cli::cli_h3("Retrieval Configuration")
      cli::cli_text("  k: {self$k} document{?s}")
      cli::cli_text("  Context field: {.field {self$context_format}}")

      if (!is.null(self$store)) {
        cli::cli_text("  Store: {.cls ragnar store}")
      } else if (!is.null(self$retriever)) {
        cli::cli_text("  Retriever: {.cls custom function}")
      } else {
        cli::cli_alert_warning("No store or retriever configured")
      }

      trace_summary <- self$trace_summary()
      if (trace_summary$n_traces > 0) {
        cli::cli_h3("Traces")
        cli::cli_text("  {trace_summary$n_traces} trace{?s} recorded")
      }

      invisible(self)
    },

    #' @description
    #' Reset learned settings and traces while preserving retrieval policy.
    reset_copy = function() {
      config <- self$config[names(self$config) %in% "fail_on_retrieval_error"]
      artifact_copy_runtime(
        self,
        RAGModule$new(
          signature = self$signature,
          store = self$store,
          retriever = self$retriever,
          k = self$k,
          context_format = self$context_format,
          config = config,
          chat = self$chat
        )
      )
    }
  ),

  private = list(
    # Extract query from inputs for retrieval
    extract_query = function(inputs) {
      # Look for common query field names
      query_fields <- c("query", "question", "text", "input", "prompt")
      for (field in intersect(query_fields, names(inputs))) {
        value <- inputs[[field]]
        if (length(value) != 1L) {
          next
        }
        query <- tryCatch(as.character(value), error = function(e) NULL)
        if (rlang::is_string(query) && nzchar(query)) {
          return(query)
        }
      }

      # Fall back to first string input
      for (name in names(inputs)) {
        value <- inputs[[name]]
        if (rlang::is_string(value) && nzchar(value)) {
          return(value)
        }
      }

      cli::cli_abort(c(
        "Could not extract query from inputs",
        "i" = "Inputs should contain a field like 'query', 'question', or 'text'"
      ))
    },

    # Retrieve context from store or retriever
    retrieve_context = function(query) {
      fail_on_error <- self$config$fail_on_retrieval_error %||% FALSE
      retrieval_error <- NULL

      if (!is.null(self$retriever)) {
        # Use custom retriever
        docs <- tryCatch(
          self$retriever(query, k = self$k),
          error = function(e) {
            retrieval_error <<- e
            character(0)
          }
        )

        if (!is.null(retrieval_error)) {
          if (fail_on_error) {
            cli::cli_abort(
              c(
                "Retriever failed",
                "x" = "{retrieval_error$message}",
                "i" = "Set {.code config$fail_on_retrieval_error = FALSE} to continue with empty context"
              ),
              parent = retrieval_error
            )
          } else {
            cli::cli_warn(c(
              "Retriever failed, continuing with empty context",
              "x" = "{retrieval_error$message}",
              "i" = "Set {.code config$fail_on_retrieval_error = TRUE} to fail on errors"
            ))
          }
        }
      } else if (!is.null(self$store)) {
        # Check if ragnar is available
        rlang::check_installed("ragnar", reason = "for store-based retrieval")

        # Use ragnar store retrieval
        docs <- tryCatch(
          {
            results <- ragnar::ragnar_retrieve(
              self$store,
              query,
              top_k = self$k
            )
            # Extract text content from results
            if (is.data.frame(results) && "text" %in% names(results)) {
              results$text
            } else if (is.list(results)) {
              vapply(
                results,
                function(x) x$text %||% as.character(x),
                character(1)
              )
            } else {
              as.character(results)
            }
          },
          error = function(e) {
            retrieval_error <<- e
            character(0)
          }
        )

        if (!is.null(retrieval_error)) {
          if (fail_on_error) {
            cli::cli_abort(
              c(
                "ragnar retrieval failed",
                "x" = "{retrieval_error$message}",
                "i" = "Set {.code config$fail_on_retrieval_error = FALSE} to continue with empty context"
              ),
              parent = retrieval_error
            )
          } else {
            cli::cli_warn(c(
              "ragnar retrieval failed, continuing with empty context",
              "x" = "{retrieval_error$message}",
              "i" = "Set {.code config$fail_on_retrieval_error = TRUE} to fail on errors"
            ))
          }
        }
      } else {
        cli::cli_warn(c(
          "No store or retriever configured",
          "i" = "RAG module requires a {.arg store} or {.arg retriever}"
        ))
        docs <- character(0)
      }

      # Format context for prompt
      if (length(docs) == 0) {
        cli::cli_inform(c(
          "i" = "No documents matched the retrieval query",
          "i" = "Query: {.val {substr(query, 1, 80)}}"
        ))
        return("No relevant context found.")
      }

      # Number and format documents
      formatted <- vapply(
        seq_along(docs),
        function(i) {
          paste0("[", i, "] ", docs[i])
        },
        character(1)
      )

      paste(formatted, collapse = "\n\n")
    },

    # Build prompt including context
    build_prompt = function(inputs) {
      prompt_parts <- character()

      # Format inputs
      for (input_spec in self$signature@inputs) {
        name <- input_spec$name
        if (name != self$context_format && name %in% names(inputs)) {
          value <- inputs[[name]]

          # Add description as comment if present
          if (
            !is.null(input_spec$description) && nzchar(input_spec$description)
          ) {
            prompt_parts <- c(
              prompt_parts,
              paste0("# ", input_spec$description)
            )
          }

          if (is_content_input(value)) {
            prompt_parts <- c(
              prompt_parts,
              paste0(name, ": <", class(value)[1], ">")
            )
          } else if (is.character(value) && length(value) == 1) {
            prompt_parts <- c(prompt_parts, paste0(name, ": ", value))
          } else {
            prompt_parts <- c(
              prompt_parts,
              paste0(name, ": ", jsonlite::toJSON(value, auto_unbox = TRUE))
            )
          }
        }
      }

      # Add context field
      if (self$context_format %in% names(inputs)) {
        prompt_parts <- c(
          prompt_parts,
          "",
          "# Retrieved context",
          paste0(self$context_format, ":"),
          inputs[[self$context_format]]
        )
      }

      paste(prompt_parts, collapse = "\n")
    }
  )
)


#' Create a retrieval-augmented generation module
#'
#' @description
#' `rag_module()` builds a module that, on every call, retrieves documents
#' related to the input, adds them to the prompt, and asks the model to
#' answer from them. Retrieval comes from a ragnar store or from any R
#' function you supply.
#'
#' @param signature A signature from [signature()], or a signature string,
#'   such as `"question -> answer"`.
#' @param store A ragnar store (see [ragnar_tool()] for how to build one),
#'   searched with `ragnar::ragnar_retrieve(store, query, top_k = k)`.
#' @param retriever A function called as `retriever(query, k = k)` that
#'   returns a character vector of documents. It takes precedence over
#'   `store` (with a warning if both are given).
#' @param k Number of documents to retrieve.
#' @param context_format Name under which the retrieved text appears in the
#'   prompt.
#' @param config A list of settings. `fail_on_retrieval_error = TRUE` turns
#'   retrieval failures into errors before the model is called. By default
#'   they give a warning and the model sees "No relevant context found.".
#'   `$reset_copy()` preserves this policy and starts with no traces.
#' @param chat An ellmer Chat stored on the module.
#'
#' @details
#' The module tries `query`, `question`, `text`, `input` and `prompt` in order.
#' It uses the first scalar that converts to a non-missing, non-empty string,
#' falling back to the first non-empty string among all inputs. The retrieved
#' documents are numbered (`[1] ...`) and added at the end of the prompt,
#' under a `# Retrieved context` heading and the label `context_format`.
#'
#' The context is added whether or not the signature declares a
#' `context_format` input, and callers never pass it to [run()]. If the
#' signature does declare it, as in `"question, relevant_context -> answer"`,
#' the retrieved text is still rendered once under the dedicated heading.
#'
#' With `.return_format = "structured"`, the metadata records the `query`
#' and the `retrieved_context`.
#'
#' @return A module (an R6 object of class `RAGModule`).
#'
#' @export
#' @family program constructors
#' @examples
#' docs <- c(
#'   "The Eiffel Tower is 330 metres tall.",
#'   "The Louvre is the most visited museum in the world.",
#'   "Paris has 20 arrondissements."
#' )
#' # A keyword retriever, so the example needs no embeddings
#' keyword_retriever <- function(query, k) {
#'   words <- tolower(strsplit(query, "\\W+")[[1]])
#'   hits <- vapply(
#'     docs,
#'     function(doc) sum(words %in% tolower(strsplit(doc, "\\W+")[[1]])),
#'     numeric(1)
#'   )
#'   unname(head(docs[order(-hits)], k))
#' }
#' keyword_retriever("How tall is the Eiffel Tower?", k = 2)
#'
#' rag <- rag_module("question -> answer", retriever = keyword_retriever, k = 2L)
#' rag
#'
#' \dontrun{
#' run(
#'   rag,
#'   question = "How tall is the Eiffel Tower?",
#'   .llm = ellmer::chat_openai(model = "gpt-6-luna")
#' )
#'
#' # With a ragnar store, built as shown in ?ragnar_tool
#' rag_store <- rag_module("question -> answer", store = store, k = 3L)
#' }
rag_module <- function(
  signature,
  store = NULL,
  retriever = NULL,
  k = 5L,
  context_format = "relevant_context",
  config = list(),
  chat = NULL
) {
  # Parse signature if string
  sig <- if (is.character(signature)) {
    signature(signature)
  } else if (S7::S7_inherits(signature, Signature)) {
    signature
  } else {
    cli::cli_abort(c(
      "Invalid signature",
      "x" = "{.arg signature} must be a string or Signature object"
    ))
  }

  # Validate that either store or retriever is provided
  if (is.null(store) && is.null(retriever)) {
    cli::cli_warn(c(
      "No {.arg store} or {.arg retriever} provided",
      "i" = "RAG module will not retrieve context",
      "i" = "Provide a ragnar store or custom retriever function"
    ))
  }

  RAGModule$new(
    signature = sig,
    store = store,
    retriever = retriever,
    k = as.integer(k),
    context_format = context_format,
    config = config,
    chat = chat
  )
}
