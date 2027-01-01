#' KNNFewShot Wrapper Module
#'
#' @description
#' An R6 class that wraps any Module to provide dynamic k-nearest neighbor
#' demo selection at runtime. At each forward() call, it embeds the input,
#' finds the k most similar training examples, and uses those as demonstrations.
#'
#' @details
#' This module is typically created by compiling with [KNNFewShot] teleprompter,
#' not instantiated directly. The wrapper intercepts forward() calls to:
#' 1. Embed the input query
#' 2. Find k nearest neighbors from pre-computed training embeddings
#' 3. Set those neighbors as demos on the wrapped module
#' 4. Execute the wrapped module with the dynamic demos
#'
#' @keywords internal
#' @noRd
KNNFewShotModule <- R6::R6Class(
  "KNNFewShotModule",
  inherit = PredictModule,
  public = list(
    #' @field module The wrapped module
    module = NULL,

    #' @field k Number of nearest neighbors to use
    k = NULL,

    #' @field vectorizer Function to compute embeddings
    vectorizer = NULL,

    #' @field input_text Function to convert inputs to text for embedding
    input_text = NULL,

    #' @field train_embeddings Pre-computed training set embeddings
    train_embeddings = NULL,

    #' @field trainset_demos List of training examples in demo format
    trainset_demos = NULL,

    #' @field merge_demos Whether to merge with existing demos
    merge_demos = NULL,

    #' @field original_demos Original demos from the wrapped module (if any)
    original_demos = NULL,

    #' @field target_paths Canonical graph paths inside `self$module` receiving dynamic demos
    target_paths = NULL,

    #' @field target_trainset_demos Named list of per-target trainset demos
    target_trainset_demos = NULL,

    #' @field target_original_demos Named list of per-target original demos when `merge_demos = TRUE`
    target_original_demos = NULL,

    #' @description
    #' Initialize a KNNFewShot wrapper module
    #'
    #' @param module The module to wrap (must inherit from Module)
    #' @param k Number of nearest neighbors
    #' @param vectorizer Function to compute embeddings
    #' @param input_text Function to convert inputs to text
    #' @param train_embeddings Pre-computed training embeddings matrix
    #' @param trainset_demos Training examples in demo format
    #' @param merge_demos Whether to merge with existing demos
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    initialize = function(
      module,
      k = 3L,
      vectorizer,
      input_text,
      train_embeddings,
      trainset_demos,
      merge_demos = FALSE,
      config = list(),
      chat = NULL,
      target_paths = NULL,
      target_trainset_demos = NULL
    ) {
      # Validate module
      if (!inherits(module, "Module")) {
        cli::cli_abort(c(
          "module must be a Module object",
          "x" = "You provided: {.cls {class(module)[1]}}"
        ))
      }

      # Use module's signature
      super$initialize(
        signature = module$signature,
        config = config,
        chat = chat %||% module$chat
      )

      # Create graph-preserving deep copy of module to avoid modifying original
      self$module <- copy_module(module)
      self$k <- as.integer(k)
      self$vectorizer <- vectorizer
      self$input_text <- input_text
      self$train_embeddings <- train_embeddings
      self$trainset_demos <- trainset_demos
      self$merge_demos <- merge_demos

      resolved_targets <- if (is.null(target_paths)) {
        names(graph_demo_targets(self$module, boundaries = "respect"))
      } else {
        as.character(target_paths)
      }
      self$target_paths <- resolved_targets

      if (is.null(target_trainset_demos)) {
        self$target_trainset_demos <- stats::setNames(
          rep(list(trainset_demos), length(resolved_targets)),
          resolved_targets
        )
      } else {
        self$target_trainset_demos <- target_trainset_demos
      }

      # Store original demos per target path if merge_demos is TRUE
      self$target_original_demos <- stats::setNames(
        lapply(resolved_targets, function(path) {
          target_mod <- graph_target_module(self$module, path)
          if (merge_demos && !is.null(target_mod$demos)) {
            target_mod$demos
          } else {
            list()
          }
        }),
        resolved_targets
      )
      if (merge_demos && "$" %in% resolved_targets) {
        self$original_demos <- self$target_original_demos[["$"]]
      } else if (merge_demos && !is.null(module$demos)) {
        self$original_demos <- module$demos
      } else {
        self$original_demos <- list()
      }

      # Initialize state for tracking
      self$state$knn_queries <- 0L
      self$state$demo_selections <- list()
    },

    #' @description
    #' Inputs the wrapped module fills in itself.
    #' @return A character vector.
    supplied_inputs = function() {
      self$module$supplied_inputs()
    },

    #' @description
    #' Execute with dynamically selected demos
    #'
    #' @param batch Named list or data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param ... Additional arguments passed to wrapped module
    #' @return Tibble with output, chat, metadata columns
    forward = function(batch, .llm = NULL, trace = TRUE, ...) {
      start_time <- Sys.time()

      # Handle both list and data frame inputs
      if (is.data.frame(batch)) {
        # Process each row
        results <- lapply(seq_len(nrow(batch)), function(i) {
          row_inputs <- lapply(batch, `[[`, i)
          private$forward_single(row_inputs, .llm = .llm, trace = trace, ...)
        })
        result <- purrr::list_rbind(results)
      } else {
        # Single input as list
        result <- private$forward_single(batch, .llm = .llm, trace = trace, ...)
      }

      # Update query count
      self$state$knn_queries <- self$state$knn_queries + 1L

      # Record trace if enabled
      if (trace) {
        execution_time <- as.numeric(
          difftime(Sys.time(), start_time, units = "secs")
        )
        usage <- aggregate_module_usage_metadata(result$metadata)
        # Module trace stores are list-of-events everywhere else in dsprrr.
        # Keeping that invariant matters because run_dataset() patches each
        # newly appended event with row metadata and trace-aware metrics slice
        # the store by event count.
        trace_entry <- list(
          timestamp = Sys.time(),
          module = "KNNFewShotModule",
          operation = "forward",
          execution_time = execution_time,
          tokens = usage[token_usage_fields],
          cost = usage$cost,
          metadata = list()
        )
        self$state$traces <- append(
          self$state$traces %||% list(),
          list(trace_entry)
        )
      }

      result
    },

    #' @description
    #' Create a deep copy of this module
    #' @return A new KNNFewShotModule with copied state
    deepcopy = function() {
      new_module <- KNNFewShotModule$new(
        module = copy_module(self$module),
        k = self$k,
        vectorizer = self$vectorizer,
        input_text = self$input_text,
        train_embeddings = self$train_embeddings,
        trainset_demos = self$trainset_demos,
        merge_demos = self$merge_demos,
        config = self$config,
        chat = self$chat,
        target_paths = self$target_paths,
        target_trainset_demos = self$target_trainset_demos
      )

      # Copy state
      new_module$state <- as.list(self$state)
      new_module$original_demos <- self$original_demos
      new_module$target_original_demos <- self$target_original_demos

      artifact_copy_runtime(self, new_module)
    },

    #' @description
    #' Create a reset copy of this KNN module
    #' @return A new KNNFewShotModule with reset state and empty config
    reset_copy = function() {
      inner_reset <- if (is.function(self$module$reset_copy)) {
        tryCatch(
          self$module$reset_copy(),
          error = function(e) copy_module(self$module)
        )
      } else {
        copy_module(self$module)
      }
      new_module <- KNNFewShotModule$new(
        module = inner_reset,
        k = self$k,
        vectorizer = self$vectorizer,
        input_text = self$input_text,
        train_embeddings = self$train_embeddings,
        trainset_demos = self$trainset_demos,
        merge_demos = self$merge_demos,
        config = list(),
        chat = self$chat,
        target_paths = self$target_paths,
        target_trainset_demos = self$target_trainset_demos
      )
      new_module$original_demos <- self$original_demos
      new_module$target_original_demos <- self$target_original_demos
      artifact_copy_runtime(self, new_module)
    },

    #' @description
    #' Get info about the last demo selection
    #' @return List with indices and demos selected for last query
    last_selection = function() {
      if (length(self$state$demo_selections) == 0) {
        return(NULL)
      }
      self$state$demo_selections[[length(self$state$demo_selections)]]
    },

    #' @description
    #' Reset state including demo selection history
    #' @param hard Logical; if TRUE, also reset config
    reset = function(hard = FALSE) {
      super$reset(hard = hard)
      self$state$knn_queries <- 0L
      self$state$demo_selections <- list()
      self$module$reset(hard = hard)
      invisible(self)
    }
  ),

  private = list(
    #' Process a single input
    forward_single = function(inputs, .llm = NULL, trace = TRUE, ...) {
      # Convert inputs to text for embedding
      # Create a pseudo data frame row for input_text function
      input_row <- knn_input_row(inputs, self$signature)
      query_text <- self$input_text(input_row)

      # Compute query embedding
      query_embedding <- embed_matrix(
        self$vectorizer,
        query_text,
        expected_width = ncol(self$train_embeddings)
      )[1L, ]

      # Find k nearest neighbors
      neighbors <- find_knn_with_scores(
        query_embedding,
        self$train_embeddings,
        self$k
      )
      nn_indices <- neighbors$indices
      nn_scores <- neighbors$scores

      # Select demos from training set and apply across mutable graph targets
      selected_demos <- self$trainset_demos[nn_indices]
      n_demos_applied <- length(selected_demos)

      if (length(self$target_paths) > 0L) {
        for (path in self$target_paths) {
          path_pool <- self$target_trainset_demos[[path]] %||%
            self$trainset_demos
          path_selected <- path_pool[nn_indices]
          orig <- if (
            identical(path, "$") && length(self$original_demos) > 0L
          ) {
            self$original_demos
          } else {
            self$target_original_demos[[path]] %||% list()
          }
          all_demos <- if (self$merge_demos && length(orig) > 0L) {
            c(orig, path_selected)
          } else {
            path_selected
          }
          target_mod <- graph_target_module(self$module, path)
          target_mod$demos <- all_demos
          n_demos_applied <- length(all_demos)
        }
      } else if (self$merge_demos && length(self$original_demos) > 0L) {
        n_demos_applied <- length(self$original_demos) + length(selected_demos)
      }

      # Record selection for debugging/inspection
      selection_info <- list(
        query_text = query_text,
        indices = nn_indices,
        scores = nn_scores,
        n_demos = n_demos_applied
      )
      self$state$demo_selections <- c(
        self$state$demo_selections,
        list(selection_info)
      )

      # Execute wrapped module
      result <- self$module$forward(inputs, .llm = .llm, trace = trace, ...)

      # Add KNN metadata to result
      if ("metadata" %in% names(result)) {
        result$metadata <- lapply(result$metadata, function(m) {
          m$knn_indices <- nn_indices
          m$knn_scores <- nn_scores
          m$knn_n_demos <- n_demos_applied
          m
        })
      }

      result
    }
  )
)

# Keep arrays and records in a single cell, as in the training data.
knn_input_row <- function(inputs, signature) {
  if (
    !is.list(inputs) ||
      (length(inputs) && !rlang::is_named(inputs)) ||
      anyDuplicated(names(inputs)) > 0L
  ) {
    cli::cli_abort(
      "KNNFewShot inputs must be a uniquely named list",
      class = "dsprrr_knn_input_shape_error"
    )
  }

  structured <- knn_structured_fields(signature)
  columns <- lapply(names(inputs), function(name) {
    value <- inputs[[name]]
    if (name %in% structured || is.null(value) || is_content_input(value)) {
      return(list(value))
    }
    if (is.list(value) || length(value) != 1L || !is.null(dim(value))) {
      cli::cli_abort(
        c(
          "KNNFewShot expects one value per scalar input",
          "x" = "Input {.field {name}} cannot be embedded as a single value.",
          "i" = "Declare an array or object field for structured values."
        ),
        class = "dsprrr_knn_input_shape_error"
      )
    }
    value
  })
  names(columns) <- names(inputs)
  tibble::new_tibble(columns, nrow = 1L)
}

knn_structured_fields <- function(signature) {
  structured <- vapply(
    signature@inputs,
    function(field) {
      inherits(
        field$type,
        c(
          "ellmer::TypeArray",
          "ellmer::TypeObject",
          "ellmer::TypeJsonSchema"
        )
      )
    },
    logical(1)
  )
  get_input_names(signature)[structured]
}
