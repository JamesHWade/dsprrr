# Unified Embedder abstraction --------------------------------------------

#' Supported ragnar embedding provider registry
#' @noRd
embedder_ragnar_providers <- function() {
  c(
    openai = "embed_openai",
    ollama = "embed_ollama",
    google_gemini = "embed_google_gemini",
    google_vertex = "embed_google_vertex",
    bedrock = "embed_bedrock",
    azure_openai = "embed_azure_openai",
    databricks = "embed_databricks",
    lm_studio = "embed_lm_studio",
    snowflake = "embed_snowflake"
  )
}

#' Parse a provider/model embedding specification string
#' @noRd
parse_embedder_spec <- function(spec) {
  if (!is.character(spec) || length(spec) != 1L || is.na(spec)) {
    cli::cli_abort(
      "{.arg model} must be a function or a non-empty string",
      class = "dsprrr_embedder_config_error"
    )
  }
  trimmed <- trimws(spec)
  if (!nzchar(trimmed)) {
    cli::cli_abort(
      "{.arg model} must be a non-empty string",
      class = "dsprrr_embedder_config_error"
    )
  }

  sep_pos <- regexpr("[/:]", trimmed)
  if (sep_pos[[1L]] > 0L) {
    provider <- tolower(substr(trimmed, 1L, sep_pos[[1L]] - 1L))
    model_name <- substr(trimmed, sep_pos[[1L]] + 1L, nchar(trimmed))
    if (!nzchar(model_name)) {
      model_name <- NULL
    }
  } else {
    provider <- tolower(trimmed)
    model_name <- NULL
  }

  providers <- embedder_ragnar_providers()
  if (!provider %in% names(providers)) {
    cli::cli_abort(
      c(
        "Unknown embedding provider {.val {provider}}",
        "i" = "Supported providers: {.val {names(providers)}}",
        "i" = "Or pass a custom function {.code function(texts) ...} directly to {.fn embedder}."
      ),
      class = "dsprrr_embedder_config_error"
    )
  }

  list(
    provider = provider,
    ragnar_fn = providers[[provider]],
    model = model_name
  )
}

#' Build a ragnar-backed embedding callable from a parsed specification
#' @noRd
build_ragnar_embedder_fn <- function(spec, dimensions = NULL, args = list()) {
  force(spec)
  force(dimensions)
  force(args)
  wrapper <- function(texts) {
    rlang::check_installed(
      "ragnar",
      reason = paste0("for '", spec$provider, "' embeddings")
    )
    fn <- getExportedValue("ragnar", spec$ragnar_fn)
    fn_formals <- names(formals(fn))
    call_args <- c(list(texts), args)
    if (!is.null(spec$model) && "model" %in% fn_formals) {
      call_args$model <- spec$model
    }
    if (!is.null(dimensions) && "dims" %in% fn_formals) {
      call_args$dims <- dimensions
    } else if (!is.null(dimensions) && "dimensions" %in% fn_formals) {
      call_args$dimensions <- dimensions
    }
    do.call(fn, call_args)
  }
  attr(wrapper, "dsprrr_embedder_spec") <- spec
  wrapper
}

#' Wrap a custom embedding function with extra arguments while keeping the base callable
#' @noRd
build_custom_embedder_fn <- function(base_fn, args = list()) {
  force(base_fn)
  force(args)
  wrapper <- if (length(args) > 0L) {
    function(texts) do.call(base_fn, c(list(texts), args))
  } else {
    base_fn
  }
  attr(wrapper, "dsprrr_embedder_base_fn") <- base_fn
  wrapper
}

#' Unified text embedding abstraction
#'
#' @description
#' `Embedder` wraps a text-embedding model or custom vectorization function
#' behind a single interface with batching, per-text caching, shape validation,
#' and optional L2 normalization (analogous to DSPy's `dspy.Embedder`).
#'
#' Use [embedder()] to construct an `Embedder`, [embed()] to compute embeddings
#' as a numeric matrix (one row per input string), and [as_vectorizer()] when a
#' plain function is required. `Embedder` objects work directly as `vectorizer`
#' in [KNNFewShot()] and as `embedding_fn` in [create_search_tool()].
#'
#' @param model Character identifier (`"provider/model"` or `"provider"`) or a
#'   custom function taking a character vector and returning a numeric matrix
#'   with one row per string. Supported provider prefixes (delegated to
#'   `ragnar::embed_*()` when installed): `"openai"`, `"ollama"`,
#'   `"google_gemini"`, `"google_vertex"`, `"bedrock"`, `"azure_openai"`,
#'   `"databricks"`, `"lm_studio"`, and `"snowflake"`.
#' @param provider Internal provider label (inferred automatically by
#'   [embedder()]).
#' @param fn Internal callable backing the embedder.
#' @param batch_size Positive integer maximum number of uncached texts sent per
#'   backend call (default `200L`).
#' @param caching Logical; cache individual text embeddings in memory so
#'   repeated strings do not re-invoke the backend (default `TRUE`).
#' @param normalize Logical; L2-normalize each embedding row to unit length
#'   (default `FALSE`). Zero-norm rows are left unchanged.
#' @param dimensions Optional positive integer expected embedding dimension.
#'   Forwarded to supported providers and verified against returned matrices.
#' @param args Named list of extra arguments forwarded to the backend.
#' @param cache Internal `cachem` memory cache instance (or `NULL`).
#'
#' @return An S7 `Embedder` object.
#' @rdname embedder
#' @export
#' @family embeddings
#' @examples
#' letter_fn <- function(texts) {
#'   t(vapply(
#'     tolower(texts),
#'     function(x) tabulate(utf8ToInt(x) - 96L, nbins = 26L),
#'     integer(26)
#'   ))
#' }
#' emb <- embedder(letter_fn, batch_size = 2L, normalize = TRUE)
#' mat <- embed(emb, c("cat", "dog", "cat"))
#' dim(mat)
Embedder <- S7::new_class(
  "Embedder",
  properties = list(
    model = S7::new_property(S7::class_character, default = "custom"),
    provider = S7::new_property(S7::class_character, default = "custom"),
    fn = S7::new_property(
      S7::class_function,
      validator = function(value) {
        if (!is.function(value)) {
          return("fn must be a function")
        }
        NULL
      }
    ),
    batch_size = S7::new_property(
      S7::class_integer,
      default = 200L,
      validator = function(value) {
        if (length(value) != 1L || is.na(value) || value < 1L) {
          return("batch_size must be a positive integer")
        }
        NULL
      }
    ),
    caching = S7::new_property(
      S7::class_logical,
      default = TRUE,
      validator = function(value) {
        if (!rlang::is_bool(value)) {
          return("caching must be TRUE or FALSE")
        }
        NULL
      }
    ),
    normalize = S7::new_property(
      S7::class_logical,
      default = FALSE,
      validator = function(value) {
        if (!rlang::is_bool(value)) {
          return("normalize must be TRUE or FALSE")
        }
        NULL
      }
    ),
    dimensions = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (is.null(value)) {
          return(NULL)
        }
        valid <- is.numeric(value) &&
          length(value) == 1L &&
          !is.na(value) &&
          is.finite(value) &&
          value >= 1 &&
          value == floor(value)
        if (!valid) {
          return("dimensions must be a positive integer or NULL")
        }
        NULL
      }
    ),
    args = S7::new_property(S7::class_list, default = list()),
    cache = S7::new_property(S7::class_any, default = NULL)
  )
)

#' @rdname embedder
#' @param ... Additional named arguments forwarded to the embedding provider
#'   function (for example `api_key`, `base_url`, or `batch_size`).
#'
#' @export
embedder <- function(
  model,
  batch_size = 200L,
  caching = TRUE,
  normalize = FALSE,
  dimensions = NULL,
  ...
) {
  extra_args <- list(...)
  if (length(extra_args) > 0L) {
    arg_names <- names(extra_args)
    if (is.null(arg_names) || !all(nzchar(arg_names))) {
      cli::cli_abort(
        "All extra arguments passed to {.fn embedder} via {.arg ...} must be named",
        class = "dsprrr_embedder_config_error"
      )
    }
  }

  dimensions_missing <- missing(dimensions)
  if (!is.null(dimensions)) {
    dimensions <- validate_integer_bound(
      dimensions,
      "dimensions",
      message = "{.arg dimensions} must be a positive integer or {.code NULL}",
      class = "dsprrr_embedder_config_error"
    )
  }
  batch_size <- validate_integer_bound(
    batch_size,
    "batch_size",
    class = "dsprrr_embedder_config_error"
  )
  if (!rlang::is_bool(caching) || !rlang::is_bool(normalize)) {
    cli::cli_abort(
      "{.arg caching} and {.arg normalize} must each be {.code TRUE} or {.code FALSE}",
      class = "dsprrr_embedder_config_error"
    )
  }

  if (S7::S7_inherits(model, Embedder)) {
    if (dimensions_missing) {
      dimensions <- model@dimensions
    }
    provider_label <- model@provider
    model_label <- model@model
    extra_args <- utils::modifyList(model@args, extra_args)
    spec <- attr(model@fn, "dsprrr_embedder_spec", exact = TRUE)
    base_fn <- attr(model@fn, "dsprrr_embedder_base_fn", exact = TRUE)
    fn <- if (!is.null(spec)) {
      build_ragnar_embedder_fn(
        spec,
        dimensions = dimensions,
        args = extra_args
      )
    } else if (is.function(base_fn)) {
      build_custom_embedder_fn(base_fn, args = extra_args)
    } else if (provider_label %in% names(embedder_ragnar_providers())) {
      rebuilt_spec <- list(
        provider = provider_label,
        ragnar_fn = embedder_ragnar_providers()[[provider_label]],
        model = if (identical(model_label, provider_label)) {
          NULL
        } else {
          model_label
        }
      )
      build_ragnar_embedder_fn(
        rebuilt_spec,
        dimensions = dimensions,
        args = extra_args
      )
    } else {
      build_custom_embedder_fn(model@fn, args = extra_args)
    }
  } else if (is.function(model)) {
    fn <- build_custom_embedder_fn(model, args = extra_args)
    provider_label <- "custom"
    model_label <- "custom"
  } else if (is.character(model)) {
    spec <- parse_embedder_spec(model)
    fn <- build_ragnar_embedder_fn(
      spec,
      dimensions = dimensions,
      args = extra_args
    )
    provider_label <- spec$provider
    model_label <- spec$model %||% spec$provider
  } else {
    cli::cli_abort(
      c(
        "{.arg model} must be a function, an {.cls Embedder}, or a provider/model string",
        "x" = "Got {.cls {class(model)[1]}}."
      ),
      class = "dsprrr_embedder_config_error"
    )
  }

  cache_obj <- if (caching) {
    cachem::cache_mem(max_size = 64 * 1024^2)
  } else {
    NULL
  }

  Embedder(
    model = as.character(model_label),
    provider = as.character(provider_label),
    fn = fn,
    batch_size = batch_size,
    caching = caching,
    normalize = normalize,
    dimensions = dimensions,
    args = extra_args,
    cache = cache_obj
  )
}

print_embedder <- function(x, ...) {
  cli::cli_h3("dsprrr Embedder")
  cli::cli_bullets(c(
    "*" = "Provider: {.val {x@provider}}",
    "*" = "Model: {.val {x@model}}",
    "*" = "Batch size: {x@batch_size}",
    "*" = "Caching: {x@caching}",
    "*" = "Normalize: {x@normalize}",
    if (!is.null(x@dimensions)) c("*" = "Dimensions: {x@dimensions}")
  ))
  invisible(x)
}

#' Coerce and validate one batch embedding result as a numeric matrix
#' @noRd
embedder_coerce_matrix <- function(raw, expected_rows, dimensions = NULL) {
  if (is.matrix(raw)) {
    mat <- raw
  } else if (is.data.frame(raw)) {
    mat <- as.matrix(raw)
  } else if (is.numeric(raw) && expected_rows == 1L) {
    mat <- matrix(raw, nrow = 1L)
  } else if (is.list(raw) && length(raw) == expected_rows) {
    if (!all(vapply(raw, is.numeric, logical(1)))) {
      cli::cli_abort(
        "Embedding backend must return numeric values",
        class = "dsprrr_embedder_output_error"
      )
    }
    vecs <- lapply(raw, as.double)
    widths <- lengths(vecs)
    if (
      length(widths) > 0L &&
        (length(unique(widths)) != 1L || widths[[1L]] == 0L)
    ) {
      cli::cli_abort(
        "Embedding backend returned rows with inconsistent or empty dimensions",
        class = "dsprrr_embedder_output_error"
      )
    }
    mat <- do.call(rbind, vecs)
  } else {
    cli::cli_abort(
      c(
        "Embedding backend returned an unsupported shape",
        "x" = "Got {.cls {class(raw)[1]}} for {expected_rows} input text{?s}."
      ),
      class = "dsprrr_embedder_output_error"
    )
  }

  if (!is.numeric(mat)) {
    cli::cli_abort(
      "Embedding backend must return numeric values",
      class = "dsprrr_embedder_output_error"
    )
  }
  if (!all(is.finite(mat))) {
    cli::cli_abort(
      "Embedding backend must return finite values",
      class = "dsprrr_embedder_output_error"
    )
  }
  storage.mode(mat) <- "double"

  if (nrow(mat) != expected_rows) {
    cli::cli_abort(
      c(
        "Embedding backend returned wrong number of rows",
        "x" = "Expected {expected_rows}, got {nrow(mat)}."
      ),
      class = "dsprrr_embedder_output_error"
    )
  }

  if (ncol(mat) == 0L) {
    cli::cli_abort(
      "Embedding backend returned rows with no dimensions",
      class = "dsprrr_embedder_output_error"
    )
  }
  if (!is.null(dimensions) && ncol(mat) != dimensions) {
    cli::cli_abort(
      c(
        "Embedding backend returned unexpected dimension count",
        "x" = "Expected {dimensions} columns, got {ncol(mat)}."
      ),
      class = "dsprrr_embedder_output_error"
    )
  }

  mat
}

#' L2-normalize matrix rows while keeping zero-norm rows unchanged
#' @noRd
embedder_normalize_rows <- function(mat) {
  if (nrow(mat) == 0L || ncol(mat) == 0L) {
    return(mat)
  }
  norms <- sqrt(rowSums(mat^2))
  nonzero <- norms > 0 & is.finite(norms)
  if (any(nonzero)) {
    mat[nonzero, ] <- mat[nonzero, , drop = FALSE] / norms[nonzero]
  }
  mat
}

#' Compute text embeddings using an Embedder or vectorizer function
#'
#' @param x An [Embedder()] object or a vectorizer function
#'   `function(texts) -> numeric matrix`.
#' @param texts Character vector of strings to embed.
#' @param ... Additional arguments reserved for methods.
#'
#' @return A numeric matrix with `length(texts)` rows and `d` columns.
#' @export
#' @family embeddings
#' @examples
#' emb <- embedder(function(texts) {
#'   cbind(len = nchar(texts), upper = nchar(gsub("[^A-Z]", "", texts)))
#' })
#' embed(emb, c("Alpha", "BETA"))
embed <- function(x, texts, ...) {
  embed_matrix(x, texts)
}

embed_matrix <- function(x, texts, expected_width = NULL) {
  if (!is.character(texts)) {
    cli::cli_abort(
      "{.arg texts} must be a character vector",
      class = "dsprrr_embedder_input_error"
    )
  }
  if (anyNA(texts)) {
    cli::cli_abort(
      "{.arg texts} cannot contain {.code NA} values",
      class = "dsprrr_embedder_input_error"
    )
  }

  if (is.function(x)) {
    if (length(texts) == 0L) {
      return(matrix(numeric(0), nrow = 0L, ncol = 0L))
    }
    raw <- x(texts)
    # Legacy vectorizers can return a flat, column-major set of rows.
    if (
      is.numeric(raw) && is.null(dim(raw)) && length(raw) %% length(texts) == 0L
    ) {
      raw <- matrix(raw, nrow = length(texts))
    }
    return(embedder_coerce_matrix(
      raw,
      expected_rows = length(texts),
      dimensions = expected_width
    ))
  }

  if (!S7::S7_inherits(x, Embedder)) {
    cli::cli_abort(
      c(
        "{.arg x} must be an {.cls Embedder} object or a vectorizer function",
        "x" = "Got {.cls {class(x)[1]}}."
      ),
      class = "dsprrr_embedder_config_error"
    )
  }

  n <- length(texts)
  if (n == 0L) {
    ncol_empty <- x@dimensions %||% 0L
    return(matrix(numeric(0), nrow = 0L, ncol = ncol_empty))
  }

  # Deduplicate within the call so duplicate inputs only hit the backend once
  unique_texts <- unique(texts)
  row_index <- match(texts, unique_texts)
  n_unique <- length(unique_texts)

  cache_obj <- if (isTRUE(x@caching)) x@cache else NULL
  cache_keys <- if (!is.null(cache_obj)) {
    vapply(
      unique_texts,
      function(txt) {
        digest::digest(
          list(
            provider = x@provider,
            model = x@model,
            normalize = x@normalize,
            dimensions = x@dimensions,
            text = txt
          ),
          algo = "sha256"
        )
      },
      character(1),
      USE.NAMES = FALSE
    )
  } else {
    NULL
  }

  cached_rows <- vector("list", n_unique)
  miss_indices <- integer()
  if (!is.null(cache_obj)) {
    for (i in seq_len(n_unique)) {
      hit <- cache_obj$get(cache_keys[[i]])
      if (cachem::is.key_missing(hit)) {
        miss_indices <- c(miss_indices, i)
      } else {
        cached_rows[[i]] <- hit
      }
    }
  } else {
    miss_indices <- seq_len(n_unique)
  }

  if (length(miss_indices) > 0L) {
    miss_texts <- unique_texts[miss_indices]
    n_miss <- length(miss_texts)
    bsize <- x@batch_size
    starts <- seq.int(1L, n_miss, by = bsize)

    computed_batches <- lifecycle_with_span(
      component_kind = "provider",
      component_name = "embedder",
      expr = lapply(starts, function(start) {
        end <- min(start + as.double(bsize) - 1, n_miss)
        batch_texts <- miss_texts[start:end]
        raw <- x@fn(batch_texts)
        mat <- embedder_coerce_matrix(
          raw,
          expected_rows = length(batch_texts),
          dimensions = x@dimensions
        )
        if (isTRUE(x@normalize)) {
          mat <- embedder_normalize_rows(mat)
        }
        mat
      }),
      attributes = list(
        provider = x@provider,
        model = x@model,
        n_texts = n,
        n_unique = n_unique,
        n_cached = n_unique - n_miss,
        batch_size = bsize
      )
    )

    # Verify consistent column widths across batches
    col_counts <- vapply(computed_batches, ncol, integer(1))
    if (length(unique(col_counts)) != 1L) {
      cli::cli_abort(
        "Embedding backend returned inconsistent dimensions across batches",
        class = "dsprrr_embedder_output_error"
      )
    }

    computed_mat <- do.call(rbind, computed_batches)
    for (j in seq_along(miss_indices)) {
      idx <- miss_indices[[j]]
      cached_rows[[idx]] <- computed_mat[j, , drop = TRUE]
    }
  }

  row_widths <- lengths(cached_rows)
  if (length(unique(row_widths)) != 1L) {
    cli::cli_abort(
      c(
        "Embedding dimensions are inconsistent between cached and computed rows",
        "x" = "Observed row widths: {.val {sort(unique(row_widths))}}."
      ),
      class = "dsprrr_embedder_output_error"
    )
  }

  if (!is.null(expected_width) && any(row_widths != expected_width)) {
    cli::cli_abort(
      "Expected {expected_width} embedding columns, got {row_widths[[1L]]}.",
      class = "dsprrr_embedder_output_error"
    )
  }
  # A rejected batch must not leave incompatible rows in the cache.
  if (!is.null(cache_obj)) {
    for (idx in miss_indices) {
      cache_obj$set(cache_keys[[idx]], cached_rows[[idx]])
    }
  }

  unique_mat <- do.call(rbind, cached_rows)
  if (!is.matrix(unique_mat)) {
    unique_mat <- matrix(unique_mat, nrow = n_unique)
  }
  storage.mode(unique_mat) <- "double"
  rownames(unique_mat) <- NULL

  unique_mat[row_index, , drop = FALSE]
}

#' Convert an Embedder to a plain vectorizer function
#'
#' @description
#' Wraps an [Embedder()] object as a standard `function(texts)` returning a
#' numeric embedding matrix, for APIs that expect a bare function (such as
#' `ragnar::ragnar_store_create(embed = ...)`). Plain functions are returned
#' unchanged.
#'
#' @param x An [Embedder()] object or a function.
#'
#' @return A function taking a character vector and returning a numeric matrix.
#' @export
#' @family embeddings
#' @examples
#' emb <- embedder(function(texts) cbind(nchar(texts)))
#' fn <- as_vectorizer(emb)
#' fn(c("a", "abc"))
as_vectorizer <- function(x) {
  if (is.function(x)) {
    return(x)
  }
  if (S7::S7_inherits(x, Embedder)) {
    emb <- x
    return(function(texts) embed(emb, texts))
  }
  cli::cli_abort(
    c(
      "{.arg x} must be an {.cls Embedder} object or a function",
      "x" = "Got {.cls {class(x)[1]}}."
    ),
    class = "dsprrr_embedder_config_error"
  )
}
