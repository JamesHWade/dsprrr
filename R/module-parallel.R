# ParallelModule for concurrent heterogeneous submodule execution ----------

#' Derive a combined Signature for a ParallelModule
#' @noRd
parallel_derive_signature <- function(
  modules,
  combine_fn = NULL,
  output_type = NULL
) {
  branch_names <- names(modules)
  combined_inputs <- list()
  seen_names <- character()

  for (mod in modules) {
    for (spec in mod$signature@inputs) {
      if (!spec$name %in% seen_names) {
        seen_names <- c(seen_names, spec$name)
        combined_inputs[[length(combined_inputs) + 1L]] <- spec
      }
    }
  }

  derived_output <- if (!is.null(output_type)) {
    output_type
  } else if (is.null(combine_fn)) {
    props <- lapply(modules, function(mod) mod$signature@output_type)
    names(props) <- branch_names
    do.call(ellmer::type_object, props)
  } else {
    ellmer::type_object()
  }

  instructions <- paste0(
    "Parallel execution across ",
    length(modules),
    " branches: ",
    paste(branch_names, collapse = ", ")
  )

  Signature(
    inputs = combined_inputs,
    output_type = derived_output,
    instructions = instructions
  )
}

# Worker IDs are process-local. Namespace them under the receiving branch and
# let lifecycle_emit() assign new event IDs and apply each listener's filters.
parallel_replay_events <- function(events, branch_id, listeners) {
  for (event in events) {
    parent <- if (is.na(event$parent_id)) {
      branch_id
    } else {
      paste0(branch_id, "/", event$parent_id)
    }
    lifecycle_emit(
      component_kind = event$component_kind,
      component_name = event$component_name,
      phase = event$phase,
      status = event$status,
      call_id = paste0(branch_id, "/", event$call_id),
      parent_id = parent,
      timestamp = event$timestamp,
      duration_ms = event$duration_ms,
      error_info = event$error,
      usage = event$usage,
      attributes = event$attributes,
      payload = event$payload,
      listeners = listeners
    )
  }
}

#' Normalize branch names for a ParallelModule
#' @noRd
parallel_normalize_modules <- function(modules, call = rlang::caller_env()) {
  if (!is.list(modules) || length(modules) == 0L) {
    cli::cli_abort(
      "{.arg modules} must be a non-empty list of Module objects",
      call = call
    )
  }

  for (i in seq_along(modules)) {
    if (!inherits(modules[[i]], "Module")) {
      cli::cli_abort(
        c(
          "All branches in {.fn parallel} must be Module objects",
          "x" = "Branch {i} is {.cls {class(modules[[i]])[1L]}}."
        ),
        call = call
      )
    }
  }

  nms <- names(modules)
  if (is.null(nms)) {
    nms <- paste0("branch_", seq_along(modules))
  } else {
    missing_idx <- which(is.na(nms) | !nzchar(nms))
    if (length(missing_idx) > 0L) {
      nms[missing_idx] <- paste0("branch_", missing_idx)
    }
    if (anyDuplicated(nms)) {
      dups <- unique(nms[duplicated(nms)])
      cli::cli_abort(
        c(
          "Branch names in {.fn parallel} must be unique",
          "x" = "Duplicate branch name{?s}: {.val {dups}}"
        ),
        call = call
      )
    }
  }

  names(modules) <- nms
  modules
}

#' Subset shared inputs to the fields expected by one branch module
#' @noRd
parallel_branch_inputs <- function(branch, inputs) {
  branch_input_names <- unique(c(
    get_signature_input_names(branch$signature),
    module_expected_fields(branch)
  ))
  if (length(branch_input_names) == 0L) {
    return(list())
  }
  present <- intersect(branch_input_names, names(inputs))
  inputs[present]
}

#' Isolate a shared Chat across multiple parallel branches
#' @noRd
parallel_branch_chats <- function(llm, n_branches) {
  if (is.null(llm)) {
    return(rep(list(NULL), n_branches))
  }
  if (n_branches <= 1L) {
    return(list(llm))
  }
  batch_chat_branches(llm, n_branches)
}

#' Check whether a branch (or any non-function leaf inside it) needs auto-detected default Chat
#' @noRd
parallel_branch_needs_default_chat <- function(branch) {
  if (!is.null(branch$chat) || inherits(branch, "FnModule")) {
    return(FALSE)
  }
  leaves <- tryCatch(
    module_leaf_nodes(branch, cycles = "record")$module,
    error = function(e) list(branch)
  )
  any(vapply(
    leaves,
    function(leaf) !inherits(leaf, "FnModule") && is.null(leaf$chat),
    logical(1)
  ))
}

#' Collect distinct Chat addresses stored on descendant nodes of a branch
#' @noRd
parallel_branch_descendant_chat_addrs <- function(branch) {
  nodes <- tryCatch(
    named_modules(branch, include_root = FALSE, boundaries = "cross"),
    error = function(e) list()
  )
  addrs <- character()
  for (node in nodes) {
    if (is_ellmer_chat(node$chat)) {
      addrs <- c(addrs, rlang::obj_address(node$chat))
    }
  }
  unique(addrs)
}

#' Resolve and isolate per-branch Chats across parallel branches
#'
#' Resolves call-level `.llm`, per-branch `$chat`, descendant `$chat`,
#' module-level `$chat`, and optionally the active default/scoped Chat so
#' concurrent branches never share a live Chat instance while still respecting
#' branch-specific `$chat` overrides and explicit `parallel(..., .chat = ...)`.
#' @noRd
parallel_resolve_branch_chat_plan <- function(
  branches,
  llm = NULL,
  module_chat = NULL,
  isolate_default = FALSE
) {
  n_branches <- length(branches)
  run_branches <- branches
  explicit <- rep(list(NULL), n_branches)
  scoped_lm <- rep(list(NULL), n_branches)

  if (!is.null(llm)) {
    return(list(
      branches = run_branches,
      explicit = parallel_branch_chats(llm, n_branches),
      scoped_lm = scoped_lm
    ))
  }

  needs_default <- vapply(
    branches,
    parallel_branch_needs_default_chat,
    logical(1)
  )
  accepts_parent <- vapply(
    branches,
    function(branch) {
      is.null(branch$chat) &&
        (!is.null(module_chat) || parallel_branch_needs_default_chat(branch))
    },
    logical(1)
  )

  fallback_chat <- module_chat
  if (is.null(fallback_chat) && isTRUE(isolate_default) && any(needs_default)) {
    fallback_chat <- get_default_chat(create = FALSE)
    if (is.null(fallback_chat) && sum(needs_default) > 1L) {
      fallback_chat <- tryCatch(
        get_default_chat(create = TRUE),
        error = function(e) NULL
      )
    }
  }

  resolved <- vector("list", n_branches)
  sources <- character(n_branches)
  for (i in seq_len(n_branches)) {
    branch <- branches[[i]]
    if (!is.null(branch$chat)) {
      resolved[[i]] <- branch$chat
      sources[[i]] <- "branch"
    } else if (accepts_parent[[i]] && !is.null(fallback_chat)) {
      resolved[[i]] <- fallback_chat
      sources[[i]] <- "fallback"
    } else {
      resolved[i] <- list(NULL)
      sources[[i]] <- "none"
    }
  }

  top_addrs <- vapply(
    resolved,
    function(ch) if (is.null(ch)) "" else rlang::obj_address(ch),
    character(1)
  )
  desc_addrs <- lapply(branches, parallel_branch_descendant_chat_addrs)

  # Collect every Chat address referenced by each branch (top-level or nested)
  branch_all_addrs <- lapply(seq_len(n_branches), function(i) {
    unique(c(top_addrs[[i]][nzchar(top_addrs[[i]])], desc_addrs[[i]]))
  })
  all_addrs <- unique(unlist(branch_all_addrs, use.names = FALSE))
  shared_addrs <- all_addrs[vapply(
    all_addrs,
    function(addr) {
      sum(vapply(branch_all_addrs, function(a) addr %in% a, logical(1))) > 1L
    },
    logical(1)
  )]

  # Isolate branches whose nested descendants share a Chat with another branch
  for (i in seq_len(n_branches)) {
    if (any(desc_addrs[[i]] %in% shared_addrs)) {
      run_branches[[i]] <- copy_module(branches[[i]])
    }
  }

  # Isolate top-level shared Chats (either across top-level branches or with a nested branch)
  unique_top_addrs <- unique(top_addrs[nzchar(top_addrs)])
  for (addr in unique_top_addrs) {
    idx <- which(top_addrs == addr)
    if (addr %in% shared_addrs) {
      clones <- batch_chat_branches(resolved[[idx[[1L]]]], length(idx))
      for (k in seq_along(idx)) {
        j <- idx[[k]]
        if (identical(sources[[j]], "branch")) {
          explicit[[j]] <- clones[[k]]
        } else {
          scoped_lm[[j]] <- clones[[k]]
        }
      }
    } else {
      j <- idx[[1L]]
      if (identical(sources[[j]], "fallback")) {
        scoped_lm[[j]] <- resolved[[j]]
      }
    }
  }

  list(branches = run_branches, explicit = explicit, scoped_lm = scoped_lm)
}

#' Resolve effective branch execution backend for ParallelModule
#' @noRd
parallel_resolve_backend <- function(concurrency) {
  requested <- concurrency$backend
  finite_timeout <- is.finite(concurrency$task_timeout) ||
    is.finite(concurrency$total_timeout)

  if (identical(requested, "auto")) {
    if (finite_timeout) {
      if (concurrency_backend_available("mirai")) {
        return("mirai")
      }
      cli::cli_abort(
        c(
          "No available backend can enforce the requested timeouts",
          "i" = "Finite timeouts require {.code backend = \"mirai\"} with {.pkg mirai} installed."
        ),
        class = "dsprrr_concurrency_unsupported_error"
      )
    }
    return("sequential")
  }

  if (identical(requested, "mirai")) {
    if (!concurrency_backend_available("mirai")) {
      cli::cli_abort(
        "Requested concurrency backend {.val mirai} is unavailable",
        class = "dsprrr_concurrency_backend_unavailable"
      )
    }
    return("mirai")
  }

  if (identical(requested, "sequential")) {
    if (finite_timeout) {
      cli::cli_abort(
        c(
          "The {.val sequential} backend cannot enforce finite timeouts",
          "i" = "Use {.code backend = \"mirai\"} or set both timeouts to {.code Inf}."
        ),
        class = "dsprrr_concurrency_unsupported_error"
      )
    }
    return("sequential")
  }

  if (finite_timeout) {
    cli::cli_abort(
      c(
        "The {.val {requested}} backend cannot enforce finite timeouts",
        "i" = "Use {.code backend = \"mirai\"} or set both timeouts to {.code Inf}."
      ),
      class = "dsprrr_concurrency_unsupported_error"
    )
  }
  cli::cli_abort(
    c(
      "ParallelModule does not support the {.val {requested}} concurrency backend",
      "i" = "Use {.code backend = \"sequential\"}, {.code backend = \"mirai\"}, or {.fn run_async}."
    ),
    class = "dsprrr_concurrency_unsupported_error"
  )
}

#' Parallel Module R6 Class
#'
#' @description
#' Runs multiple heterogeneous submodules on the same input (sequentially,
#' across `mirai` workers via [concurrency_control()], or concurrently on the
#' event loop via [run_async()]) and collects their outputs as a named list or
#' via a custom combiner function.
#'
#' @keywords internal
#' @noRd
ParallelModule <- R6::R6Class(
  "ParallelModule",
  inherit = Module,
  public = list(
    #' @field modules Named list of child Module objects
    modules = NULL,

    #' @field combine_fn Optional function combining the named list of branch outputs
    combine_fn = NULL,

    #' @field on_error Policy when a branch fails: `"error"` or `"null"`
    on_error = "error",

    #' @field output_type Optional explicit ellmer output Type override
    output_type = NULL,

    #' @description
    #' Initialize a ParallelModule
    #' @param modules Non-empty list of Module objects (named or unnamed)
    #' @param combine_fn Optional function taking the named list of branch outputs
    #' @param on_error `"error"` (abort on branch failure) or `"null"` (warn and
    #'   record `NULL` for failed branches)
    #' @param output_type Optional ellmer output Type override when `combine_fn`
    #'   is provided
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    initialize = function(
      modules,
      combine_fn = NULL,
      on_error = c("error", "null"),
      output_type = NULL,
      config = list(),
      chat = NULL
    ) {
      modules <- parallel_normalize_modules(modules)
      on_error <- rlang::arg_match(on_error)
      if (!is.null(combine_fn) && !is.function(combine_fn)) {
        cli::cli_abort("{.arg .combine} must be a function or {.code NULL}")
      }

      sig <- parallel_derive_signature(
        modules,
        combine_fn = combine_fn,
        output_type = output_type
      )

      super$initialize(
        signature = sig,
        config = config,
        chat = chat
      )

      self$modules <- modules
      self$combine_fn <- combine_fn
      self$on_error <- on_error
      self$output_type <- output_type
      self$state$branch_results <- list()
    },

    #' @description
    #' Inputs supplied by every branch that declares them
    #' @return Character vector of input names
    supplied_inputs = function() {
      all_inputs <- get_signature_input_names(self$signature)
      if (length(all_inputs) == 0L) {
        return(character())
      }
      supplied <- character()
      for (name in all_inputs) {
        declaring <- Filter(
          function(mod) name %in% get_signature_input_names(mod$signature),
          self$modules
        )
        if (
          length(declaring) > 0L &&
            all(vapply(
              declaring,
              function(mod) name %in% mod$supplied_inputs(),
              logical(1)
            ))
        ) {
          supplied <- c(supplied, name)
        }
      }
      supplied
    },

    #' @description
    #' Execute all child branches on one input record
    #' @param batch Named list or one-row data frame of inputs
    #' @param .llm Optional ellmer Chat object
    #' @param trace Logical whether to record a trace on this module
    #' @param .cache Optional cache control forwarded to branches
    #' @param .concurrency Optional [concurrency_control()] policy
    #' @param ... Additional arguments forwarded to branches
    #' @return Tibble with `output`, `chat`, and `metadata` list-columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      .concurrency = NULL,
      ...
    ) {
      inputs <- single_row_forward_inputs(batch, self)
      start_time <- Sys.time()
      n_branches <- length(self$modules)
      branch_names <- names(self$modules)

      concurrency <- resolve_concurrency_control(.concurrency)
      effective_backend <- parallel_resolve_backend(concurrency)
      use_mirai <- identical(effective_backend, "mirai")

      if (use_mirai) {
        outcome <- private$forward_mirai(
          inputs = inputs,
          llm = .llm,
          cache = .cache,
          concurrency = concurrency
        )
      } else {
        outcome <- private$forward_sequential(
          inputs = inputs,
          llm = .llm,
          cache = .cache,
          concurrency = concurrency,
          ...
        )
      }

      branch_outputs <- outcome$outputs
      branch_metadata <- outcome$metadata
      branch_chats <- outcome$chats
      branch_errors <- outcome$errors
      n_errors <- sum(nzchar(branch_errors))

      final_output <- if (is.null(self$combine_fn)) {
        branch_outputs
      } else {
        tryCatch(
          self$combine_fn(branch_outputs),
          error = function(e) {
            cli::cli_abort(
              c(
                "Combiner function failed in ParallelModule",
                "x" = "{conditionMessage(e)}"
              ),
              class = "dsprrr_parallel_combine_error",
              parent = e
            )
          }
        )
      }

      end_time <- Sys.time()
      latency_ms <- as.numeric(difftime(end_time, start_time, units = "secs")) *
        1000

      ok_metadata <- branch_metadata[!nzchar(branch_errors)]
      usage <- aggregate_module_usage_metadata(
        ok_metadata,
        unknown_attempt = n_errors > 0L
      )
      aggregated_metadata <- list(
        timestamp = end_time,
        n_branches = n_branches,
        n_succeeded = n_branches - n_errors,
        n_errors = n_errors,
        branch_names = branch_names,
        branch_errors = branch_errors,
        branch_metadata = branch_metadata,
        backend = if (use_mirai) "mirai" else "sequential",
        input_tokens = usage$input_tokens,
        output_tokens = usage$output_tokens,
        cached_input_tokens = usage$cached_input_tokens,
        total_tokens = usage$total_tokens,
        provider_calls = usage$provider_calls,
        cost = usage$cost,
        latency_ms = latency_ms
      )

      self$state$branch_results <- list(
        outputs = branch_outputs,
        metadata = branch_metadata,
        errors = branch_errors
      )

      if (isTRUE(trace)) {
        trace_entry <- list(
          timestamp = end_time,
          inputs = inputs,
          output = final_output,
          branch_outputs = branch_outputs,
          branch_metadata = branch_metadata,
          branch_errors = branch_errors,
          metadata = aggregated_metadata,
          tokens = usage[token_usage_fields],
          cost = usage$cost
        )
        self$state$traces <- append(self$state$traces, list(trace_entry))
      }

      last_chat <- NULL
      for (ch in rev(branch_chats)) {
        if (!is.null(ch)) {
          last_chat <- ch
          break
        }
      }

      tibble::tibble(
        output = list(final_output),
        chat = list(last_chat),
        metadata = list(aggregated_metadata)
      )
    },

    #' @description
    #' Check whether all branches are compiled
    #' @return Logical scalar
    is_compiled = function() {
      isTRUE(self$state$compiled) ||
        all(vapply(self$modules, function(m) m$is_compiled(), logical(1)))
    },

    #' @description
    #' Create a fresh uncompiled copy preserving branch structure
    #' @return New ParallelModule
    reset_copy = function() {
      copied_modules <- lapply(self$modules, function(m) m$reset_copy())
      names(copied_modules) <- names(self$modules)
      ParallelModule$new(
        modules = copied_modules,
        combine_fn = self$combine_fn,
        on_error = self$on_error,
        output_type = self$output_type,
        config = self$config,
        chat = private$clone_chat(self$chat)
      )
    },

    #' @description
    #' Print summary of ParallelModule
    print = function() {
      cli::cli_h2("ParallelModule")
      cli::cli_text("Branches: {.val {length(self$modules)}}")
      for (name in names(self$modules)) {
        mod <- self$modules[[name]]
        cli::cli_bullets(c(
          "*" = "{.field {name}}: {.cls {class(mod)[1L]}}"
        ))
      }
      cli::cli_text(
        "Combiner: {if (is.null(self$combine_fn)) 'named list (default)' else 'custom function'}"
      )
      cli::cli_text("On error: {.val {self$on_error}}")
      invisible(self)
    }
  ),
  private = list(
    forward_sequential = function(inputs, llm, cache, concurrency = NULL, ...) {
      n_branches <- length(self$modules)
      branch_names <- names(self$modules)
      concurrency <- concurrency %||% resolve_concurrency_control(NULL)
      chat_plan <- parallel_resolve_branch_chat_plan(
        self$modules,
        llm = llm,
        module_chat = self$chat,
        isolate_default = FALSE
      )

      outputs <- stats::setNames(vector("list", n_branches), branch_names)
      metadata <- stats::setNames(vector("list", n_branches), branch_names)
      chats <- stats::setNames(vector("list", n_branches), branch_names)
      errors <- stats::setNames(character(n_branches), branch_names)
      error_count <- 0L

      for (i in seq_len(n_branches)) {
        name <- branch_names[[i]]
        branch <- chat_plan$branches[[i]]
        branch_in <- parallel_branch_inputs(branch, inputs)
        branch_chat <- chat_plan$explicit[[i]]
        branch_scoped_lm <- chat_plan$scoped_lm[[i]]

        run_branch <- function() {
          branch$forward(
            branch_in,
            .llm = branch_chat,
            trace = FALSE,
            .cache = cache,
            ...
          )
        }

        res <- tryCatch(
          lifecycle_with_span(
            component_kind = "pipeline_step",
            component_name = name,
            expr = if (is.null(branch_scoped_lm)) {
              run_branch()
            } else {
              with_lm(branch_scoped_lm, run_branch())
            },
            attributes = list(
              parallel = TRUE,
              branch = name,
              step = as.integer(i),
              n_steps = as.integer(n_branches),
              module_class = class(branch)[1L]
            ),
            payload = list(inputs = branch_in),
            module = self$modules[[i]],
            on_end = function(r) {
              list(
                usage = lifecycle_build_usage(
                  metadata = r$metadata[[1L]],
                  chat = r$chat[[1L]]
                ),
                payload = list(output = r$output[[1L]])
              )
            }
          ),
          error = function(e) e
        )

        if (inherits(res, "condition")) {
          err_msg <- conditionMessage(res)
          if (identical(self$on_error, "error")) {
            cli::cli_abort(
              c(
                "Parallel branch {.field {name}} failed",
                "x" = "{err_msg}"
              ),
              class = "dsprrr_parallel_branch_error",
              branch = name,
              parent = res
            )
          }
          cli::cli_warn(
            c(
              "Parallel branch {.field {name}} ({.cls {class(branch)[1L]}}) failed",
              "x" = "{err_msg}",
              "i" = "Returning {.code NULL} for branch {.field {name}} because {.code .on_error = \"null\"}."
            ),
            class = "dsprrr_parallel_branch_warning"
          )
          errors[[i]] <- err_msg
          outputs[i] <- list(NULL)
          metadata[[i]] <- list(error = err_msg)
          chats[i] <- list(NULL)
          error_count <- error_count + 1L

          if (
            i < n_branches &&
              concurrency_error_budget_reached(
                error_count,
                concurrency$max_errors
              )
          ) {
            for (j in seq.int(i + 1L, n_branches)) {
              cancel_name <- branch_names[[j]]
              cancel_msg <- paste0(
                "Parallel branch '",
                cancel_name,
                "' was cancelled because the error budget (",
                concurrency$max_errors,
                ") was reached"
              )
              cli::cli_warn(
                c(
                  "Parallel branch {.field {cancel_name}} cancelled",
                  "x" = "{cancel_msg}",
                  "i" = "Returning {.code NULL} for branch {.field {cancel_name}} because {.code .on_error = \"null\"}."
                ),
                class = "dsprrr_parallel_branch_warning"
              )
              errors[[j]] <- cancel_msg
              outputs[j] <- list(NULL)
              metadata[[j]] <- list(
                error = cancel_msg,
                cancelled = TRUE,
                cancellation_reason = "max_errors"
              )
              chats[j] <- list(NULL)
            }
            break
          }
        } else {
          outputs[i] <- list(res$output[[1L]])
          metadata[[i]] <- res$metadata[[1L]] %||% list()
          chats[i] <- list(res$chat[[1L]])
        }
      }

      list(
        outputs = outputs,
        metadata = metadata,
        chats = chats,
        errors = errors
      )
    },

    forward_mirai = function(inputs, llm, cache, concurrency) {
      n_branches <- length(self$modules)
      branch_names <- names(self$modules)
      n_workers <- min(n_branches, max(1L, as.integer(concurrency$max_active)))
      namespace_path <- getNamespaceInfo(asNamespace("dsprrr"), "path")

      chat_plan <- parallel_resolve_branch_chat_plan(
        self$modules,
        llm = llm,
        module_chat = self$chat,
        isolate_default = TRUE
      )
      branch_llms <- chat_plan$explicit
      branch_scoped_lms <- chat_plan$scoped_lm

      listeners <- active_lifecycle_listeners(module = self)
      collect_events <- length(listeners) > 0L
      include_payloads <- any(vapply(
        listeners,
        \(x) isTRUE(x$include_payloads),
        logical(1)
      ))

      worker_fn <- function(
        branch,
        branch_in,
        branch_llm,
        branch_scoped_lm,
        cache,
        ns_path,
        collect_events,
        include_payloads,
        expires_at
      ) {
        # See mirai_time_limit(): a dropped cancellation must not start a branch
        if (is.finite(expires_at) && nanonext::mclock() >= expires_at) {
          return(structure(5L, class = c("errorValue", "try-error")))
        }
        if (
          file.exists(file.path(ns_path, "R", "module-base.R")) &&
            rlang::is_installed("pkgload")
        ) {
          pkgload::load_all(ns_path, quiet = TRUE)
        } else {
          loadNamespace("dsprrr")
        }
        started_at <- Sys.time()
        events <- list()
        forward <- function() {
          branch$forward(
            branch_in,
            .llm = branch_llm,
            trace = FALSE,
            .cache = cache
          )
        }
        run_branch <- function() {
          if (is.null(branch_scoped_lm)) {
            forward()
          } else {
            dsprrr::with_lm(branch_scoped_lm, forward())
          }
        }
        res <- tryCatch(
          if (collect_events) {
            recorder <- dsprrr::lifecycle_listener(
              function(event) {
                events[[length(events) + 1L]] <<- event
              },
              include_payloads = include_payloads
            )
            dsprrr::with_lifecycle_listener(recorder, run_branch())
          } else {
            run_branch()
          },
          error = function(e) e
        )
        ended_at <- Sys.time()
        if (inherits(res, "condition")) {
          return(list(
            ok = FALSE,
            events = events,
            error = conditionMessage(res),
            started_at = started_at,
            ended_at = ended_at
          ))
        }
        metadata <- res$metadata[[1L]]
        list(
          ok = TRUE,
          events = events,
          output = res$output[[1L]],
          metadata = if (is.null(metadata)) list() else metadata,
          started_at = started_at,
          ended_at = ended_at
        )
      }

      # Keep caller callbacks and the coordinator's task handles out of the job.
      environment(worker_fn) <- baseenv()

      profile <- new_dsprrr_mirai_profile()
      tasks <- vector("list", n_branches)
      deadline <- if (is.finite(concurrency$total_timeout)) {
        concurrency_elapsed() + concurrency$total_timeout
      } else {
        Inf
      }
      start_dsprrr_mirai_profile(
        profile,
        workers = n_workers,
        deadline = deadline
      )
      on.exit(
        shutdown_dsprrr_mirai_profile(
          profile = profile,
          tasks = Filter(Negate(is.null), tasks),
          strict = FALSE
        ),
        add = TRUE
      )

      raw_results <- vector("list", n_branches)
      branch_status <- rep("pending", n_branches)
      next_index <- 1L
      active <- integer()
      error_count <- 0L
      stop_scheduling <- FALSE

      is_raw_ok <- function(raw) {
        is_mirai_err <- mirai::is_mirai_error(raw) || mirai::is_error_value(raw)
        !is_mirai_err && is.list(raw) && isTRUE(raw$ok)
      }

      launch_available <- function() {
        while (
          !stop_scheduling &&
            length(active) < n_workers &&
            next_index <= n_branches
        ) {
          remaining <- deadline - concurrency_elapsed()
          if (is.finite(deadline) && remaining <= 0) {
            break
          }
          idx <- next_index
          next_index <<- next_index + 1L
          branch <- chat_plan$branches[[idx]]
          branch_in <- parallel_branch_inputs(branch, inputs)
          iter_timeout <- if (is.finite(deadline)) {
            min(concurrency$task_timeout, max(0.001, remaining))
          } else {
            concurrency$task_timeout
          }
          limit <- mirai_time_limit(iter_timeout)
          tasks[[idx]] <<- mirai::mirai(
            .expr = worker_fn(
              branch,
              branch_in,
              branch_llm,
              branch_scoped_lm,
              cache,
              ns_path,
              collect_events,
              include_payloads,
              expires_at
            ),
            .args = list(
              worker_fn = worker_fn,
              branch = branch,
              branch_in = branch_in,
              branch_llm = branch_llms[[idx]],
              branch_scoped_lm = branch_scoped_lms[[idx]],
              cache = cache,
              ns_path = namespace_path,
              collect_events = collect_events,
              include_payloads = include_payloads,
              expires_at = limit$expires_at
            ),
            .timeout = limit$ms,
            .compute = profile
          )
          active <<- c(active, idx)
        }
      }

      launch_available()

      while (length(active) > 0L) {
        if (is.finite(deadline) && concurrency_elapsed() >= deadline) {
          queued <- if (next_index <= n_branches) {
            seq.int(next_index, n_branches)
          } else {
            integer()
          }
          for (idx in active) {
            tryCatch(mirai::stop_mirai(tasks[[idx]]), error = function(e) NULL)
          }
          branch_status[c(active, queued)] <- "timed_out"
          active <- integer()
          next_index <- n_branches + 1L
          break
        }
        resolved <- active[
          !vapply(
            tasks[active],
            mirai::unresolved,
            logical(1)
          )
        ]
        if (length(resolved) == 0L) {
          Sys.sleep(0.005)
          next
        }
        for (idx in resolved) {
          raw <- tasks[[idx]]$data
          raw_results[idx] <- list(raw)
          branch_status[[idx]] <- "done"
          if (!is_raw_ok(raw)) {
            error_count <- error_count + 1L
          }
        }
        active <- setdiff(active, resolved)

        if (
          !stop_scheduling &&
            concurrency_error_budget_reached(
              error_count,
              concurrency$max_errors
            )
        ) {
          stop_scheduling <- TRUE
          queued <- if (next_index <= n_branches) {
            seq.int(next_index, n_branches)
          } else {
            integer()
          }
          if (isTRUE(concurrency$cancel)) {
            for (idx in active) {
              tryCatch(
                mirai::stop_mirai(tasks[[idx]]),
                error = function(e) NULL
              )
            }
            cancelled <- c(active, queued)
            active <- integer()
          } else {
            cancelled <- queued
          }
          branch_status[cancelled] <- "cancelled"
          next_index <- n_branches + 1L
        }

        launch_available()
      }

      if (next_index <= n_branches) {
        branch_status[seq.int(next_index, n_branches)] <- "timed_out"
      }

      outputs <- stats::setNames(vector("list", n_branches), branch_names)
      metadata <- stats::setNames(vector("list", n_branches), branch_names)
      chats <- stats::setNames(vector("list", n_branches), branch_names)
      errors <- stats::setNames(character(n_branches), branch_names)

      # When on_error = "error", report a root-cause branch failure before any
      # branch that was merely cancelled after hitting the error budget.
      process_order <- if (identical(self$on_error, "error")) {
        c(
          which(branch_status != "cancelled"),
          which(branch_status == "cancelled")
        )
      } else {
        seq_len(n_branches)
      }

      for (i in process_order) {
        name <- branch_names[[i]]
        st <- branch_status[[i]]
        if (identical(st, "timed_out")) {
          is_mirai_err <- FALSE
          raw <- list(
            ok = FALSE,
            error = paste0(
              "Parallel branch '",
              name,
              "' did not finish before the total timeout of ",
              concurrency$total_timeout,
              " seconds"
            )
          )
          ok <- FALSE
        } else if (identical(st, "cancelled")) {
          is_mirai_err <- FALSE
          raw <- list(
            ok = FALSE,
            error = paste0(
              "Parallel branch '",
              name,
              "' was cancelled because the error budget (",
              concurrency$max_errors,
              ") was reached"
            )
          )
          ok <- FALSE
        } else {
          raw <- raw_results[[i]]
          is_mirai_err <- mirai::is_mirai_error(raw) ||
            mirai::is_error_value(raw)
          ok <- !is_mirai_err && is.list(raw) && isTRUE(raw$ok)
        }

        if (collect_events) {
          cid <- next_lifecycle_id("call")
          attrs <- list(
            parallel = TRUE,
            backend = "mirai",
            branch = name,
            step = as.integer(i),
            n_steps = as.integer(n_branches)
          )
          record <- if (is.list(raw) && !is_mirai_err) raw else list()
          lifecycle_emit(
            component_kind = "pipeline_step",
            component_name = name,
            phase = "start",
            status = "running",
            call_id = cid,
            timestamp = record$started_at %||% Sys.time(),
            attributes = attrs,
            listeners = listeners
          )
          parallel_replay_events(record$events, cid, listeners)
        }

        if (!ok) {
          err_msg <- if (is_mirai_err) {
            as.character(raw)
          } else if (is.list(raw) && !is.null(raw$error)) {
            as.character(raw$error)
          } else {
            "Parallel mirai branch worker failed"
          }
          if (collect_events) {
            lifecycle_emit(
              component_kind = "pipeline_step",
              component_name = name,
              phase = "error",
              status = "error",
              call_id = cid,
              error = err_msg,
              timestamp = record$ended_at %||% Sys.time(),
              attributes = attrs,
              listeners = listeners
            )
          }
          if (identical(self$on_error, "error")) {
            cli::cli_abort(
              c(
                "Parallel branch {.field {name}} failed",
                "x" = "{err_msg}"
              ),
              class = "dsprrr_parallel_branch_error",
              branch = name
            )
          }
          cli::cli_warn(
            c(
              "Parallel branch {.field {name}} failed in mirai worker",
              "x" = "{err_msg}",
              "i" = "Returning {.code NULL} for branch {.field {name}} because {.code .on_error = \"null\"}."
            ),
            class = "dsprrr_parallel_branch_warning"
          )
          errors[[i]] <- err_msg
          outputs[i] <- list(NULL)
          metadata[[i]] <- if (identical(st, "cancelled")) {
            list(
              error = err_msg,
              cancelled = TRUE,
              cancellation_reason = "max_errors",
              backend = "mirai"
            )
          } else if (identical(st, "timed_out")) {
            list(
              error = err_msg,
              cancelled = TRUE,
              cancellation_reason = "total_timeout",
              backend = "mirai"
            )
          } else {
            list(error = err_msg, backend = "mirai")
          }
        } else {
          outputs[i] <- list(raw$output)
          metadata[[i]] <- raw$metadata
          if (collect_events) {
            lifecycle_emit(
              component_kind = "pipeline_step",
              component_name = name,
              phase = "end",
              status = "ok",
              call_id = cid,
              timestamp = raw$ended_at,
              duration_ms = as.numeric(difftime(
                raw$ended_at,
                raw$started_at,
                units = "secs"
              )) *
                1000,
              usage = lifecycle_build_usage(metadata = raw$metadata),
              attributes = attrs,
              payload = list(output = raw$output),
              listeners = listeners
            )
          }
        }
      }

      list(
        outputs = outputs,
        metadata = metadata,
        chats = chats,
        errors = errors
      )
    }
  )
)

#' Run heterogeneous modules in parallel on the same input
#'
#' @description
#' `parallel()` combines two or more modules (possibly with different output
#' signatures or module types) into a single `ParallelModule` that fans one
#' input out to every branch and collects the results into a named list (or a
#' custom `.combine` output). Like [pipeline()] and [ensemble()], a
#' `ParallelModule` composes with `%>>%`, participates in [module_graph()],
#' saves and reloads with [save_program()] / [load_program()], and emits
#' nested lifecycle and OpenTelemetry spans.
#'
#' @details
#' ## Collection inputs
#'
#' A collection can represent a single example. For instance, a Flex branch
#' with an array input receives the entire array, even when it is empty.
#' Both [run()] and [run_async()] preserve these inputs.
#'
#' ## Concurrency
#'
#' - `run(par_mod, ...)`: executes branches sequentially by default, using
#'   isolated cloned Chats when a shared `.llm` is supplied.
#' - `run(par_mod, ..., .concurrency = concurrency_control(backend = "mirai"))`:
#'   dispatches branches concurrently across local `mirai` workers. The parent
#'   process delivers nested lifecycle events in branch order after the workers
#'   return. Workers omit payloads unless a listener requests them and apply
#'   default redaction before returning them to the parent.
#' - `run_async(par_mod, ...)`: launches all branches concurrently on the
#'   `promises` event loop via `promises::promise_all()`, combining async
#'   prediction / ReAct / nested parallel branches with synchronous callable
#'   branches seamlessly.
#'
#' ## Pipeline composition
#'
#' With `.combine = NULL` (the default), `parallel()` produces a named list
#' whose fields match the branch names, so it can fan out and fan back into a
#' downstream synthesis step with `%>>%`:
#' `parallel(sentiment = sent_mod, summary = sum_mod) %>>% synthesize_mod`.
#'
#' @param ... Named or unnamed Module objects to run as branches. Cannot be
#'   combined with `.modules`.
#' @param .modules Optional list of Module objects as an alternative to `...`.
#' @param .combine Optional function taking the named list of branch outputs
#'   and returning a combined output. When `NULL` (default), returns the named
#'   list directly.
#' @param .on_error Behavior when a branch fails: `"error"` (the default)
#'   aborts with class `dsprrr_parallel_branch_error`; `"null"` warns, stores
#'   `NULL` for that branch, and returns the remaining branch outputs.
#' @param .output_type Optional ellmer output type overriding the inferred
#'   output schema when `.combine` is provided.
#' @param .config Optional list of module configuration parameters.
#' @param .chat Optional default ellmer Chat object for branches that do not
#'   carry their own Chat.
#'
#' @return A `ParallelModule` R6 object.
#' @export
#' @family composition
#' @examples
#' upper <- module_fn("text -> upper", function(text) list(upper = toupper(text)))
#' nchars <- module_fn("text -> n: integer", function(text) list(n = nchar(text)))
#'
#' both <- parallel(upper = upper, length = nchars)
#' run(both, text = "hello")
#'
#' # Fan-out into a downstream synthesis step
#' summarize <- module_fn(
#'   "upper, length -> report",
#'   function(upper, length) list(report = paste0(upper$upper, " (", length$n, ")"))
#' )
#' run(both %>>% summarize, text = "hello")
parallel <- function(
  ...,
  .modules = NULL,
  .combine = NULL,
  .on_error = c("error", "null"),
  .output_type = NULL,
  .config = list(),
  .chat = NULL
) {
  dots <- rlang::list2(...)
  if (length(dots) > 0L && !is.null(.modules)) {
    cli::cli_abort(
      "Supply branches via {.arg ...} or {.arg .modules}, not both"
    )
  }
  modules <- if (!is.null(.modules)) .modules else dots
  on_error <- rlang::arg_match(.on_error)

  ParallelModule$new(
    modules = modules,
    combine_fn = .combine,
    on_error = on_error,
    output_type = .output_type,
    config = .config,
    chat = .chat
  )
}

#' Asynchronous concurrent execution for ParallelModule
#' @noRd
parallel_run_async <- function(
  module,
  inputs,
  llm = NULL,
  return_format = "simple",
  trace_fields = NULL,
  cache = NULL
) {
  rlang::check_installed("promises", reason = "for asynchronous execution")

  invocation_context <- capture_async_execution_context(
    trace_fields,
    module = module
  )
  started_at <- Sys.time()
  n_branches <- length(module$modules)
  branch_names <- names(module$modules)
  chat_plan <- parallel_resolve_branch_chat_plan(
    module$modules,
    llm = llm,
    module_chat = module$chat,
    isolate_default = TRUE
  )
  branch_modules <- chat_plan$branches
  branch_chats <- chat_plan$explicit
  branch_scoped_lms <- chat_plan$scoped_lm

  module_span <- with_dsprrr_context_sync(
    invocation_context,
    lifecycle_start_span(
      component_kind = "module",
      component_name = class(module)[1L],
      attributes = list(
        module_class = class(module)[1L],
        return_format = return_format,
        backend = "async",
        n_branches = as.integer(n_branches)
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

  launch_branch <- function(i) {
    name <- branch_names[[i]]
    orig_branch <- module$modules[[i]]
    branch <- branch_modules[[i]]
    branch_in <- parallel_branch_inputs(branch, inputs)
    branch_chat <- branch_chats[[i]]
    branch_scoped_lm <- branch_scoped_lms[[i]]

    step_span <- lifecycle_start_span(
      component_kind = "pipeline_step",
      component_name = name,
      attributes = list(
        parallel = TRUE,
        backend = "async",
        branch = name,
        step = as.integer(i),
        n_steps = as.integer(n_branches),
        module_class = class(orig_branch)[1L]
      ),
      payload = list(inputs = branch_in),
      module = orig_branch,
      parent_id = module_span$call_id,
      listeners = module_span$listeners
    )

    branch_ctx <- invocation_context
    branch_ctx$lifecycle_call_id <- step_span$call_id
    branch_listeners <- active_lifecycle_listeners(
      module = orig_branch,
      extra = module_span$listeners
    )
    if (length(branch_listeners) > 0L) {
      branch_ctx$lifecycle_listeners <- branch_listeners
    }
    if (!is.null(branch_scoped_lm)) {
      branch_ctx$scoped_lm <- branch_scoped_lm
    }

    branch_promise <- with_dsprrr_context(branch_ctx, {
      tryCatch(
        {
          if (
            direct_provider_async_supported(branch) ||
              inherits(branch, c("ReactModule", "ParallelModule"))
          ) {
            do.call(
              run_async,
              c(
                list(module = branch),
                branch_in,
                list(
                  .llm = branch_chat,
                  .return_format = "structured",
                  .trace_context = trace_fields$trace_context %||% list(),
                  .cache = cache
                )
              )
            )
          } else {
            res <- branch$forward(
              branch_in,
              .llm = branch_chat,
              trace = FALSE,
              .cache = cache
            )
            promises::promise_resolve(structure(
              list(
                output = res$output[[1L]],
                chat = res$chat[[1L]],
                metadata = res$metadata[[1L]] %||% list()
              ),
              class = "dsprrr_result"
            ))
          }
        },
        error = function(e) promises::promise_reject(e)
      )
    })

    promises::then(
      branch_promise,
      onFulfilled = function(res) {
        with_dsprrr_context_sync(branch_ctx, {
          lifecycle_end_span(
            step_span,
            usage = lifecycle_build_usage(
              metadata = res$metadata,
              chat = res$chat
            ),
            payload = list(output = res$output)
          )
          list(
            ok = TRUE,
            output = res$output,
            metadata = res$metadata %||% list(),
            chat = res$chat,
            error = ""
          )
        })
      },
      onRejected = function(err) {
        with_dsprrr_context_sync(branch_ctx, {
          lifecycle_error_span(step_span, error = err)
          if (identical(module$on_error, "error")) {
            cli::cli_abort(
              c(
                "Parallel branch {.field {name}} failed",
                "x" = "{conditionMessage(err)}"
              ),
              class = "dsprrr_parallel_branch_error",
              branch = name,
              parent = err
            )
          }
          cli::cli_warn(
            c(
              "Parallel branch {.field {name}} ({.cls {class(branch)[1L]}}) failed",
              "x" = "{conditionMessage(err)}",
              "i" = "Returning {.code NULL} for branch {.field {name}} because {.code .on_error = \"null\"}."
            ),
            class = "dsprrr_parallel_branch_warning"
          )
          list(
            ok = FALSE,
            output = NULL,
            metadata = list(error = conditionMessage(err)),
            chat = NULL,
            error = conditionMessage(err)
          )
        })
      }
    )
  }

  branch_promises <- stats::setNames(
    with_dsprrr_context_sync(
      invocation_context,
      lapply(seq_len(n_branches), launch_branch)
    ),
    branch_names
  )

  result_promise <- with_dsprrr_context(
    invocation_context,
    promises::then(
      promises::promise_all(.list = branch_promises),
      onFulfilled = function(settled) {
        with_dsprrr_context_sync(invocation_context, {
          branch_outputs <- lapply(settled, `[[`, "output")
          branch_metadata <- lapply(settled, `[[`, "metadata")
          branch_chats <- lapply(settled, `[[`, "chat")
          branch_errors <- vapply(settled, `[[`, character(1), "error")
          n_errors <- sum(nzchar(branch_errors))

          final_output <- if (is.null(module$combine_fn)) {
            branch_outputs
          } else {
            tryCatch(
              module$combine_fn(branch_outputs),
              error = function(e) {
                cli::cli_abort(
                  c(
                    "Combiner function failed in ParallelModule",
                    "x" = "{conditionMessage(e)}"
                  ),
                  class = "dsprrr_parallel_combine_error",
                  parent = e
                )
              }
            )
          }

          ended_at <- Sys.time()
          latency_ms <- as.numeric(difftime(
            ended_at,
            started_at,
            units = "secs"
          )) *
            1000
          ok_metadata <- branch_metadata[!nzchar(branch_errors)]
          usage <- aggregate_module_usage_metadata(
            ok_metadata,
            unknown_attempt = n_errors > 0L
          )
          aggregated_metadata <- list(
            timestamp = ended_at,
            n_branches = n_branches,
            n_succeeded = n_branches - n_errors,
            n_errors = n_errors,
            branch_names = branch_names,
            branch_errors = branch_errors,
            branch_metadata = branch_metadata,
            backend = "async",
            input_tokens = usage$input_tokens,
            output_tokens = usage$output_tokens,
            cached_input_tokens = usage$cached_input_tokens,
            total_tokens = usage$total_tokens,
            provider_calls = usage$provider_calls,
            cost = usage$cost,
            latency_ms = latency_ms
          )

          module$state$branch_results <- list(
            outputs = branch_outputs,
            metadata = branch_metadata,
            errors = branch_errors
          )
          trace_entry <- list(
            timestamp = ended_at,
            inputs = inputs,
            output = final_output,
            branch_outputs = branch_outputs,
            branch_metadata = branch_metadata,
            branch_errors = branch_errors,
            metadata = aggregated_metadata,
            tokens = usage[token_usage_fields],
            cost = usage$cost
          )
          module$state$traces <- append(module$state$traces, list(trace_entry))

          lifecycle_end_span(
            module_span,
            usage = lifecycle_build_usage(metadata = aggregated_metadata),
            payload = list(output = final_output)
          )

          if (identical(return_format, "simple")) {
            final_output
          } else {
            last_chat <- NULL
            for (ch in rev(branch_chats)) {
              if (!is.null(ch)) {
                last_chat <- ch
                break
              }
            }
            trace_context_annotate_result(
              structure(
                list(
                  output = final_output,
                  chat = last_chat,
                  metadata = aggregated_metadata
                ),
                class = "dsprrr_result"
              ),
              fields = trace_fields
            )
          }
        })
      },
      onRejected = function(err) {
        with_dsprrr_context_sync(invocation_context, {
          lifecycle_error_span(module_span, error = err)
          rlang::cnd_signal(err)
        })
      }
    )
  )

  attr(result_promise, "dsprrr_trace_context") <- trace_fields
  result_promise
}
