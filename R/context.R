# Task-local execution context ---------------------------------------------

# Promise callbacks can restore an outer binding after a suspended coroutine
# has opened a local scope. Keep the original nesting order on resumption.
next_context_order <- function() {
  .dsprrr_env$context_order <- (.dsprrr_env$context_order %||% 0) + 1
  .dsprrr_env$context_order
}

#' Push a task-local context frame onto the active stack
#' @noRd
dsprrr_context_push <- function(
  fields,
  owner = NULL,
  order = next_context_order()
) {
  token <- new.env(parent = emptyenv())
  stack <- .dsprrr_env$context_stack %||% list()
  .dsprrr_env$context_stack <- c(
    stack,
    list(list(id = token, fields = fields, owner = owner, order = order))
  )
  token
}

#' Pop a specific task-local context frame by token
#'
#' Removes only the matching frame from the top down so out-of-order unwinds
#' never clobber sibling frames.
#' @noRd
dsprrr_context_pop <- function(token) {
  stack <- .dsprrr_env$context_stack %||% list()
  n <- length(stack)
  if (n == 0L) {
    return(invisible(FALSE))
  }
  for (i in seq.int(n, 1L, by = -1L)) {
    if (identical(stack[[i]]$id, token)) {
      .dsprrr_env$context_stack <- stack[-i]
      return(invisible(TRUE))
    }
  }
  invisible(FALSE)
}

dsprrr_context_visible_stack <- function() {
  stack <- .dsprrr_env$context_stack %||% list()
  local <- vapply(stack, \(frame) !is.null(frame$owner), logical(1))
  if (!any(local)) {
    return(stack)
  }

  # A coroutine keeps its frame until it finishes, but that frame only
  # appears on the call stack while the coroutine is running.
  frames <- sys.frames()
  visible <- !local
  for (i in which(local)) {
    owner <- stack[[i]]$owner
    visible[[i]] <- identical(owner, globalenv()) ||
      any(vapply(frames, identical, logical(1), y = owner))
  }
  stack <- stack[visible]
  stack[order(vapply(stack, \(frame) frame$order, numeric(1)))]
}

#' Test whether a field is bound on the active context stack
#' @noRd
dsprrr_context_has <- function(name) {
  stack <- dsprrr_context_visible_stack()
  n <- length(stack)
  if (n == 0L) {
    return(FALSE)
  }
  for (i in seq.int(n, 1L, by = -1L)) {
    if (name %in% names(stack[[i]]$fields)) {
      return(TRUE)
    }
  }
  FALSE
}

#' Read the innermost bound value of a field on the active context stack
#' @noRd
dsprrr_context_get <- function(name, default = NULL) {
  stack <- dsprrr_context_visible_stack()
  n <- length(stack)
  if (n == 0L) {
    return(default)
  }
  for (i in seq.int(n, 1L, by = -1L)) {
    fields <- stack[[i]]$fields
    if (name %in% names(fields)) {
      return(fields[[name]])
    }
  }
  default
}

#' Snapshot all active task-local context fields
#' @noRd
dsprrr_context_snapshot <- function() {
  stack <- dsprrr_context_visible_stack()
  snapshot <- list()
  for (frame in stack) {
    fields <- frame$fields
    for (name in names(fields)) {
      snapshot[name] <- list(fields[[name]])
    }
  }
  snapshot
}

#' Evaluate an expression synchronously with task-local context bindings
#' @noRd
with_dsprrr_context_sync <- function(
  fields,
  expr,
  order = next_context_order()
) {
  token <- dsprrr_context_push(fields, order = order)
  on.exit(dsprrr_context_pop(token), add = TRUE)
  expr
}

#' Bind task-local context fields until an environment exits
#' @noRd
local_dsprrr_context <- function(fields, .env = parent.frame()) {
  token <- dsprrr_context_push(fields, owner = .env)
  withr::defer(dsprrr_context_pop(token), envir = .env)
  invisible(token)
}

#' Construct a promises domain that preserves task-local context bindings
#' @noRd
new_dsprrr_context_domain <- function(fields) {
  force(fields)
  order <- next_context_order()
  wrap_callback <- function(callback) {
    force(callback)
    function(...) {
      with_dsprrr_context_sync(fields, callback(...), order = order)
    }
  }

  domain_args <- list(
    wrapSync = function(expr) {
      with_dsprrr_context_sync(fields, expr, order = order)
    },
    wrapOnFulfilled = wrap_callback,
    wrapOnRejected = wrap_callback
  )
  if ("wrapOnFinally" %in% names(formals(promises::new_promise_domain))) {
    domain_args$wrapOnFinally <- wrap_callback
  }

  do.call(promises::new_promise_domain, domain_args)
}

#' Evaluate an expression with task-local context across sync and async work
#' @noRd
with_dsprrr_context <- function(fields, expr) {
  if (rlang::is_installed("promises")) {
    domain <- new_dsprrr_context_domain(fields)
    promises::with_promise_domain(domain, expr)
  } else {
    with_dsprrr_context_sync(fields, expr)
  }
}

# Prompt history stores ----------------------------------------------------

#' Validate a prompt history ring-buffer limit
#' @noRd
validate_prompt_history_max <- function(
  max_entries,
  arg = "max_entries",
  call = rlang::caller_env()
) {
  if (is.null(max_entries)) {
    return(NULL)
  }
  valid <- is.numeric(max_entries) &&
    length(max_entries) == 1L &&
    !is.na(max_entries) &&
    is.finite(max_entries) &&
    max_entries >= 1 &&
    max_entries == floor(max_entries)
  if (!valid) {
    cli::cli_abort(
      "{.arg {arg}} must be a single positive whole number or {.code NULL}",
      call = call
    )
  }
  as.integer(max_entries)
}

#' Create an isolated prompt history store
#' @noRd
new_prompt_history_store <- function(max_entries = NULL) {
  store <- new.env(parent = emptyenv())
  store$prompt_history <- list()
  store$prompt_history_generation <- 0
  store$prompt_history_max <- max_entries
  store
}

#' Resolve a per-session prompt history store when inside a Shiny session
#' @noRd
shiny_session_history_store <- function() {
  if (!isNamespaceLoaded("shiny")) {
    return(NULL)
  }
  session <- tryCatch(
    shiny::getDefaultReactiveDomain(),
    error = function(e) NULL
  )
  if (is.null(session)) {
    return(NULL)
  }
  root <- if (is.function(session$rootScope)) {
    tryCatch(session$rootScope(), error = function(e) session)
  } else {
    session
  }
  user_data <- tryCatch(root$userData, error = function(e) NULL)
  if (!is.environment(user_data)) {
    return(NULL)
  }
  store <- user_data$.dsprrr_prompt_history
  if (!is.environment(store)) {
    store <- new_prompt_history_store()
    user_data$.dsprrr_prompt_history <- store
  }
  store
}

#' Resolve the active prompt history store for the current task
#' @noRd
active_prompt_history_store <- function() {
  if (dsprrr_context_has("prompt_history_store")) {
    scoped <- dsprrr_context_get("prompt_history_store")
    if (is.environment(scoped)) {
      return(scoped)
    }
    return(.dsprrr_env)
  }
  shiny_store <- shiny_session_history_store()
  if (is.environment(shiny_store)) {
    return(shiny_store)
  }
  .dsprrr_env
}

#' Resolve the effective maximum entries for a prompt history store
#' @noRd
prompt_history_limit <- function(store = active_prompt_history_store()) {
  if (
    !identical(store, .dsprrr_env) &&
      !is.null(store$prompt_history_max)
  ) {
    return(store$prompt_history_max)
  }
  getOption(
    "dsprrr.prompt_history_max",
    default = .dsprrr_env$prompt_history_max %||% 100L
  )
}

#' Capture task-local execution context for an asynchronous invocation
#' @noRd
capture_async_execution_context <- function(
  trace_fields = NULL,
  module = NULL
) {
  ctx <- dsprrr_context_snapshot()
  ctx$prompt_history_store <- active_prompt_history_store()
  if (!dsprrr_context_has("scoped_lm") && !is.null(.dsprrr_env$scoped_lm)) {
    ctx$scoped_lm <- .dsprrr_env$scoped_lm
  }
  if (!is.null(trace_fields)) {
    ctx$trace_context <- trace_fields$trace_context
    ctx$trace_program_artifact_id <- trace_fields$program_artifact_id
  }
  listeners <- active_lifecycle_listeners(module = module)
  if (length(listeners) > 0L) {
    ctx$lifecycle_listeners <- listeners
  }
  call_id <- current_lifecycle_call_id()
  if (!is.na(call_id)) {
    ctx$lifecycle_call_id <- call_id
  }
  ctx
}

#' Scope prompt history to a block of code or function
#'
#' @description
#' `with_prompt_history()` evaluates `code` with an isolated task-local prompt
#' history store so [get_last_prompt()], [inspect_history()], [session_cost()],
#' and [clear_prompt_history()] record and inspect only calls made within that
#' task. `local_prompt_history()` does the same until the calling function
#' exits.
#'
#' @details
#' When the `promises` package is installed, `with_prompt_history()` installs a
#' promise domain so asynchronous continuations (`promises::then()`,
#' `coro::async()`, [run_async()]) retain their own history store without
#' cross-talk between concurrent tasks. Inside Shiny reactive contexts, dsprrr
#' also isolates prompt history per Shiny session automatically when no
#' explicit scope is active.
#'
#' For concurrent async workflows, prefer `with_prompt_history()`, which
#' suspends and restores the scope across promise callbacks.
#' `local_prompt_history()` follows its calling frame. While a coroutine is
#' suspended, other tasks cannot see its local store. A [run_async()] call
#' captures the active store for its own completion.
#'
#' @param code Code to evaluate with an isolated prompt history store.
#' @param max_entries Optional positive integer limit for entries retained in
#'   this task's prompt history. `NULL` (the default) follows
#'   `options(dsprrr.prompt_history_max = )` (default 100).
#'
#' @return `with_prompt_history()` returns the value of `code`.
#'   `local_prompt_history()` returns `NULL` invisibly.
#'
#' @export
#' @family inspection
#' @examples
#' with_prompt_history({
#'   inspect_history()
#' })
with_prompt_history <- function(code, max_entries = NULL) {
  max_entries <- validate_prompt_history_max(max_entries)
  store <- new_prompt_history_store(max_entries = max_entries)
  with_dsprrr_context(list(prompt_history_store = store), code)
}

#' @rdname with_prompt_history
#' @param .env The environment whose exit ends the scope: by default, the
#'   function that calls `local_prompt_history()` (cleanup uses
#'   [withr::defer()]).
#' @export
local_prompt_history <- function(.env = parent.frame(), max_entries = NULL) {
  max_entries <- validate_prompt_history_max(max_entries)
  store <- new_prompt_history_store(max_entries = max_entries)
  local_dsprrr_context(list(prompt_history_store = store), .env = .env)
  invisible(NULL)
}
