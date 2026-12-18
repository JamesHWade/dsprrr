# Unified lifecycle event protocol -----------------------------------------

LIFECYCLE_COMPONENT_KINDS <- c(
  "module",
  "pipeline_step",
  "provider",
  "tool",
  "cache",
  "evaluation",
  "evaluation_epoch",
  "evaluation_example",
  "optimizer",
  "optimizer_trial",
  "stream"
)

LIFECYCLE_PHASES <- c("start", "end", "error", "event")

#' Create a lifecycle event listener
#'
#' @description
#' `lifecycle_listener()` builds a callback handler for dsprrr's unified
#' lifecycle event protocol, covering module runs, pipeline steps, provider
#' calls, tool invocations, cache activity, evaluation runs/epochs/examples,
#' optimizer compilations/trials, and streaming status events.
#'
#' Attach listeners to a block of code with [with_lifecycle_listener()] or
#' [local_lifecycle_listener()], or to a single module instance with
#' `module$add_listener()`.
#'
#' @details
#' ## Event schema
#'
#' Each event passed to `callback` is a list of class `dsprrr_lifecycle_event`
#' with stable fields:
#' - `schema_version`: integer schema version (currently `1L`).
#' - `event_id`: unique character identifier for this event.
#' - `call_id`: character identifier shared by the `"start"`, `"event"`, and
#'   `"end"` / `"error"` events of one operation.
#' - `parent_id`: `call_id` of the enclosing operation, or `NA_character_` at
#'   the root. Preserved across synchronous, asynchronous (`promises`), and
#'   parallel execution.
#' - `component_kind`: one of `"module"`, `"pipeline_step"`, `"provider"`,
#'   `"tool"`, `"cache"`, `"evaluation"`, `"evaluation_epoch"`,
#'   `"evaluation_example"`, `"optimizer"`, `"optimizer_trial"`, or `"stream"`.
#' - `component_name`: human-readable name (module class, step name, tool name,
#'   optimizer class, etc.).
#' - `phase`: `"start"`, `"end"`, `"error"`, or `"event"`.
#' - `timestamp`: `POSIXct` timestamp when the event was recorded.
#' - `duration_ms`: elapsed milliseconds on `"end"` / `"error"`, or `NA_real_`
#'   on `"start"` / `"event"`.
#' - `status`: `"running"`, `"ok"`, `"error"`, `"interrupted"`, or a
#'   component-specific point status (e.g. `"hit"`, `"miss"`, `"store"`,
#'   `"bypass"` for cache events).
#' - `error`: `NULL`, or `list(message, class)` with a generic message and
#'   the original error classes. The caller still receives the original error.
#' - `usage`: safe usage metadata list (`tokens_in`, `tokens_out`,
#'   `cached_tokens`, `cost`, `model`, `provider`, `cache_status`,
#'   `provider_calls`), or `NULL`.
#' - `attributes`: non-sensitive structured metadata for the event.
#' - `payload`: `NULL` unless `include_payloads = TRUE`, in which case prompts,
#'   inputs, tool arguments, outputs, and error details (`error_message`) pass
#'   through `redact`. The default redactor removes credential-like keys and
#'   token patterns and truncates long strings.
#'
#' ## Error isolation
#'
#' Errors raised inside `callback` or `redact` emit a warning of class
#' `dsprrr_lifecycle_listener_warning` and never alter the execution result or
#' prevent other listeners from running.
#'
#' @param callback A function taking one argument (a `dsprrr_lifecycle_event`).
#' @param components Optional character vector restricting which
#'   `component_kind` values trigger `callback`. `NULL` (default) receives all
#'   component kinds.
#' @param phases Optional character vector restricting which `phase` values
#'   trigger `callback` (`"start"`, `"end"`, `"error"`, `"event"`). `NULL`
#'   (default) receives all phases.
#' @param include_payloads Logical scalar. When `FALSE` (the default), prompts,
#'   inputs, and outputs are omitted (`event$payload` is `NULL`). Set to `TRUE`
#'   to opt in to redacted payloads.
#' @param redact Optional function `function(value, field, event)` used to
#'   redact payloads when `include_payloads = TRUE`. Defaults to dsprrr's
#'   built-in redactor, which strips credential-like keys and secret token
#'   patterns and truncates long values.
#' @param name Optional single non-empty character label for diagnostics.
#'
#' @return An object of class `dsprrr_lifecycle_listener`.
#' @export
#' @family observability
#' @examples
#' events <- list()
#' collector <- lifecycle_listener(
#'   callback = function(event) {
#'     events[[length(events) + 1L]] <<- event
#'   },
#'   components = c("module", "provider")
#' )
#'
#' mod <- module_fn("text -> reply", function(text) list(reply = toupper(text)))
#' with_lifecycle_listener(collector, run(mod, text = "hello"))
#' vapply(events, function(e) paste(e$component_kind, e$phase, sep = ":"), character(1))
lifecycle_listener <- function(
  callback,
  components = NULL,
  phases = NULL,
  include_payloads = FALSE,
  redact = NULL,
  name = NULL
) {
  if (!is.function(callback)) {
    cli::cli_abort("{.arg callback} must be a function")
  }
  if (!is.null(components)) {
    if (
      !is.character(components) ||
        length(components) == 0L ||
        anyNA(components) ||
        !all(components %in% LIFECYCLE_COMPONENT_KINDS)
    ) {
      invalid <- setdiff(as.character(components), LIFECYCLE_COMPONENT_KINDS)
      cli::cli_abort(c(
        "{.arg components} must contain valid lifecycle component kinds",
        "x" = "Invalid value{?s}: {.val {invalid}}",
        "i" = "Valid kinds: {.val {LIFECYCLE_COMPONENT_KINDS}}"
      ))
    }
    components <- unique(components)
  }
  if (!is.null(phases)) {
    if (
      !is.character(phases) ||
        length(phases) == 0L ||
        anyNA(phases) ||
        !all(phases %in% LIFECYCLE_PHASES)
    ) {
      invalid <- setdiff(as.character(phases), LIFECYCLE_PHASES)
      cli::cli_abort(c(
        "{.arg phases} must contain valid lifecycle phases",
        "x" = "Invalid value{?s}: {.val {invalid}}",
        "i" = "Valid phases: {.val {LIFECYCLE_PHASES}}"
      ))
    }
    phases <- unique(phases)
  }
  if (
    !is.logical(include_payloads) ||
      length(include_payloads) != 1L ||
      is.na(include_payloads)
  ) {
    cli::cli_abort(
      "{.arg include_payloads} must be a single non-missing logical value"
    )
  }
  if (!is.null(redact) && !is.function(redact)) {
    cli::cli_abort("{.arg redact} must be a function or {.code NULL}")
  }
  if (!is.null(name) && (!rlang::is_string(name) || !nzchar(name))) {
    cli::cli_abort(
      "{.arg name} must be a single non-empty string or {.code NULL}"
    )
  }

  structure(
    list(
      id = next_lifecycle_id("lst"),
      name = name,
      callback = callback,
      components = components,
      phases = phases,
      include_payloads = include_payloads,
      redact = redact
    ),
    class = "dsprrr_lifecycle_listener"
  )
}

#' @export
print.dsprrr_lifecycle_listener <- function(x, ...) {
  label <- x$name %||% x$id
  cli::cli_text("<dsprrr_lifecycle_listener: {.val {label}}>")
  comp <- if (is.null(x$components)) {
    "all"
  } else {
    paste(x$components, collapse = ", ")
  }
  ph <- if (is.null(x$phases)) {
    "all"
  } else {
    paste(x$phases, collapse = ", ")
  }
  cli::cli_bullets(c(
    "*" = "Components: {comp}",
    "*" = "Phases: {ph}",
    "*" = "Payloads: {if (isTRUE(x$include_payloads)) 'opt-in (redacted)' else 'omitted'}"
  ))
  invisible(x)
}

#' @export
print.dsprrr_lifecycle_event <- function(x, ...) {
  dur <- if (!is.na(x$duration_ms)) {
    paste0(" (", round(x$duration_ms, 1), "ms)")
  } else {
    ""
  }
  cli::cli_text(
    "<dsprrr_lifecycle_event [{x$component_kind}:{x$phase}] {x$component_name} status={x$status}{dur}>"
  )
  cli::cli_bullets(c(
    "*" = "call_id: {.val {x$call_id}} | parent_id: {.val {x$parent_id}}"
  ))
  invisible(x)
}

#' Scope lifecycle listeners to a block of code or function
#'
#' @description
#' `with_lifecycle_listener()` evaluates `code` with one or more
#' [lifecycle_listener()] handlers active in the task-local execution context.
#' `local_lifecycle_listener()` keeps them active until the calling function
#' returns.
#'
#' @details
#' Listeners are stored in dsprrr's task-local execution context rather than
#' global mutable state. When the `promises` package is installed,
#' `with_lifecycle_listener()` propagates active listeners and parent call IDs
#' across `promises::then()`, `coro::async()`, and [run_async()] callbacks
#' without cross-talk between concurrent tasks.
#'
#' Nested calls compose additively: events are delivered to both outer and
#' inner listeners. Passing plain functions automatically wraps them with
#' `lifecycle_listener()` defaults (payloads omitted).
#'
#' @param listeners A [lifecycle_listener()], a function, or a list of them.
#' @param code Code to evaluate with `listeners` active.
#'
#' @return `with_lifecycle_listener()` returns the value of `code`.
#'   `local_lifecycle_listener()` returns `NULL` invisibly.
#'
#' @export
#' @family observability
#' @examples
#' seen <- character()
#' mod <- module_fn("x -> y", function(x) list(y = x))
#' with_lifecycle_listener(
#'   function(e) {
#'     seen <<- c(seen, paste0(e$component_kind, ":", e$phase))
#'   },
#'   run(mod, x = "hi")
#' )
#' seen
with_lifecycle_listener <- function(listeners, code) {
  normalized <- normalize_lifecycle_listeners(listeners)
  with_dsprrr_context(list(lifecycle_listeners = normalized), code)
}

#' @rdname with_lifecycle_listener
#' @param .env The environment whose exit removes the listeners (cleanup uses
#'   [withr::defer()]).
#' @export
local_lifecycle_listener <- function(listeners, .env = parent.frame()) {
  normalized <- normalize_lifecycle_listeners(listeners)
  local_dsprrr_context(list(lifecycle_listeners = normalized), .env = .env)
  invisible(NULL)
}

#' Adapt lifecycle stream events to a run_stream() status callback
#'
#' @description
#' `lifecycle_stream_status_listener()` wraps a legacy `on_status(event)`
#' callback from [run_stream()] as a [lifecycle_listener()] subscribed to
#' `"stream"` lifecycle events.
#'
#' @param on_status A function receiving a status list with `type`, `step`,
#'   `n_steps`, `module`, and (for field events) `field`.
#'
#' @return A `dsprrr_lifecycle_listener` object.
#' @export
#' @family observability
#' @examples
#' status_events <- list()
#' listener <- lifecycle_stream_status_listener(function(ev) {
#'   status_events[[length(status_events) + 1L]] <<- ev
#' })
#' listener
lifecycle_stream_status_listener <- function(on_status) {
  if (!is.function(on_status)) {
    cli::cli_abort("{.arg on_status} must be a function")
  }
  lifecycle_listener(
    callback = function(event) {
      attrs <- event$attributes %||% list()
      status_payload <- list(
        type = attrs$type %||% event$status,
        step = attrs$step,
        n_steps = attrs$n_steps,
        module = attrs$module %||% event$component_name
      )
      if (!is.null(attrs$field)) {
        status_payload$field <- attrs$field
      }
      on_status(status_payload)
    },
    components = "stream",
    phases = "event",
    include_payloads = FALSE,
    name = "stream_status_adapter"
  )
}

# Internal helpers ---------------------------------------------------------

#' Generate a unique monotonic lifecycle identifier
#' @noRd
next_lifecycle_id <- function(prefix = "lc") {
  seq_val <- (.dsprrr_env$lifecycle_seq %||% 0) + 1
  .dsprrr_env$lifecycle_seq <- seq_val
  paste0(prefix, "_", format(seq_val, scientific = FALSE, trim = TRUE))
}

#' Coerce one listener or callback to a dsprrr_lifecycle_listener
#' @noRd
as_lifecycle_listener <- function(x, arg = "listeners") {
  if (inherits(x, "dsprrr_lifecycle_listener")) {
    return(x)
  }
  if (is.function(x)) {
    return(lifecycle_listener(callback = x))
  }
  cli::cli_abort(c(
    "{.arg {arg}} must be a {.fn lifecycle_listener}, a function, or a list of them",
    "x" = "Got {.cls {class(x)[1L]}}."
  ))
}

#' Normalize a single listener or list of listeners
#' @noRd
normalize_lifecycle_listeners <- function(listeners, arg = "listeners") {
  if (is.null(listeners)) {
    return(list())
  }
  if (
    inherits(listeners, "dsprrr_lifecycle_listener") || is.function(listeners)
  ) {
    return(list(as_lifecycle_listener(listeners, arg = arg)))
  }
  if (!is.list(listeners)) {
    cli::cli_abort(c(
      "{.arg {arg}} must be a {.fn lifecycle_listener}, a function, or a list of them",
      "x" = "Got {.cls {class(listeners)[1L]}}."
    ))
  }
  lapply(listeners, as_lifecycle_listener, arg = arg)
}

#' Read the innermost active lifecycle call ID from the context stack
#' @noRd
current_lifecycle_call_id <- function() {
  val <- dsprrr_context_get("lifecycle_call_id", default = NA_character_)
  if (is.character(val) && length(val) == 1L && !is.na(val) && nzchar(val)) {
    val
  } else {
    NA_character_
  }
}

#' Collect all active scoped and module-instance lifecycle listeners
#'
#' Walks the task-local context stack and appends any instance listeners on
#' `module`, deduplicated by listener `id` while preserving registration order.
#' @noRd
active_lifecycle_listeners <- function(module = NULL, extra = NULL) {
  collected <- list()
  seen_ids <- character()

  add_list <- function(items) {
    if (length(items) == 0L) {
      return(invisible(NULL))
    }
    for (item in items) {
      if (!inherits(item, "dsprrr_lifecycle_listener")) {
        next
      }
      if (!item$id %in% seen_ids) {
        seen_ids <<- c(seen_ids, item$id)
        collected[[length(collected) + 1L]] <<- item
      }
    }
    invisible(NULL)
  }

  stack <- dsprrr_context_visible_stack()
  for (frame in stack) {
    if ("lifecycle_listeners" %in% names(frame$fields)) {
      add_list(frame$fields$lifecycle_listeners)
    }
  }

  if (
    !is.null(module) &&
      inherits(module, "Module") &&
      is.list(module$state) &&
      length(module$state$lifecycle_listeners) > 0L
  ) {
    add_list(module$state$lifecycle_listeners)
  }

  if (length(extra) > 0L) {
    add_list(extra)
  }

  collected
}

#' Fast check for whether any lifecycle listener is active
#' @noRd
has_active_lifecycle_listeners <- function(module = NULL) {
  length(active_lifecycle_listeners(module = module)) > 0L
}

#' Default redactor for opt-in lifecycle payloads
#' @noRd
default_redact_lifecycle_payload <- function(
  value,
  field = NULL,
  event = NULL,
  max_chars = 500L,
  depth = 0L
) {
  if (is.null(value)) {
    return(NULL)
  }
  if (!is.null(field) && artifact_is_secret_name(field)) {
    return("[REDACTED]")
  }
  if (depth > 8L) {
    return("<truncated>")
  }
  if (is.character(value)) {
    scrubbed <- vapply(
      value,
      function(item) {
        if (is.na(item)) {
          return(NA_character_)
        }
        out <- gsub(
          "(sk-[A-Za-z0-9_-]{12,}|ghp_[A-Za-z0-9]{12,}|AKIA[0-9A-Z]{16}|Bearer\\s+[A-Za-z0-9._-]{8,})",
          "[REDACTED]",
          item,
          perl = TRUE
        )
        if (nchar(out, type = "chars", keepNA = FALSE) > max_chars) {
          out <- paste0(substr(out, 1L, max_chars), "...")
        }
        out
      },
      character(1),
      USE.NAMES = FALSE
    )
    if (length(scrubbed) > 20L) {
      scrubbed <- c(scrubbed[seq_len(20L)], "...")
    }
    return(scrubbed)
  }
  if (is.atomic(value)) {
    if (length(value) > 20L) {
      return(value[seq_len(20L)])
    }
    return(value)
  }
  if (is.environment(value) || is.function(value) || S7::S7_inherits(value)) {
    return(paste0("<", class(value)[1L], ">"))
  }
  if (is.data.frame(value)) {
    return(list(
      type = "data.frame",
      nrow = nrow(value),
      ncol = ncol(value),
      cols = names(value)
    ))
  }
  if (is.list(value)) {
    nms <- names(value)
    limit <- min(length(value), 32L)
    out <- vector("list", limit)
    if (!is.null(nms)) {
      names(out) <- nms[seq_len(limit)]
    }
    for (i in seq_len(limit)) {
      key <- if (!is.null(nms) && nzchar(nms[[i]])) nms[[i]] else NULL
      out[i] <- list(default_redact_lifecycle_payload(
        value[[i]],
        field = key,
        event = event,
        max_chars = max_chars,
        depth = depth + 1L
      ))
    }
    return(out)
  }
  paste0("<", class(value)[1L], ">")
}

#' Build canonical safe usage metadata for lifecycle events
#' @noRd
lifecycle_build_usage <- function(
  metadata = NULL,
  chat = NULL,
  tokens_in = NULL,
  tokens_out = NULL,
  cached_tokens = NULL,
  cost = NULL,
  model = NULL,
  provider = NULL,
  cache_status = NULL,
  provider_calls = NULL
) {
  meta <- if (is.list(metadata)) metadata else list()
  usage_meta <- if (is.list(meta$usage)) meta$usage else list()

  scalar_int <- function(val) {
    if (is.null(val) || length(val) != 1L || is.na(val)) {
      return(NA_integer_)
    }
    num <- suppressWarnings(as.numeric(val))
    if (is.na(num) || !is.finite(num)) NA_integer_ else as.integer(num)
  }
  scalar_num <- function(val) {
    if (is.null(val) || length(val) != 1L || is.na(val)) {
      return(NA_real_)
    }
    num <- suppressWarnings(as.numeric(val))
    if (is.na(num) || !is.finite(num)) NA_real_ else num
  }
  scalar_chr <- function(val) {
    if (
      is.null(val) ||
        length(val) != 1L ||
        is.na(val) ||
        !nzchar(as.character(val))
    ) {
      return(NA_character_)
    }
    as.character(val)
  }

  if (is.null(model) && !is.null(chat) && is_ellmer_chat(chat)) {
    model <- tryCatch(chat$get_model(), error = function(e) NULL)
  }
  if (is.null(provider) && !is.null(chat) && is_ellmer_chat(chat)) {
    provider <- tryCatch(detect_provider_name(chat), error = function(e) NULL)
  }

  usage <- list(
    tokens_in = scalar_int(
      tokens_in %||% meta$input_tokens %||% usage_meta$input_tokens
    ),
    tokens_out = scalar_int(
      tokens_out %||% meta$output_tokens %||% usage_meta$output_tokens
    ),
    cached_tokens = scalar_int(
      cached_tokens %||%
        meta$cached_input_tokens %||%
        usage_meta$cached_input_tokens
    ),
    cost = scalar_num(cost %||% meta$cost %||% usage_meta$cost),
    model = scalar_chr(model %||% meta$model),
    provider = scalar_chr(provider %||% meta$provider),
    cache_status = scalar_chr(cache_status %||% meta$cache),
    provider_calls = scalar_int(
      provider_calls %||% meta$provider_calls %||% usage_meta$provider_calls
    )
  )

  has_any <- any(vapply(
    usage,
    function(v) !is.null(v) && length(v) == 1L && !is.na(v),
    logical(1)
  ))
  if (!has_any) {
    return(NULL)
  }
  usage
}

#' Extract normalized metadata from one recorded trace entry
#' @noRd
lifecycle_trace_entry_metadata <- function(trace) {
  if (!is.list(trace)) {
    return(list())
  }
  meta <- if (is.list(trace$metadata)) trace$metadata else list()
  tokens <- if (is.list(trace$tokens)) trace$tokens else list()

  meta$input_tokens <- meta$input_tokens %||%
    tokens$input_tokens %||%
    trace$input_tokens
  meta$output_tokens <- meta$output_tokens %||%
    tokens$output_tokens %||%
    trace$output_tokens
  meta$cached_input_tokens <- meta$cached_input_tokens %||%
    tokens$cached_input_tokens %||%
    trace$cached_input_tokens
  meta$cost <- meta$cost %||% trace$cost
  meta$model <- meta$model %||% trace$model
  meta$provider <- meta$provider %||% trace$provider
  meta$cache <- meta$cache %||% trace$cache
  meta$provider_calls <- meta$provider_calls %||% trace$provider_calls
  meta
}

#' Aggregate multiple lifecycle usage summaries into one summary
#' @noRd
lifecycle_aggregate_usage_list <- function(usages) {
  usages <- Filter(Negate(is.null), usages)
  if (length(usages) == 0L) {
    return(NULL)
  }
  if (length(usages) == 1L) {
    return(usages[[1L]])
  }

  sum_int <- function(field) {
    vals <- vapply(
      usages,
      function(u) u[[field]] %||% NA_integer_,
      integer(1)
    )
    if (all(is.na(vals))) {
      return(NA_integer_)
    }
    total <- sum(as.double(vals[!is.na(vals)]))
    if (!is.finite(total) || total > .Machine$integer.max) {
      return(NA_integer_)
    }
    as.integer(total)
  }

  sum_cost <- function() {
    raw_vals <- vapply(
      usages,
      function(u) u$cost %||% NA_real_,
      numeric(1)
    )
    if (all(is.na(raw_vals))) {
      return(NA_real_)
    }
    vals <- vapply(
      usages,
      function(u) {
        val <- u$cost %||% NA_real_
        if (is.na(val) && identical(u$cache_status, "hit")) 0 else val
      },
      numeric(1)
    )
    sum_cost_values(vals)
  }

  common_chr <- function(field, mixed = NA_character_) {
    vals <- vapply(
      usages,
      function(u) u[[field]] %||% NA_character_,
      character(1)
    )
    present <- unique(vals[!is.na(vals) & nzchar(vals)])
    if (length(present) == 0L) {
      return(NA_character_)
    }
    if (length(present) == 1L) {
      return(present[[1L]])
    }
    mixed
  }

  usage <- list(
    tokens_in = sum_int("tokens_in"),
    tokens_out = sum_int("tokens_out"),
    cached_tokens = sum_int("cached_tokens"),
    cost = sum_cost(),
    model = common_chr("model"),
    provider = common_chr("provider"),
    cache_status = common_chr("cache_status", mixed = "mixed"),
    provider_calls = sum_int("provider_calls")
  )

  has_any <- any(vapply(
    usage,
    function(v) !is.null(v) && length(v) == 1L && !is.na(v),
    logical(1)
  ))
  if (!has_any) {
    return(NULL)
  }
  usage
}

#' Compute module-level lifecycle usage for scalar or batch run() results
#' @noRd
lifecycle_module_run_usage <- function(
  value,
  module,
  trace_cursor,
  chat = NULL
) {
  if (inherits(value, "dsprrr_result")) {
    return(lifecycle_build_usage(metadata = value$metadata, chat = value$chat))
  }

  if (inherits(value, "dsprrr_batch_result")) {
    if (length(value) == 0L) {
      return(NULL)
    }
    row_usages <- lapply(value, function(item) {
      if (!is.list(item)) {
        return(NULL)
      }
      lifecycle_build_usage(
        metadata = item$metadata,
        chat = item$chat %||% chat
      )
    })
    aggregated <- lifecycle_aggregate_usage_list(row_usages)
    if (!is.null(aggregated)) {
      return(aggregated)
    }
  }

  new_traces <- new_evaluation_trace_events(module, trace_cursor)
  if (length(new_traces) == 0L) {
    return(NULL)
  }

  trace_usages <- lapply(new_traces, function(tr) {
    lifecycle_build_usage(
      metadata = lifecycle_trace_entry_metadata(tr),
      chat = if (is.list(tr)) tr$chat %||% chat else chat
    )
  })
  lifecycle_aggregate_usage_list(trace_usages)
}

#' Format a condition into a safe lifecycle error descriptor
#' @noRd
lifecycle_format_error <- function(error) {
  if (is.null(error)) {
    return(NULL)
  }
  # Even a plain condition message can quote private prompts or provider data.
  list(message = "dsprrr operation failed", class = class(error))
}

#' Check whether a listener matches a lifecycle event
#' @noRd
lifecycle_listener_matches <- function(listener, component_kind, phase) {
  if (
    !is.null(listener$components) &&
      !component_kind %in% listener$components
  ) {
    return(FALSE)
  }
  if (!is.null(listener$phases) && !phase %in% listener$phases) {
    return(FALSE)
  }
  TRUE
}

#' Emit one lifecycle event to matching active listeners
#' @noRd
lifecycle_emit <- function(
  component_kind,
  component_name,
  phase = "event",
  status = "ok",
  call_id = NULL,
  parent_id = current_lifecycle_call_id(),
  timestamp = Sys.time(),
  duration_ms = NA_real_,
  error = NULL,
  usage = NULL,
  attributes = list(),
  payload = NULL,
  module = NULL,
  listeners = NULL,
  error_info = lifecycle_format_error(error)
) {
  active <- if (!is.null(listeners)) {
    listeners
  } else {
    active_lifecycle_listeners(module = module)
  }
  if (length(active) == 0L) {
    return(invisible(NULL))
  }

  matching <- Filter(
    function(l) lifecycle_listener_matches(l, component_kind, phase),
    active
  )
  if (length(matching) == 0L) {
    return(invisible(NULL))
  }

  attrs <- if (is.list(attributes)) attributes else list()
  if (!"program_artifact_id" %in% names(attrs)) {
    artifact_id <- current_trace_program_artifact_id()
    if (!is.na(artifact_id)) {
      attrs$program_artifact_id <- artifact_id
    }
  }
  if (!"trace_context" %in% names(attrs)) {
    tc <- tryCatch(current_trace_context(), error = function(e) list())
    if (length(tc) > 0L) {
      attrs$trace_context <- tc
    }
  }

  base_event <- structure(
    list(
      schema_version = 1L,
      event_id = next_lifecycle_id("evt"),
      call_id = call_id %||% next_lifecycle_id("call"),
      parent_id = if (is.null(parent_id) || !nzchar(as.character(parent_id))) {
        NA_character_
      } else {
        as.character(parent_id)
      },
      component_kind = component_kind,
      component_name = as.character(component_name)[1L],
      phase = phase,
      timestamp = timestamp,
      duration_ms = as.numeric(duration_ms)[1L],
      status = as.character(status)[1L],
      error = error_info,
      usage = usage,
      attributes = attrs,
      payload = NULL
    ),
    class = "dsprrr_lifecycle_event"
  )

  for (listener in matching) {
    tryCatch(
      {
        event_for_listener <- base_event
        if (
          isTRUE(listener$include_payloads) &&
            (!is.null(payload) || !is.null(error))
        ) {
          details <- payload
          if (!is.null(error)) {
            details$error_message <- if (inherits(error, "condition")) {
              conditionMessage(error)
            } else {
              paste(as.character(error), collapse = " ")
            }
          }
          redactor <- listener$redact %||% default_redact_lifecycle_payload
          event_for_listener$payload <- redactor(
            details,
            field = NULL,
            event = base_event
          )
        }
        listener$callback(event_for_listener)
      },
      error = function(err) {
        label <- listener$name %||% listener$id
        tryCatch(
          cli::cli_warn(
            c(
              "Lifecycle listener {.val {label}} failed during {.val {component_kind}:{phase}}",
              "x" = "{conditionMessage(err)}",
              "i" = "Listener errors do not alter execution results."
            ),
            class = "dsprrr_lifecycle_listener_warning"
          ),
          error = function(warn_err) NULL
        )
      }
    )
  }

  invisible(base_event)
}

#' Start a lifecycle span and emit its start event
#' @noRd
lifecycle_start_span <- function(
  component_kind,
  component_name,
  attributes = list(),
  payload = NULL,
  usage = NULL,
  module = NULL,
  parent_id = current_lifecycle_call_id(),
  listeners = NULL
) {
  call_id <- next_lifecycle_id("call")
  started_at <- Sys.time()
  active <- if (!is.null(listeners)) {
    listeners
  } else {
    active_lifecycle_listeners(module = module)
  }

  span <- new.env(parent = emptyenv())
  span$call_id <- call_id
  span$parent_id <- parent_id
  span$started_at <- started_at
  span$component_kind <- component_kind
  span$component_name <- component_name
  span$attributes <- attributes
  span$listeners <- active
  span$closed <- FALSE

  if (length(active) > 0L) {
    lifecycle_emit(
      component_kind = component_kind,
      component_name = component_name,
      phase = "start",
      status = "running",
      call_id = call_id,
      parent_id = parent_id,
      timestamp = started_at,
      duration_ms = NA_real_,
      usage = usage,
      attributes = attributes,
      payload = payload,
      listeners = active
    )
  }

  span
}

#' Complete a lifecycle span and emit its end event
#' @noRd
lifecycle_end_span <- function(
  span,
  status = "ok",
  usage = NULL,
  attributes = list(),
  payload = NULL,
  ended_at = Sys.time()
) {
  if (is.null(span) || isTRUE(span$closed)) {
    return(invisible(NULL))
  }
  span$closed <- TRUE
  duration_ms <- as.numeric(difftime(
    ended_at,
    span$started_at,
    units = "secs"
  )) *
    1000
  merged_attrs <- utils::modifyList(
    span$attributes %||% list(),
    if (is.list(attributes)) attributes else list()
  )
  listeners <- if (length(span$listeners) > 0L) {
    span$listeners
  } else {
    active_lifecycle_listeners()
  }
  if (length(listeners) > 0L) {
    lifecycle_emit(
      component_kind = span$component_kind,
      component_name = span$component_name,
      phase = "end",
      status = status,
      call_id = span$call_id,
      parent_id = span$parent_id,
      timestamp = ended_at,
      duration_ms = duration_ms,
      usage = usage,
      attributes = merged_attrs,
      payload = payload,
      listeners = listeners
    )
  }
  invisible(duration_ms)
}

#' Fail a lifecycle span and emit its error event
#' @noRd
lifecycle_error_span <- function(
  span,
  error,
  usage = NULL,
  attributes = list(),
  payload = NULL,
  ended_at = Sys.time()
) {
  if (is.null(span) || isTRUE(span$closed)) {
    return(invisible(NULL))
  }
  span$closed <- TRUE
  duration_ms <- as.numeric(difftime(
    ended_at,
    span$started_at,
    units = "secs"
  )) *
    1000
  merged_attrs <- utils::modifyList(
    span$attributes %||% list(),
    if (is.list(attributes)) attributes else list()
  )
  listeners <- if (length(span$listeners) > 0L) {
    span$listeners
  } else {
    active_lifecycle_listeners()
  }
  if (length(listeners) > 0L) {
    lifecycle_emit(
      component_kind = span$component_kind,
      component_name = span$component_name,
      phase = "error",
      status = "error",
      call_id = span$call_id,
      parent_id = span$parent_id,
      timestamp = ended_at,
      duration_ms = duration_ms,
      error = error,
      usage = usage,
      attributes = merged_attrs,
      payload = payload,
      listeners = listeners
    )
  }
  invisible(duration_ms)
}

#' Evaluate an expression inside a synchronous lifecycle span
#'
#' Preserves exact condition classes, stack traces, and return visibility while
#' guaranteeing paired start/end or start/error lifecycle events.
#' @noRd
lifecycle_with_span <- function(
  component_kind,
  component_name,
  expr,
  attributes = list(),
  payload = NULL,
  usage = NULL,
  module = NULL,
  on_end = NULL
) {
  module_listeners <- if (
    !is.null(module) &&
      inherits(module, "Module") &&
      is.list(module$state) &&
      length(module$state$lifecycle_listeners) > 0L
  ) {
    module$state$lifecycle_listeners
  } else {
    NULL
  }

  span <- lifecycle_start_span(
    component_kind = component_kind,
    component_name = component_name,
    attributes = attributes,
    payload = payload,
    usage = usage,
    module = module
  )

  ctx_fields <- list(lifecycle_call_id = span$call_id)
  if (length(module_listeners) > 0L) {
    ctx_fields$lifecycle_listeners <- module_listeners
  }
  token <- dsprrr_context_push(ctx_fields)

  finished <- FALSE
  error_seen <- NULL
  result_box <- NULL

  on.exit(
    {
      dsprrr_context_pop(token)
      if (isTRUE(finished)) {
        end_info <- if (is.function(on_end)) {
          tryCatch(on_end(result_box$value), error = function(e) list())
        } else {
          list()
        }
        lifecycle_end_span(
          span,
          status = end_info$status %||% "ok",
          usage = end_info$usage,
          attributes = end_info$attributes %||% list(),
          payload = end_info$payload
        )
      } else if (!is.null(error_seen)) {
        lifecycle_error_span(span, error = error_seen)
      } else {
        lifecycle_end_span(span, status = "interrupted")
      }
    },
    add = TRUE
  )

  result_box <- withCallingHandlers(
    withVisible(expr),
    error = function(e) {
      error_seen <<- e
    }
  )
  finished <- TRUE

  if (result_box$visible) {
    result_box$value
  } else {
    invisible(result_box$value)
  }
}
