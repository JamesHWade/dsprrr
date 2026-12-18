# OpenTelemetry tracing over dsprrr lifecycle events -----------------------

OTEL_SPAN_COMPONENTS <- c(
  "module",
  "pipeline_step",
  "evaluation",
  "evaluation_epoch",
  "optimizer",
  "optimizer_trial"
)

OTEL_EVENT_COMPONENTS <- c(
  "cache",
  "evaluation_example",
  "stream"
)

#' Create an OpenTelemetry lifecycle event listener
#'
#' @description
#' `otel_lifecycle_listener()` builds a [lifecycle_listener()] consumer that
#' emits OpenTelemetry semantic parent spans for dsprrr execution structure
#' (modules, pipeline steps, evaluation runs and epochs, and optimizer
#' compilations and trials) while delegating provider chat and tool spans to
#' `ellmer`'s native OpenTelemetry instrumentation so provider spans are never
#' duplicated.
#'
#' Use [with_otel_tracing()] or [local_otel_tracing()] for scoped tracing, or
#' attach this listener directly with [with_lifecycle_listener()] or
#' `module$add_listener()`.
#'
#' @details
#' ## Span hierarchy and `ellmer` integration
#'
#' When an OpenTelemetry tracer provider is active (for example via the
#' `otelsdk` package), this listener creates internal parent spans for:
#' - `dsprrr.module <class>`: module runs
#' - `dsprrr.pipeline.step <step>`: pipeline steps
#' - `dsprrr.evaluate <class>` and `dsprrr.evaluate.epoch <epoch>`: evaluations
#' - `dsprrr.optimize <optimizer>` and `dsprrr.optimize.trial <trial>`:
#'   optimization compilations and trials
#' - `dsprrr.rlm.tool <tool>`: host-side RLM tool executions (which do not go
#'   through `ellmer`'s tool loop)
#'
#' Standard provider (`chat_structured`, `chat`) and `ellmer`-managed ReAct tool
#' lifecycle events intentionally do **not** emit separate dsprrr spans; instead,
#' dsprrr keeps its semantic parent span active so `ellmer`'s native `chat` and
#' `execute_tool` spans automatically attach as children under the same trace.
#'
#' When `record_events = TRUE` (the default), cache lookups/stores, per-example
#' evaluation outcomes, and stream status updates are attached as lightweight
#' span events on the active parent span.
#'
#' When no OpenTelemetry tracer provider is enabled
#' (`!otel::is_tracing_enabled()`), the listener is a fast no-op.
#'
#' @param tracer_name Character scalar naming the OpenTelemetry instrumentation
#'   scope. Defaults to `"io.github.jameshwade.dsprrr"`.
#' @param record_events Logical scalar. When `TRUE` (the default), record
#'   cache, evaluation example, and stream lifecycle events as span events on
#'   the enclosing parent span.
#' @param include_payloads Logical scalar. When `FALSE` (the default), prompts,
#'   inputs, and outputs are omitted. When `TRUE`, redacted payloads are
#'   attached as JSON attributes. Span status descriptions stay generic even
#'   when the payload includes redacted error details.
#' @param redact Optional redaction function forwarded to
#'   [lifecycle_listener()] when `include_payloads = TRUE`.
#'
#' @return A `dsprrr_lifecycle_listener` (with subclass
#'   `dsprrr_otel_listener`).
#' @export
#' @family observability
#' @examples
#' if (rlang::is_installed("otel")) {
#'   listener <- otel_lifecycle_listener()
#'   listener
#' }
otel_lifecycle_listener <- function(
  tracer_name = "io.github.jameshwade.dsprrr",
  record_events = TRUE,
  include_payloads = FALSE,
  redact = NULL
) {
  rlang::check_installed("otel", reason = "for OpenTelemetry tracing")
  if (!rlang::is_string(tracer_name) || !nzchar(tracer_name)) {
    cli::cli_abort("{.arg tracer_name} must be a single non-empty string")
  }
  if (
    !is.logical(record_events) ||
      length(record_events) != 1L ||
      is.na(record_events)
  ) {
    cli::cli_abort(
      "{.arg record_events} must be a single non-missing logical value"
    )
  }

  state <- new.env(parent = emptyenv())
  state$spans <- new.env(parent = emptyenv())
  state$tracer_name <- tracer_name
  state$record_events <- record_events

  pkg_ver <- tryCatch(
    as.character(utils::packageVersion("dsprrr")),
    error = function(e) NULL
  )

  get_tracer <- function() {
    otel::get_tracer(name = tracer_name, version = pkg_ver)
  }

  resolve_parent_span <- function(event) {
    parent_id <- event$parent_id
    if (
      !is.null(parent_id) &&
        length(parent_id) == 1L &&
        !is.na(parent_id) &&
        nzchar(parent_id) &&
        exists(parent_id, envir = state$spans, inherits = FALSE)
    ) {
      return(get(parent_id, envir = state$spans, inherits = FALSE)$span)
    }
    NULL
  }

  should_emit_span <- function(event) {
    if (event$component_kind %in% OTEL_SPAN_COMPONENTS) {
      return(TRUE)
    }
    if (
      identical(event$component_kind, "tool") &&
        isTRUE(event$attributes$rlm_host_tool)
    ) {
      return(TRUE)
    }
    FALSE
  }

  handle_event <- function(event) {
    tracer <- get_tracer()
    if (!isTRUE(otel::is_tracing_enabled(tracer))) {
      return(invisible(NULL))
    }

    if (should_emit_span(event)) {
      if (identical(event$phase, "start")) {
        parent_span <- resolve_parent_span(event)
        span_opts <- list(kind = "internal")
        if (!is.null(parent_span)) {
          span_opts$parent <- parent_span
        }
        span_name <- otel_span_name(event)
        attrs <- otel_span_attributes(
          event,
          include_payloads = include_payloads
        )
        sp <- tracer$start_span(
          name = span_name,
          attributes = otel::as_attributes(attrs),
          options = span_opts
        )

        # Activate valid synchronous spans (even if unsampled/non-recording) so
        # ellmer's native chat/tool spans inherit both the trace context and
        # the parent sampling decision. Async spans avoid dangling C++ scope
        # activation across event-loop yields and are activated explicitly
        # around async provider launches via with_dsprrr_otel_parent().
        is_async <- identical(event$attributes$backend, "async")
        cscope <- if (!is_async && isTRUE(sp$is_valid())) {
          sp$activate(activation_scope = NULL)
        } else {
          NULL
        }

        assign(
          event$call_id,
          list(span = sp, cscope = cscope, is_async = is_async),
          envir = state$spans
        )
        return(invisible(NULL))
      }

      if (event$phase %in% c("end", "error")) {
        if (!exists(event$call_id, envir = state$spans, inherits = FALSE)) {
          return(invisible(NULL))
        }
        entry <- get(event$call_id, envir = state$spans, inherits = FALSE)
        rm(list = event$call_id, envir = state$spans)
        sp <- entry$span

        end_attrs <- otel_span_attributes(
          event,
          include_payloads = include_payloads
        )
        if (length(end_attrs) > 0L) {
          sp$set_attributes(otel::as_attributes(end_attrs))
        }

        if (identical(event$phase, "error")) {
          err_type <- if (length(event$error$class) > 0L) {
            event$error$class[[1L]]
          } else {
            "error"
          }
          sp$set_attribute("error.type", as.character(err_type))
          sp$set_status("error", description = "dsprrr operation failed")
        } else if (identical(event$status, "ok")) {
          sp$set_status("ok")
        }

        if (!is.null(entry$cscope)) {
          sp$deactivate(entry$cscope)
        }
        sp$end()
        return(invisible(NULL))
      }
      return(invisible(NULL))
    }

    if (
      isTRUE(state$record_events) &&
        event$component_kind %in% OTEL_EVENT_COMPONENTS
    ) {
      parent_span <- resolve_parent_span(event)
      if (!is.null(parent_span) && isTRUE(parent_span$is_recording())) {
        ev_attrs <- otel_point_event_attributes(event)
        parent_span$add_event(
          name = paste0("dsprrr.", event$component_kind),
          attributes = otel::as_attributes(ev_attrs)
        )
      }
    }

    invisible(NULL)
  }

  listener <- lifecycle_listener(
    callback = handle_event,
    components = c(
      OTEL_SPAN_COMPONENTS,
      "tool",
      if (isTRUE(record_events)) OTEL_EVENT_COMPONENTS
    ),
    phases = NULL,
    include_payloads = include_payloads,
    redact = redact,
    name = paste0("otel:", tracer_name)
  )
  listener$otel_state <- state
  class(listener) <- c("dsprrr_otel_listener", class(listener))
  listener
}

#' Enable OpenTelemetry tracing for a block of code or function
#'
#' @description
#' `with_otel_tracing()` evaluates `code` with an [otel_lifecycle_listener()]
#' active in the task-local execution context so dsprrr operations emit
#' OpenTelemetry parent spans around `ellmer`'s native provider and tool spans.
#' `local_otel_tracing()` keeps tracing active until the calling function exits.
#'
#' @details
#' When the `promises` package is installed, `with_otel_tracing()` and
#' `local_otel_tracing()` also install `promises`' OpenTelemetry promise domain
#' so active spans propagate across asynchronous callbacks.
#'
#' @param code Code to evaluate with OpenTelemetry tracing active.
#' @inheritParams otel_lifecycle_listener
#'
#' @return `with_otel_tracing()` returns the value of `code`.
#'   `local_otel_tracing()` returns `NULL` invisibly.
#' @export
#' @family observability
#' @examples
#' if (rlang::is_installed("otel")) {
#'   mod <- module_fn("text -> reply", function(text) list(reply = toupper(text)))
#'   with_otel_tracing(run(mod, text = "hello"))
#' }
with_otel_tracing <- function(
  code,
  tracer_name = "io.github.jameshwade.dsprrr",
  record_events = TRUE,
  include_payloads = FALSE,
  redact = NULL
) {
  listener <- otel_lifecycle_listener(
    tracer_name = tracer_name,
    record_events = record_events,
    include_payloads = include_payloads,
    redact = redact
  )
  if (
    rlang::is_installed("promises") &&
      exists("with_otel_promise_domain", envir = asNamespace("promises"))
  ) {
    promises::with_otel_promise_domain(
      with_lifecycle_listener(listener, code)
    )
  } else {
    with_lifecycle_listener(listener, code)
  }
}

#' @rdname with_otel_tracing
#' @param .env The environment whose exit ends tracing (cleanup uses
#'   [withr::defer()]).
#' @export
local_otel_tracing <- function(
  .env = parent.frame(),
  tracer_name = "io.github.jameshwade.dsprrr",
  record_events = TRUE,
  include_payloads = FALSE,
  redact = NULL
) {
  listener <- otel_lifecycle_listener(
    tracer_name = tracer_name,
    record_events = record_events,
    include_payloads = include_payloads,
    redact = redact
  )
  if (
    rlang::is_installed("promises") &&
      exists("local_otel_promise_domain", envir = asNamespace("promises"))
  ) {
    promises::local_otel_promise_domain(envir = .env)
  }
  local_lifecycle_listener(listener, .env = .env)
  invisible(NULL)
}

# Internal helpers ---------------------------------------------------------

#' Map a lifecycle event to its OpenTelemetry span name
#' @noRd
otel_span_name <- function(event) {
  prefix <- switch(
    event$component_kind,
    module = "dsprrr.module",
    pipeline_step = "dsprrr.pipeline.step",
    evaluation = "dsprrr.evaluate",
    evaluation_epoch = "dsprrr.evaluate.epoch",
    optimizer = "dsprrr.optimize",
    optimizer_trial = "dsprrr.optimize.trial",
    tool = "dsprrr.rlm.tool",
    paste0("dsprrr.", event$component_kind)
  )
  name <- event$component_name %||% ""
  if (nzchar(name)) {
    paste(prefix, name)
  } else {
    prefix
  }
}

#' Collect safe scalar OpenTelemetry span attributes from a lifecycle event
#' @noRd
otel_span_attributes <- function(event, include_payloads = FALSE) {
  attrs <- list(
    dsprrr.component.kind = event$component_kind,
    dsprrr.component.name = event$component_name,
    dsprrr.call_id = event$call_id
  )

  ev_attrs <- event$attributes %||% list()
  copy_scalar <- function(src_name, dst_name) {
    val <- ev_attrs[[src_name]]
    if (
      !is.null(val) &&
        is.atomic(val) &&
        length(val) == 1L &&
        !is.na(val)
    ) {
      attrs[[dst_name]] <<- val
    }
  }

  copy_scalar("module_class", "dsprrr.module.class")
  copy_scalar("program_artifact_id", "dsprrr.program.artifact_id")
  copy_scalar("return_format", "dsprrr.return_format")
  copy_scalar("input_kind", "dsprrr.input_kind")
  copy_scalar("backend", "dsprrr.backend")
  copy_scalar("streaming", "dsprrr.streaming")
  copy_scalar("step", "dsprrr.pipeline.step")
  copy_scalar("n_steps", "dsprrr.pipeline.n_steps")
  copy_scalar("n_examples", "dsprrr.eval.n_examples")
  copy_scalar("n_epochs", "dsprrr.eval.n_epochs")
  copy_scalar("epoch", "dsprrr.eval.epoch")
  copy_scalar("mean_score", "dsprrr.eval.mean_score")
  copy_scalar("n_evaluated", "dsprrr.eval.n_evaluated")
  copy_scalar("n_errors", "dsprrr.eval.n_errors")
  copy_scalar("optimizer", "dsprrr.optimizer.name")
  copy_scalar("optimizer_name", "dsprrr.optimizer.name")
  copy_scalar("program_class", "dsprrr.optimizer.program_class")
  copy_scalar("n_train", "dsprrr.optimizer.n_train")
  copy_scalar("trial_id", "dsprrr.trial.id")
  copy_scalar("tool_name", "dsprrr.tool.name")

  usage <- event$usage
  if (is.list(usage)) {
    copy_usage <- function(src_name, dst_name) {
      val <- usage[[src_name]]
      if (
        !is.null(val) &&
          is.atomic(val) &&
          length(val) == 1L &&
          !is.na(val)
      ) {
        attrs[[dst_name]] <<- val
      }
    }
    copy_usage("tokens_in", "dsprrr.usage.input_tokens")
    copy_usage("tokens_out", "dsprrr.usage.output_tokens")
    copy_usage("cached_tokens", "dsprrr.usage.cached_tokens")
    copy_usage("cost", "dsprrr.usage.cost")
    copy_usage("provider_calls", "dsprrr.usage.provider_calls")
    copy_usage("model", "dsprrr.usage.model")
    copy_usage("provider", "dsprrr.usage.provider")
    copy_usage("cache_status", "dsprrr.cache.status")
  }

  if (isTRUE(include_payloads) && !is.null(event$payload)) {
    payload_json <- tryCatch(
      as.character(jsonlite::toJSON(
        event$payload,
        auto_unbox = TRUE,
        null = "null"
      )),
      error = function(e) NULL
    )
    if (!is.null(payload_json)) {
      key <- if (identical(event$phase, "start")) {
        "dsprrr.payload.input"
      } else {
        "dsprrr.payload.output"
      }
      attrs[[key]] <- payload_json
    }
  }

  attrs
}

#' Collect attributes for a point-in-time OpenTelemetry span event
#' @noRd
otel_point_event_attributes <- function(event) {
  attrs <- list(
    dsprrr.event.status = event$status,
    dsprrr.component.name = event$component_name
  )
  ev_attrs <- event$attributes %||% list()
  for (name in names(ev_attrs)) {
    if (name %in% c("trace_context", "program_artifact_id")) {
      next
    }
    val <- ev_attrs[[name]]
    if (
      !is.null(val) &&
        is.atomic(val) &&
        length(val) == 1L &&
        !is.na(val)
    ) {
      attrs[[paste0("dsprrr.", event$component_kind, ".", name)]] <- val
    }
  }
  attrs
}

#' Find an active OpenTelemetry span associated with a dsprrr lifecycle call ID
#' @noRd
find_active_dsprrr_otel_span <- function(call_id, listeners = NULL) {
  if (
    is.null(call_id) ||
      length(call_id) != 1L ||
      is.na(call_id) ||
      !nzchar(call_id) ||
      !isNamespaceLoaded("otel")
  ) {
    return(NULL)
  }
  active <- listeners %||% active_lifecycle_listeners()
  for (listener in active) {
    if (
      inherits(listener, "dsprrr_otel_listener") &&
        is.environment(listener$otel_state) &&
        exists(call_id, envir = listener$otel_state$spans, inherits = FALSE)
    ) {
      entry <- get(
        call_id,
        envir = listener$otel_state$spans,
        inherits = FALSE
      )
      return(entry$span)
    }
  }
  NULL
}

#' Activate the OpenTelemetry span for an async dsprrr call around a launch block
#' @noRd
with_dsprrr_otel_parent <- function(call_id, expr, listeners = NULL) {
  sp <- find_active_dsprrr_otel_span(call_id, listeners = listeners)
  if (is.null(sp)) {
    return(expr)
  }
  otel::with_active_span(sp, expr)
}
