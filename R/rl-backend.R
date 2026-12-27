# Provider-neutral RL training backend contract
#
# Defines the S3 `dsprrr_rl_backend` boundary for online reinforcement-learning
# optimizers such as `GRPO()`, keeping core dsprrr decoupled from any single
# external Python RL training service.

#' Create a provider-neutral RL training backend
#'
#' @description
#' `rl_training_backend()` defines the training-provider boundary for [GRPO()].
#' It separates rollout generation, trace capture, reward evaluation, and
#' `OptimizerBudget` enforcement in R from weight-update execution, avoiding
#' coupling to any single Python RL server (such as Arbor, OpenRLHF, TRL, VERL,
#' or Tinker).
#'
#' [rl_jsonl_backend()] is a built-in local backend that persists each GRPO
#' step's grouped rollouts, rewards, and group-relative advantages as JSONL
#' files for offline inspection or external trainers. Without a
#' `chat_factory`, exporting a batch keeps the current model. The filename
#' identifies the step.
#'
#' @param name Non-empty string identifying the RL backend.
#' @param start Function `function(model, config)` that initializes a training
#'   session and returns a session handle (list or environment).
#' @param step Function `function(session, batch_records, step_index)` that
#'   consumes one step's rollout records (each containing `group_id`,
#'   `predictor_path`, `messages`, `reward`, `advantage`, `group_mean_reward`,
#'   `group_sd_reward`) and returns a list with optional fields `session`,
#'   `model`, `chat`, and `metrics`. If the model identifier changes, supply
#'   an ellmer Chat serving that policy through `chat` or `as_chat`. Otherwise
#'   GRPO stops before validation or the next rollout. Updates in place can
#'   reuse the existing Chat. For an export-only step that leaves
#'   the policy unchanged, return `policy_updated = FALSE`. GRPO retains the
#'   updated session but ignores `model` and `chat` and skips `as_chat`.
#' @param checkpoint Optional function `function(session, path)` to save a
#'   backend checkpoint.
#' @param stop Optional function `function(session, reason)` invoked on normal
#'   completion, budget stop, cancellation, or error to tear down backend
#'   resources.
#' @param as_chat Optional function `function(session, model, template_chat)`
#'   returning an ellmer `Chat` pointing at the updated policy `model`.
#'   Return `NULL` only if the existing Chat still serves that policy and
#'   the model identifier is unchanged.
#' @param snapshot_chat Optional function `function(session, model, step_index)`
#'   that pins the current weights and returns an ellmer Chat for that
#'   checkpoint. GRPO calls it when a validation score wins or ties. The
#'   returned Chat must keep serving those weights after later updates and
#'   session teardown. Give the checkpoint its own model name or endpoint.
#'   Training continues on the live Chat. Without this callback, Chats from
#'   `step` or `as_chat` must already refer to immutable policy versions.
#' @param dir Directory where [rl_jsonl_backend()] writes per-step `.jsonl`
#'   GRPO batch files. Repeated step numbers receive a unique suffix.
#' @param chat_factory Optional function `function(session, model, template_chat)`
#'   used by [rl_jsonl_backend()] to build an updated policy `Chat`.
#'
#' @return A `dsprrr_rl_backend` object.
#' @family teleprompters
#' @export
#' @examples
#' backend <- rl_jsonl_backend(dir = tempdir())
#' backend
rl_training_backend <- function(
  name,
  start,
  step,
  checkpoint = NULL,
  stop = NULL,
  as_chat = NULL,
  snapshot_chat = NULL
) {
  if (
    !is.character(name) ||
      length(name) != 1L ||
      is.na(name) ||
      !nzchar(trimws(name))
  ) {
    cli::cli_abort(
      "{.arg name} must be a single non-empty string",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.function(start)) {
    cli::cli_abort(
      "{.arg start} must be a function",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.function(step)) {
    cli::cli_abort(
      "{.arg step} must be a function",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.null(checkpoint) && !is.function(checkpoint)) {
    cli::cli_abort(
      "{.arg checkpoint} must be a function or NULL",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.null(stop) && !is.function(stop)) {
    cli::cli_abort(
      "{.arg stop} must be a function or NULL",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.null(as_chat) && !is.function(as_chat)) {
    cli::cli_abort(
      "{.arg as_chat} must be a function or NULL",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.null(snapshot_chat) && !is.function(snapshot_chat)) {
    cli::cli_abort(
      "{.arg snapshot_chat} must be a function or NULL",
      class = "dsprrr_rl_backend_error"
    )
  }

  structure(
    list(
      name = trimws(name),
      start = start,
      step = step,
      checkpoint = checkpoint %||% function(session, path) invisible(NULL),
      stop = stop %||% function(session, reason = "completed") invisible(NULL),
      as_chat = as_chat %||%
        function(session, model, template_chat = NULL) NULL,
      snapshot_chat = snapshot_chat
    ),
    class = "dsprrr_rl_backend"
  )
}

#' @rdname rl_training_backend
#' @export
rl_jsonl_backend <- function(
  dir = tempfile("dsprrr-grpo-"),
  chat_factory = NULL
) {
  if (
    !is.character(dir) ||
      length(dir) != 1L ||
      is.na(dir) ||
      !nzchar(trimws(dir))
  ) {
    cli::cli_abort(
      "{.arg dir} must be a single non-empty directory path",
      class = "dsprrr_rl_backend_error"
    )
  }
  if (!is.null(chat_factory) && !is.function(chat_factory)) {
    cli::cli_abort(
      "{.arg chat_factory} must be a function or NULL",
      class = "dsprrr_rl_backend_error"
    )
  }

  rl_training_backend(
    name = "jsonl",
    start = function(model, config) {
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      list(
        dir = normalizePath(dir, mustWork = FALSE),
        base_model = model,
        current_model = model,
        step_files = character(),
        config = config,
        stopped = FALSE,
        stop_reason = NULL
      )
    },
    step = function(session, batch_records, step_index) {
      path <- file.path(
        session$dir,
        sprintf("grpo_step_%04d.jsonl", as.integer(step_index))
      )
      lines <- vapply(
        batch_records,
        function(rec) {
          as.character(jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null"))
        },
        character(1)
      )
      path <- publish_training_jsonl(lines, path)
      session$step_files <- c(session$step_files, path)
      next_model <- if (is.null(chat_factory)) {
        session$current_model
      } else if (!is.null(session$base_model)) {
        paste0(session$base_model, ":grpo-step-", as.integer(step_index))
      } else {
        paste0("grpo-step-", as.integer(step_index))
      }
      session$current_model <- next_model
      list(
        session = session,
        model = next_model,
        policy_updated = !is.null(chat_factory),
        metrics = list(
          step_file = path,
          n_records = length(batch_records)
        )
      )
    },
    stop = function(session, reason = "completed") {
      session$stopped <- TRUE
      session$stop_reason <- reason
      invisible(session)
    },
    as_chat = function(session, model, template_chat = NULL) {
      if (is.function(chat_factory)) {
        return(chat_factory(session, model, template_chat))
      }
      NULL
    }
  )
}

#' @export
print.dsprrr_rl_backend <- function(x, ...) {
  cli::cli_h3("dsprrr RL Training Backend")
  cli::cli_text("{.field name}: {x$name}")
  invisible(x)
}
