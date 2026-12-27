# Provider-neutral fine-tuning backend contract
#
# Defines the S3 `dsprrr_finetune_backend` and `dsprrr_finetune_job` interfaces
# used by `BootstrapFinetune()`, along with built-in JSONL export and OpenAI
# cloud fine-tuning backends.

#' Create a provider-neutral fine-tuning backend
#'
#' @description
#' `finetune_backend()` defines a pluggable backend for [BootstrapFinetune()].
#' Built-in backends cover local chat-SFT JSONL export
#' ([finetune_jsonl_backend()]) and OpenAI's cloud fine-tuning API
#' ([finetune_openai_backend()]). Supply custom callbacks to connect Together,
#' Fireworks, Vertex AI, Bedrock, Axolotl, or native R `torch`/`luz` trainers.
#'
#' @param name Non-empty string identifying the backend.
#' @param start Function `function(dataset, target_model, train_kwargs, metadata)`
#'   that launches a fine-tuning job and returns a `dsprrr_finetune_job` (or a
#'   list coerced into one with `id`, `status`, and optional `fine_tuned_model`,
#'   `dataset_path`, `metrics`).
#' @param poll Optional function `function(job)` returning an updated
#'   `dsprrr_finetune_job`. Defaults to returning `job` unchanged (for
#'   synchronous backends).
#' @param cancel Optional function `function(job)` that cancels an in-flight
#'   job and returns an updated `dsprrr_finetune_job`.
#' @param as_chat Optional function `function(job, template_chat = NULL)`
#'   returning an ellmer `Chat` pointing at the fine-tuned model, or `NULL`
#'   when the backend only exports training data.
#' @param dir Directory where [finetune_jsonl_backend()] writes `.jsonl`
#'   training files. Created automatically if needed. Reusing a label adds a
#'   unique suffix to preserve earlier exports.
#' @param chat_factory Optional function `function(job, template_chat = NULL)`
#'   used by [finetune_jsonl_backend()] to build an ellmer `Chat` after export.
#' @param api_key API key for [finetune_openai_backend()]. Defaults to
#'   `Sys.getenv("OPENAI_API_KEY")`.
#' @param base_url Base URL for [finetune_openai_backend()] (default
#'   `"https://api.openai.com/v1"`).
#' @param poll_interval Seconds between polling requests in
#'   [finetune_openai_backend()] (default `10`).
#' @param max_wait Maximum seconds to wait for a cloud fine-tuning job before
#'   aborting (default `7200`).
#' @param .transport Optional transport function `function(req)` overriding
#'   `httr2::req_perform()` for offline testing.
#'
#' @return A `dsprrr_finetune_backend` object.
#' @family teleprompters
#' @export
#' @examples
#' backend <- finetune_jsonl_backend(dir = tempdir())
#' backend
finetune_backend <- function(
  name,
  start,
  poll = NULL,
  cancel = NULL,
  as_chat = NULL
) {
  if (
    !is.character(name) ||
      length(name) != 1L ||
      is.na(name) ||
      !nzchar(trimws(name))
  ) {
    cli::cli_abort(
      "{.arg name} must be a single non-empty string",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (!is.function(start)) {
    cli::cli_abort(
      "{.arg start} must be a function",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (!is.null(poll) && !is.function(poll)) {
    cli::cli_abort(
      "{.arg poll} must be a function or NULL",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (!is.null(cancel) && !is.function(cancel)) {
    cli::cli_abort(
      "{.arg cancel} must be a function or NULL",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (!is.null(as_chat) && !is.function(as_chat)) {
    cli::cli_abort(
      "{.arg as_chat} must be a function or NULL",
      class = "dsprrr_finetune_backend_error"
    )
  }

  structure(
    list(
      name = trimws(name),
      start = start,
      poll = poll %||% function(job) job,
      cancel = cancel %||%
        function(job) {
          job$status <- "cancelled"
          job
        },
      as_chat = as_chat %||% function(job, template_chat = NULL) NULL
    ),
    class = "dsprrr_finetune_backend"
  )
}

#' Create a normalized fine-tuning job record
#' @noRd
new_finetune_job <- function(
  id,
  backend,
  status = "succeeded",
  target_model = NULL,
  fine_tuned_model = NULL,
  n_examples = 0L,
  dataset_path = NULL,
  metrics = list(),
  error = NULL,
  raw = NULL
) {
  valid_statuses <- c(
    "pending",
    "queued",
    "running",
    "succeeded",
    "failed",
    "cancelled"
  )
  if (
    !is.character(status) ||
      length(status) != 1L ||
      !status %in% valid_statuses
  ) {
    cli::cli_abort(
      "Fine-tuning job status {.val {status}} must be one of {.val {valid_statuses}}",
      class = "dsprrr_finetune_job_error"
    )
  }
  structure(
    list(
      id = as.character(id)[[1L]],
      backend = as.character(backend)[[1L]],
      status = status,
      target_model = target_model,
      fine_tuned_model = fine_tuned_model,
      n_examples = as.integer(n_examples),
      dataset_path = dataset_path,
      metrics = metrics %||% list(),
      error = error,
      raw = raw
    ),
    class = "dsprrr_finetune_job"
  )
}

finetune_job_summary <- function(job) {
  list(
    id = job$id,
    backend = job$backend,
    status = job$status,
    target_model = job$target_model %||% NA_character_,
    fine_tuned_model = job$fine_tuned_model %||% NA_character_,
    n_examples = as.integer(job$n_examples %||% 0L),
    dataset_path = job$dataset_path %||% NA_character_,
    error = job$error %||% NA_character_
  )
}

# Keep the conventional basename on the first export. Concurrent writers
# reserve their own destination before staging in the same directory.
publish_training_jsonl <- function(lines, path) {
  force(lines)
  directory <- dirname(path)
  stem <- tools::file_path_sans_ext(basename(path))
  reserve <- function(candidate) {
    lock <- paste0(candidate, ".lock")
    if (!dir.create(lock, showWarnings = FALSE)) {
      return(FALSE)
    }
    # A previous writer may have published just before we acquired the lock.
    if (file.exists(candidate)) {
      unlink(lock, recursive = TRUE)
      return(FALSE)
    }
    TRUE
  }
  if (!reserve(path)) {
    path <- tempfile(paste0(stem, "-"), tmpdir = directory, fileext = ".jsonl")
    if (!reserve(path)) {
      cli::cli_abort(
        "Could not reserve a training file in {.path {directory}}.",
        class = "dsprrr_artifact_io_error"
      )
    }
  }
  on.exit(unlink(paste0(path, ".lock"), recursive = TRUE), add = TRUE)
  stage <- artifact_private_stage(path)
  on.exit(unlink(stage), add = TRUE)
  artifact_write_lines(lines, stage)
  if (
    !identical(
      readLines(stage, warn = FALSE, encoding = "UTF-8"),
      unname(lines)
    ) ||
      file.exists(path) ||
      !file.rename(stage, path)
  ) {
    cli::cli_abort(
      "Could not publish training file {.path {path}}.",
      class = "dsprrr_artifact_io_error"
    )
  }
  normalizePath(path, mustWork = TRUE)
}

finetune_jsonl_lines <- function(dataset) {
  vapply(
    dataset,
    function(record) {
      as.character(jsonlite::toJSON(
        list(messages = record$messages),
        auto_unbox = TRUE,
        null = "null"
      ))
    },
    character(1)
  )
}

#' @rdname finetune_backend
#' @export
finetune_jsonl_backend <- function(
  dir = tempfile("dsprrr-finetune-"),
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
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (!is.null(chat_factory) && !is.function(chat_factory)) {
    cli::cli_abort(
      "{.arg chat_factory} must be a function or NULL",
      class = "dsprrr_finetune_backend_error"
    )
  }

  finetune_backend(
    name = "jsonl",
    start = function(dataset, target_model, train_kwargs, metadata) {
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      label <- gsub("[^A-Za-z0-9_.-]+", "_", metadata$job_name %||% "train")
      file_path <- file.path(dir, paste0(label, ".jsonl"))
      file_path <- publish_training_jsonl(
        finetune_jsonl_lines(dataset),
        file_path
      )
      job_id <- paste0(
        "jsonl-",
        substr(
          digest::digest(
            list(
              file_path,
              digest::digest(file = file_path, algo = "sha256"),
              target_model
            ),
            algo = "sha256"
          ),
          1L,
          12L
        )
      )
      new_finetune_job(
        id = job_id,
        backend = "jsonl",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = target_model,
        n_examples = length(dataset),
        dataset_path = normalizePath(file_path, mustWork = FALSE),
        metrics = list(train_kwargs = train_kwargs)
      )
    },
    poll = function(job) job,
    cancel = function(job) {
      job$status <- "cancelled"
      job
    },
    as_chat = function(job, template_chat = NULL) {
      if (is.function(chat_factory)) {
        return(chat_factory(job, template_chat))
      }
      NULL
    }
  )
}

#' @rdname finetune_backend
#' @export
finetune_openai_backend <- function(
  api_key = NULL,
  base_url = "https://api.openai.com/v1",
  poll_interval = 10,
  max_wait = 7200,
  .transport = NULL
) {
  if (
    !is.character(base_url) ||
      length(base_url) != 1L ||
      is.na(base_url) ||
      !nzchar(trimws(base_url))
  ) {
    cli::cli_abort(
      "{.arg base_url} must be a single non-empty URL",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (
    !is.numeric(poll_interval) ||
      length(poll_interval) != 1L ||
      is.na(poll_interval) ||
      poll_interval < 0
  ) {
    cli::cli_abort(
      "{.arg poll_interval} must be a non-negative number",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (
    !is.numeric(max_wait) ||
      length(max_wait) != 1L ||
      is.na(max_wait) ||
      max_wait <= 0
  ) {
    cli::cli_abort(
      "{.arg max_wait} must be a positive number",
      class = "dsprrr_finetune_backend_error"
    )
  }
  if (!is.null(.transport) && !is.function(.transport)) {
    cli::cli_abort(
      "{.arg .transport} must be a function or NULL",
      class = "dsprrr_finetune_backend_error"
    )
  }

  base_url <- sub("/+$", "", trimws(base_url))

  resolve_key <- function() {
    key <- api_key %||% Sys.getenv("OPENAI_API_KEY", unset = "")
    if (!is.character(key) || length(key) != 1L || !nzchar(trimws(key))) {
      cli::cli_abort(
        c(
          "OpenAI fine-tuning backend requires an API key",
          "i" = "Supply {.arg api_key} or set the {.envvar OPENAI_API_KEY} environment variable."
        ),
        class = "dsprrr_finetune_auth_error"
      )
    }
    trimws(key)
  }

  perform_req <- function(req) {
    resp <- if (is.function(.transport)) {
      .transport(req)
    } else {
      httr2::req_perform(req)
    }
    if (inherits(resp, "httr2_response")) {
      status <- httr2::resp_status(resp)
      body <- tryCatch(
        httr2::resp_body_json(resp, simplifyVector = FALSE),
        error = function(e) {
          list(error = list(message = httr2::resp_body_string(resp)))
        }
      )
      if (status >= 400L) {
        msg <- body$error$message %||% paste("HTTP", status)
        cli::cli_abort(
          c(
            "OpenAI fine-tuning API request failed (HTTP {status})",
            "x" = "{msg}"
          ),
          class = "dsprrr_finetune_http_error"
        )
      }
      return(body)
    }
    resp
  }

  map_openai_status <- function(raw_status) {
    switch(
      tolower(as.character(raw_status %||% "pending")),
      validating_files = "queued",
      queued = "queued",
      running = "running",
      succeeded = "succeeded",
      failed = "failed",
      cancelled = "cancelled",
      "pending"
    )
  }

  finetune_backend(
    name = "openai",
    start = function(dataset, target_model, train_kwargs, metadata) {
      if (
        !is.character(target_model) ||
          length(target_model) != 1L ||
          is.na(target_model) ||
          !nzchar(trimws(target_model))
      ) {
        cli::cli_abort(
          "OpenAI fine-tuning requires a non-empty {.arg target_model}",
          class = "dsprrr_finetune_backend_error"
        )
      }
      key <- resolve_key()
      tmp_file <- tempfile(pattern = "dsprrr-openai-sft-", fileext = ".jsonl")
      on.exit(unlink(tmp_file), add = TRUE)
      artifact_write_lines(finetune_jsonl_lines(dataset), tmp_file)

      rlang::check_installed(
        "curl",
        reason = "for uploading OpenAI fine-tuning datasets"
      )
      upload_req <- httr2::request(paste0(base_url, "/files")) |>
        httr2::req_headers(Authorization = paste("Bearer", key)) |>
        httr2::req_body_multipart(
          purpose = "fine-tune",
          file = curl::form_file(tmp_file, type = "application/jsonl")
        )
      file_body <- perform_req(upload_req)
      file_id <- file_body$id
      if (is.null(file_id) || !nzchar(as.character(file_id))) {
        cli::cli_abort(
          "OpenAI file upload did not return a file ID",
          class = "dsprrr_finetune_http_error"
        )
      }

      job_payload <- list(
        training_file = as.character(file_id),
        model = target_model
      )
      if (is.list(train_kwargs) && length(train_kwargs) > 0L) {
        if ("hyperparameters" %in% names(train_kwargs)) {
          job_payload$hyperparameters <- train_kwargs$hyperparameters
        } else {
          hp_names <- intersect(
            names(train_kwargs),
            c("n_epochs", "batch_size", "learning_rate_multiplier")
          )
          if (length(hp_names) > 0L) {
            job_payload$hyperparameters <- train_kwargs[hp_names]
          }
        }
        if (!is.null(train_kwargs$suffix)) {
          job_payload$suffix <- as.character(train_kwargs$suffix)[[1L]]
        }
      }

      create_req <- httr2::request(paste0(base_url, "/fine_tuning/jobs")) |>
        httr2::req_headers(Authorization = paste("Bearer", key)) |>
        httr2::req_body_json(job_payload, auto_unbox = TRUE)
      job_body <- perform_req(create_req)

      new_finetune_job(
        id = job_body$id %||% "unknown",
        backend = "openai",
        status = map_openai_status(job_body$status),
        target_model = target_model,
        fine_tuned_model = job_body$fine_tuned_model %||% NULL,
        n_examples = length(dataset),
        metrics = list(
          training_file = file_id,
          poll_interval = poll_interval,
          max_wait = max_wait
        ),
        error = if (!is.null(job_body$error$message)) {
          as.character(job_body$error$message)
        } else {
          NULL
        },
        raw = job_body
      )
    },
    poll = function(job) {
      if (job$status %in% c("succeeded", "failed", "cancelled")) {
        return(job)
      }
      key <- resolve_key()
      deadline <- Sys.time() + max_wait
      current <- job
      while (!current$status %in% c("succeeded", "failed", "cancelled")) {
        if (Sys.time() > deadline) {
          cli::cli_abort(
            "OpenAI fine-tuning job {.val {current$id}} timed out after {max_wait} seconds",
            class = "dsprrr_finetune_timeout_error"
          )
        }
        if (poll_interval > 0) {
          Sys.sleep(poll_interval)
        }
        poll_req <- httr2::request(paste0(
          base_url,
          "/fine_tuning/jobs/",
          current$id
        )) |>
          httr2::req_headers(Authorization = paste("Bearer", key))
        body <- perform_req(poll_req)
        current$status <- map_openai_status(body$status)
        current$fine_tuned_model <- body$fine_tuned_model %||%
          current$fine_tuned_model
        if (!is.null(body$error$message)) {
          current$error <- as.character(body$error$message)
        }
        current$raw <- body
      }
      current
    },
    cancel = function(job) {
      key <- resolve_key()
      cancel_req <- httr2::request(paste0(
        base_url,
        "/fine_tuning/jobs/",
        job$id,
        "/cancel"
      )) |>
        httr2::req_headers(Authorization = paste("Bearer", key)) |>
        httr2::req_method("POST")
      body <- perform_req(cancel_req)
      job$status <- map_openai_status(body$status %||% "cancelled")
      job$raw <- body
      job
    },
    as_chat = function(job, template_chat = NULL) {
      model_id <- job$fine_tuned_model
      if (
        !is.character(model_id) ||
          length(model_id) != 1L ||
          is.na(model_id) ||
          !nzchar(model_id)
      ) {
        return(NULL)
      }
      key <- api_key %||% Sys.getenv("OPENAI_API_KEY", unset = "")
      if (nzchar(key)) {
        suppressWarnings(ellmer::chat_openai(
          model = model_id,
          base_url = base_url,
          api_key = key
        ))
      } else {
        suppressWarnings(ellmer::chat_openai(
          model = model_id,
          base_url = base_url
        ))
      }
    }
  )
}

#' @export
print.dsprrr_finetune_backend <- function(x, ...) {
  cli::cli_h3("dsprrr Fine-Tuning Backend")
  cli::cli_text("{.field name}: {x$name}")
  invisible(x)
}

#' @export
print.dsprrr_finetune_job <- function(x, ...) {
  cli::cli_h3("dsprrr Fine-Tuning Job")
  cli::cli_text("{.field id}: {x$id}")
  cli::cli_text("{.field backend}: {x$backend}")
  cli::cli_text("{.field status}: {x$status}")
  if (!is.null(x$target_model)) {
    cli::cli_text("{.field target_model}: {x$target_model}")
  }
  if (!is.null(x$fine_tuned_model)) {
    cli::cli_text("{.field fine_tuned_model}: {x$fine_tuned_model}")
  }
  cli::cli_text("{.field n_examples}: {x$n_examples}")
  if (!is.null(x$dataset_path)) {
    cli::cli_text("{.field dataset_path}: {x$dataset_path}")
  }
  invisible(x)
}
