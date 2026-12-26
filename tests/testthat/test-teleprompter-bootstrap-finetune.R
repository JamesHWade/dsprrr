# Tests for BootstrapFinetune teleprompter and fine-tuning backends (#232)

test_that("BootstrapFinetune validates properties and prints cleanly", {
  tp <- BootstrapFinetune(
    metric = metric_exact_match(field = "answer"),
    target_model = "gpt-4o-mini-2024-07-18",
    multitask = TRUE,
    train_kwargs = list(n_epochs = 2L)
  )
  expect_s3_class(tp, "dsprrr::BootstrapFinetune")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_identical(tp@target_model, "gpt-4o-mini-2024-07-18")
  expect_true(tp@multitask)
  expect_true(tp@strip_demos)
  expect_message(print(tp), "BootstrapFinetune")

  expect_error(BootstrapFinetune(backend = list()), "dsprrr_finetune_backend")
  expect_error(BootstrapFinetune(target_model = ""), "non-empty string")
  expect_error(BootstrapFinetune(train_kwargs = list(1L, 2L)), "named list")
})

test_that("BootstrapFinetune distills filtered teacher traces to JSONL and strips demos", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  out_dir <- withr::local_tempdir()
  ft_chat <- new_test_chat(
    model = "ft:student-model-v1",
    chat_structured = function(prompt, type, ...) list(answer = "distilled")
  )
  backend <- finetune_jsonl_backend(
    dir = out_dir,
    chat_factory = function(job, template_chat) ft_chat
  )
  expect_message(print(backend), "Fine-Tuning Backend")

  # Teacher has few-shot demos; student should get demos stripped and ft_chat attached
  teacher <- module(
    signature("question -> answer", instructions = "Answer concisely."),
    demos = list(list(
      inputs = list(question = "demo_q"),
      output = list(answer = "demo_a")
    ))
  )
  student_base <- module(
    signature("question -> answer", instructions = "Answer concisely."),
    demos = teacher$demos
  )

  teacher_chat <- new_test_chat(
    model = "teacher-large",
    chat_structured = function(prompt, type, ...) {
      if (grepl("q_bad", prompt, fixed = TRUE)) {
        list(answer = "wrong")
      } else {
        list(answer = "good")
      }
    }
  )

  trainset <- data.frame(
    question = c("q1", "q_bad", "q2"),
    answer = c("good", "good", "good")
  )

  compiled <- compile(
    student_base,
    BootstrapFinetune(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      target_model = "student-small",
      strip_demos = TRUE,
      seed = 42L
    ),
    trainset,
    teacher = teacher,
    .llm = teacher_chat
  )

  # Demos stripped on fine-tuned student and ft_chat attached
  expect_length(compiled$demos, 0L)
  expect_identical(compiled$chat$get_model(), "ft:student-model-v1")

  res <- optimization_result(compiled)
  expect_identical(res$optimizer, "BootstrapFinetune")
  expect_identical(res$status, "completed")
  ext <- res$extensions$bootstrap_finetune
  expect_identical(ext$n_traces_collected, 3L)
  expect_identical(ext$n_traces_kept, 2L)
  expect_identical(ext$backend, "jsonl")

  # Verify exported JSONL format matches student's canonical request layout
  # (default prompt_cache puts instructions in user message; no demos)
  jsonl_path <- ext$jobs$multitask$dataset_path
  expect_true(file.exists(jsonl_path))
  lines <- readLines(jsonl_path)
  expect_length(lines, 2L)
  parsed <- lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE)
  for (rec in parsed) {
    expect_named(rec, "messages")
    roles <- vapply(rec$messages, `[[`, character(1), "role")
    expect_identical(roles, c("user", "assistant"))
    expect_match(rec$messages[[1L]]$content, "Answer concisely.", fixed = TRUE)
    expect_false(grepl("demo_q", rec$messages[[1L]]$content, fixed = TRUE))
    expect_match(rec$messages[[2L]]$content, '"answer":"good"', fixed = TRUE)
  }

  # Artifact persistence works cleanly
  art <- program_artifact(compiled)
  expect_s3_class(art, "dsprrr_program_artifact")
})

test_that("BootstrapFinetune supports unlabeled distillation and multitask = FALSE pipelines", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  step1 <- module(signature("question -> draft", instructions = "Draft step"))
  step2 <- module(signature("draft -> answer", instructions = "Final step"))
  pipe_prog <- pipeline(step1, step2)

  teacher_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      if ("draft" %in% names(type@properties)) {
        list(draft = "drafted")
      } else {
        list(answer = "finalized")
      }
    }
  )

  # Unlabeled trainset (no answer column, metric = NULL)
  unlabeled <- data.frame(question = c("u1", "u2"))

  # Case 1: multitask = TRUE -> 1 combined job with 4 records (2 rows x 2 steps)
  dir_mt <- withr::local_tempdir()
  comp_mt <- compile(
    pipe_prog,
    BootstrapFinetune(
      metric = NULL,
      backend = finetune_jsonl_backend(dir = dir_mt),
      target_model = "small-base",
      multitask = TRUE
    ),
    unlabeled,
    .llm = teacher_chat
  )
  ext_mt <- optimization_result(comp_mt)$extensions$bootstrap_finetune
  expect_length(ext_mt$jobs, 1L)
  expect_identical(ext_mt$jobs$multitask$n_examples, 4L)

  # Case 2: multitask = FALSE -> 2 separate jobs, distinct fine-tuned chats per step
  dir_sep <- withr::local_tempdir()
  assigned_models <- character()
  sep_backend <- finetune_jsonl_backend(
    dir = dir_sep,
    chat_factory = function(job, template_chat) {
      m <- paste0("ft:", job$id)
      assigned_models <<- c(assigned_models, m)
      new_test_chat(model = m)
    }
  )
  comp_sep <- compile(
    pipe_prog,
    BootstrapFinetune(
      metric = NULL,
      backend = sep_backend,
      target_model = "small-base",
      multitask = FALSE
    ),
    unlabeled,
    .llm = teacher_chat
  )
  ext_sep <- optimization_result(comp_sep)$extensions$bootstrap_finetune
  expect_length(ext_sep$jobs, 2L)
  expect_length(assigned_models, 2L)
  expect_false(identical(
    comp_sep$steps[[1L]]@module$chat$get_model(),
    comp_sep$steps[[2L]]@module$chat$get_model()
  ))
})

test_that("finetune_openai_backend uploads, polls, attaches fine-tuned chat, and cancels cleanly", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  req_log <- list()
  poll_count <- 0L
  mock_transport <- function(req) {
    req_log[[length(req_log) + 1L]] <<- list(url = req$url, method = req$method)
    if (grepl("/files$", req$url)) {
      return(list(id = "file-abc123", object = "file"))
    }
    if (grepl("/fine_tuning/jobs$", req$url)) {
      return(list(
        id = "ftjob-xyz789",
        status = "queued",
        model = "gpt-4o-mini-2024-07-18"
      ))
    }
    if (grepl("/fine_tuning/jobs/ftjob-xyz789/cancel$", req$url)) {
      return(list(id = "ftjob-xyz789", status = "cancelled"))
    }
    if (grepl("/fine_tuning/jobs/ftjob-xyz789$", req$url)) {
      poll_count <<- poll_count + 1L
      if (poll_count == 1L) {
        return(list(id = "ftjob-xyz789", status = "running"))
      }
      return(list(
        id = "ftjob-xyz789",
        status = "succeeded",
        fine_tuned_model = "ft:gpt-4o-mini:org:custom:999"
      ))
    }
    stop("Unexpected URL: ", req$url)
  }

  backend <- finetune_openai_backend(
    api_key = "sk-test-offline",
    base_url = "https://mock.openai.local/v1",
    poll_interval = 0,
    max_wait = 30,
    .transport = mock_transport
  )

  mod <- module(signature("question -> answer", instructions = "Solve it."))
  teacher_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) list(answer = "42")
  )
  trainset <- data.frame(question = c("q1", "q2"), answer = c("42", "42"))

  compiled <- compile(
    mod,
    BootstrapFinetune(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      target_model = "gpt-4o-mini-2024-07-18",
      train_kwargs = list(n_epochs = 3L, suffix = "dsprrr")
    ),
    trainset,
    .llm = teacher_chat
  )

  expect_identical(poll_count, 2L)
  expect_identical(
    compiled$chat$get_model(),
    "ft:gpt-4o-mini:org:custom:999"
  )
  ext <- optimization_result(compiled)$extensions$bootstrap_finetune
  expect_identical(
    ext$fine_tuned_models[["multitask"]],
    "ft:gpt-4o-mini:org:custom:999"
  )

  # Cancel endpoint works cleanly
  cancelled <- backend$cancel(dsprrr:::new_finetune_job(
    id = "ftjob-xyz789",
    backend = "openai",
    status = "running"
  ))
  expect_identical(cancelled$status, "cancelled")

  # Failed cloud job raises structured error
  fail_backend <- finetune_backend(
    name = "failing",
    start = function(dataset, target_model, train_kwargs, metadata) {
      dsprrr:::new_finetune_job(
        id = "fail-1",
        backend = "failing",
        status = "failed",
        error = "dataset too small"
      )
    }
  )
  expect_error(
    compile(
      mod,
      BootstrapFinetune(
        metric = metric_exact_match(field = "answer"),
        backend = fail_backend
      ),
      trainset,
      .llm = teacher_chat
    ),
    class = "dsprrr_finetune_job_failed"
  )
})

test_that("BootstrapFinetune passes teacher trace events, charges failing metrics, rejects unsupported RAG targets, and preserves demos on export-only backends", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. metric_with_trace() receives actual teacher events (not empty/untraced)
  seen_event_counts <- integer()
  seen_trace_statuses <- character()
  trace_metric <- metric_with_trace(function(pred, expected, trace) {
    seen_event_counts <<- c(seen_event_counts, length(trace$events))
    seen_trace_statuses <<- c(seen_trace_statuses, trace$status)
    as.numeric(length(trace$events) > 0L)
  })
  demos <- list(list(
    inputs = list(question = "d1"),
    output = list(answer = "a1")
  ))
  mod <- module(
    signature("question -> answer", instructions = "Answer."),
    demos = demos
  )
  teacher_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) list(answer = "ok")
  )
  trainset <- data.frame(question = c("q1", "q2"), answer = c("ok", "ok"))

  # Export-only backend (chat_factory = NULL -> as_chat() returns NULL):
  # student demos MUST be preserved even with default strip_demos = TRUE.
  export_dir <- withr::local_tempdir()
  compiled_export <- compile(
    mod,
    BootstrapFinetune(
      metric = trace_metric,
      backend = finetune_jsonl_backend(dir = export_dir),
      strip_demos = TRUE
    ),
    trainset,
    .llm = teacher_chat
  )
  expect_identical(seen_event_counts, c(1L, 1L))
  expect_true(all(seen_trace_statuses != "untraced"))
  expect_identical(
    optimization_result(
      compiled_export
    )$extensions$bootstrap_finetune$n_traces_kept,
    2L
  )
  expect_length(compiled_export$demos, 1L)

  # Same demo preservation for multitask = FALSE export-only backend
  export_dir2 <- withr::local_tempdir()
  compiled_export_sep <- compile(
    mod,
    BootstrapFinetune(
      metric = trace_metric,
      backend = finetune_jsonl_backend(dir = export_dir2),
      multitask = FALSE,
      strip_demos = TRUE
    ),
    trainset,
    .llm = teacher_chat
  )
  expect_length(compiled_export_sep$demos, 1L)

  # 2. Failing metric still charges consumed metric_calls & provider_calls to budget
  metric_invocations <- 0L
  failing_metric <- function(pred, expected) {
    metric_invocations <<- metric_invocations + 1L
    stop("metric exploded")
  }
  compiled_fail <- suppressWarnings(compile(
    mod,
    BootstrapFinetune(
      metric = failing_metric,
      backend = finetune_jsonl_backend(dir = withr::local_tempdir())
    ),
    trainset,
    .llm = teacher_chat,
    control = optimizer_control(max_metric_calls = 1L)
  ))
  expect_identical(metric_invocations, 1L)
  expect_identical(optimization_result(compiled_fail)$budget$metric_calls, 1L)
  expect_identical(
    optimization_result(compiled_fail)$budget$stop_reason$code,
    "max_metric_calls"
  )

  # 3. Standalone RAGModule (no PredictModule target) rejected before calling teacher
  rag_mod <- rag_module(
    signature("question, context -> answer"),
    retriever = function(q) "doc"
  )
  teacher_called <- FALSE
  guard_chat <- new_test_chat(
    chat_structured = function(...) {
      teacher_called <<- TRUE
      list(answer = "should not run")
    }
  )
  expect_error(
    compile(
      rag_mod,
      BootstrapFinetune(
        backend = finetune_jsonl_backend(dir = withr::local_tempdir())
      ),
      data.frame(question = "q1", answer = "a1"),
      .llm = guard_chat
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_false(teacher_called)
})

test_that("BootstrapFinetune matches prompt_cache roles, aggregates pipeline tokens, and fails closed on teacher error", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. With prompt_cache enabled, system_prompt maps to system role matching inference
  cached_mod <- module(
    signature("question -> answer", instructions = "System role instructions."),
    config = list(prompt_cache = prompt_cache_control())
  )
  rec_cached <- dsprrr:::finetune_format_chat_record(
    cached_mod,
    list(question = "hi"),
    list(answer = "hello")
  )
  expect_identical(
    vapply(rec_cached$messages, `[[`, character(1), "role"),
    c("system", "user", "assistant")
  )
  expect_identical(
    rec_cached$messages[[1L]]$content,
    "System role instructions."
  )
  expect_false(grepl(
    "System role instructions.",
    rec_cached$messages[[2L]]$content,
    fixed = TRUE
  ))

  # 2. PipelineModule teacher aggregates per-step input/output tokens against budget
  step1 <- module(signature("question -> draft", instructions = "Draft"))
  step2 <- module(signature("draft -> answer", instructions = "Finalize"))
  pipe_prog <- pipeline(step1, step2)

  pipe_calls <- 0L
  make_token_chat <- function(turns = list()) {
    ch <- new_test_chat(turns = turns)
    override_test_chat_method(
      ch,
      "chat_structured",
      function(prompt, type, ...) {
        pipe_calls <<- pipe_calls + 1L
        out <- if ("draft" %in% names(type@properties)) {
          list(draft = "d")
        } else {
          list(answer = "ok")
        }
        ch$turns <- c(
          ch$turns,
          list(
            ellmer::UserTurn(list(ellmer::ContentText(prompt))),
            ellmer::AssistantTurn(
              list(ellmer::ContentText("ok")),
              tokens = c(10, 5, 0)
            )
          )
        )
        out
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_token_chat(turns = ch$turns)
    })
    ch
  }

  trainset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("ok", "ok", "ok")
  )
  # Each pipeline row consumes 2 steps * 10 = 20 input tokens -> max_input_tokens = 20 stops after row 1
  compiled_pipe <- compile(
    pipe_prog,
    BootstrapFinetune(
      backend = finetune_jsonl_backend(dir = withr::local_tempdir())
    ),
    trainset,
    .llm = make_token_chat(),
    control = optimizer_control(max_input_tokens = 20L)
  )
  expect_identical(pipe_calls, 2L)
  expect_identical(optimization_result(compiled_pipe)$budget$input_tokens, 20L)
  expect_identical(optimization_result(compiled_pipe)$budget$output_tokens, 10L)
  expect_identical(
    optimization_result(compiled_pipe)$budget$stop_reason$code,
    "max_input_tokens"
  )

  # 3. Teacher pipeline failing in step 2 after step 1 calls provider fails closed on max_provider_calls
  fail_calls <- 0L
  fail_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      fail_calls <<- fail_calls + 1L
      if ("draft" %in% names(type@properties)) {
        list(draft = "ok")
      } else {
        stop("step 2 exploded")
      }
    }
  )
  compiled_err <- suppressWarnings(compile(
    pipe_prog,
    BootstrapFinetune(
      backend = finetune_jsonl_backend(dir = withr::local_tempdir())
    ),
    trainset,
    .llm = fail_chat,
    control = optimizer_control(max_provider_calls = 1L)
  ))
  # Must stop after row 1 rather than looping through all 3 rows
  expect_identical(fail_calls, 2L)
  expect_identical(
    optimization_result(compiled_err)$budget$unknown_usage$provider_calls,
    1L
  )
  expect_identical(
    optimization_result(compiled_err)$budget$stop_reason$code,
    "unknown_provider"
  )
})
