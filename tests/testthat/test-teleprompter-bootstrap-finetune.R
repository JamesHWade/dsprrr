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
      new_test_chat(
        model = m,
        chat_structured = function(prompt, type, ...) {
          stats::setNames(list(m), names(type@properties))
        }
      )
    }
  )
  pipe_prog$chat <- teacher_chat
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

  predict_rows <- function(...) {
    run_dataset(
      comp_sep,
      unlabeled,
      ...,
      .return_format = "structured",
      .progress = FALSE,
      .cache = FALSE
    )
  }
  rows <- predict_rows()
  for (i in seq_len(nrow(rows))) {
    expect_identical(rows$.metadata[[i]]$models, assigned_models)
    expect_identical(rows$result[[i]]$answer, assigned_models[[2L]])
  }
  expect_false(identical(rows$.chat[[1L]], rows$.chat[[2L]]))
  expect_false(identical(rows$.chat[[1L]], comp_sep$steps[[2L]]@module$chat))

  comp_sep$chat <- NULL
  local_lm(teacher_chat)
  scoped <- predict_rows()
  override <- predict_rows(.llm = teacher_chat)
  for (i in seq_len(nrow(scoped))) {
    expect_identical(scoped$.metadata[[i]]$models, assigned_models)
    expect_identical(override$result[[i]]$answer, "finalized")
  }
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

test_that("cached training messages match the adapter's inference request", {
  make_chat <- function() {
    chat <- new_test_chat(
      clone = function(deep = TRUE) make_chat(),
      chat = function(prompt, ...) {
        sent <<- list(
          list(role = "system", content = chat$get_system_prompt()),
          list(role = "user", content = prompt)
        )
        if (S7::S7_inherits(adapter, ChatAdapter)) {
          "[[ ## answer ## ]]\nok\n[[ ## completed ## ]]"
        } else {
          '{"answer":"ok"}'
        }
      }
    )
    chat
  }
  for (adapter in list(
    ChatAdapter(fallback = FALSE),
    JSONAdapter(use_native_structured_output = FALSE)
  )) {
    for (prefix in c("instructions", "instructions_and_demos")) {
      predictor <- module(
        signature("q -> answer", instructions = "Answer briefly."),
        template = "Question: {q}",
        demos = list(list(
          inputs = list(q = "demo"),
          output = list(answer = "example")
        )),
        config = list(
          adapter = adapter,
          prompt_cache = prompt_cache_control(prefix = prefix)
        )
      )
      sent <- NULL
      output <- run(predictor, q = "hi", .llm = make_chat(), .cache = FALSE)
      record <- finetune_format_chat_record(
        predictor,
        list(q = "hi"),
        output,
        strip_demos = FALSE
      )
      expect_identical(record$messages[1:2], sent)
    }
  }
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

test_that("BootstrapFinetune formats records through active adapters and rejects custom adapters", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  trainset <- data.frame(
    question = c("What is 2+2?", "Capital of France?"),
    answer = c("4", "Paris"),
    stringsAsFactors = FALSE
  )

  # 1. ChatAdapter formats both user prompt and [[ ## field ## ]] assistant target
  chat_mod <- module(
    signature(
      inputs = list(input("question")),
      output_type = ellmer::type_object(answer = ellmer::type_string()),
      instructions = "Answer concisely."
    ),
    config = list(adapter = ChatAdapter())
  )
  captured_chat <- NULL
  chat_backend <- finetune_backend(
    name = "capture_chat",
    start = function(dataset, target_model, train_kwargs, metadata) {
      captured_chat <<- dataset
      new_finetune_job(
        id = "ft-chat",
        backend = "capture_chat",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:chat-adapter"
      )
    }
  )
  chat_llm <- new_test_chat(
    chat = function(prompt, ...) {
      ans <- if (grepl("2\\+2", prompt)) "4" else "Paris"
      paste0("[[ ## answer ## ]]\n", ans, "\n[[ ## completed ## ]]")
    }
  )

  compile(
    chat_mod,
    BootstrapFinetune(
      metric = metric_exact_match(field = "answer"),
      backend = chat_backend
    ),
    trainset,
    .llm = chat_llm
  )

  expect_length(captured_chat, 2L)
  for (rec in captured_chat) {
    msgs <- rec$messages
    user_msg <- msgs[[length(msgs) - 1L]]$content
    asst_msg <- msgs[[length(msgs)]]$content
    expect_match(user_msg, "[[ ## answer ## ]]", fixed = TRUE)
    expect_match(asst_msg, "[[ ## answer ## ]]", fixed = TRUE)
    expect_match(asst_msg, "[[ ## completed ## ]]", fixed = TRUE)
    parsed <- adapter_parse(
      ChatAdapter(),
      asst_msg,
      chat_mod$signature@output_type
    )
    expect_true(parsed$answer %in% c("4", "Paris"))
  }

  # 2. JSONAdapter(use_native_structured_output = FALSE) formats prompt and JSON output
  json_mod <- module(
    signature(
      inputs = list(input("question")),
      output_type = ellmer::type_object(answer = ellmer::type_string()),
      instructions = "Answer as JSON."
    ),
    config = list(adapter = JSONAdapter(use_native_structured_output = FALSE))
  )
  captured_json <- NULL
  json_backend <- finetune_backend(
    name = "capture_json",
    start = function(dataset, target_model, train_kwargs, metadata) {
      captured_json <<- dataset
      new_finetune_job(
        id = "ft-json",
        backend = "capture_json",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:json-adapter"
      )
    }
  )
  json_llm <- new_test_chat(
    chat = function(prompt, ...) {
      ans <- if (grepl("2\\+2", prompt)) "4" else "Paris"
      sprintf('{"answer":"%s"}', ans)
    }
  )

  compile(
    json_mod,
    BootstrapFinetune(
      metric = metric_exact_match(field = "answer"),
      backend = json_backend
    ),
    trainset,
    .llm = json_llm
  )
  expect_length(captured_json, 2L)
  for (rec in captured_json) {
    msgs <- rec$messages
    expect_match(
      msgs[[length(msgs) - 1L]]$content,
      "Return ONLY the JSON object.",
      fixed = TRUE
    )
    parsed <- adapter_parse(
      JSONAdapter(use_native_structured_output = FALSE),
      msgs[[length(msgs)]]$content,
      json_mod$signature@output_type
    )
    expect_true(parsed$answer %in% c("4", "Paris"))
  }

  # 3. Unsupported custom Adapter subclass is rejected before provider work
  custom_adapter_cls <- S7::new_class("TestCustomAdapter", parent = Adapter)
  S7::method(adapter_format, custom_adapter_cls) <- function(
    adapter,
    signature,
    inputs,
    ...
  ) {
    "test"
  }
  S7::method(adapter_parse, custom_adapter_cls) <- function(
    adapter,
    response,
    output_type,
    ...
  ) {
    list(answer = response)
  }
  custom_mod <- module(
    signature("question -> answer"),
    config = list(adapter = custom_adapter_cls())
  )
  custom_calls <- 0L
  expect_error(
    compile(
      custom_mod,
      BootstrapFinetune(backend = chat_backend),
      trainset,
      .llm = new_test_chat(chat = function(...) {
        custom_calls <<- custom_calls + 1L
        "ignored"
      })
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_identical(custom_calls, 0L)
})

test_that("BootstrapFinetune exports whole-object targets without hidden fields", {
  schema <- ellmer::type_object(hidden = ellmer::type_ignore())
  schema@additional_properties <- TRUE
  sig <- Signature(inputs = list(input("text")), output_type = schema)
  for (adapter in list(
    ChatAdapter(),
    JSONAdapter(use_native_structured_output = FALSE)
  )) {
    mod <- module(sig, config = list(adapter = adapter))
    for (value in list(
      list(answer = "nested", other = NULL, hidden = "skip"),
      list()
    )) {
      record <- finetune_format_chat_record(mod, list(text = "example"), value)
      target <- record$messages[[length(record$messages)]]$content
      expected <- if (length(value)) {
        '{"answer":"nested","other":null}'
      } else {
        "{}"
      }
      if (S7::S7_inherits(adapter, ChatAdapter)) {
        prompt <- record$messages[[length(record$messages) - 1L]]$content
        expect_match(prompt, "[[ ## answer ## ]]", fixed = TRUE)
        expected <- paste(
          "[[ ## answer ## ]]",
          expected,
          "[[ ## completed ## ]]",
          sep = "\n"
        )
      }
      expect_identical(target, expected)
    }
  }
})

test_that("BootstrapFinetune keeps fieldless ChatAdapter demos aligned with targets", {
  schema <- ellmer::TypeObject(additional_properties = TRUE)
  sig <- Signature(inputs = list(input("text")), output_type = schema)
  mod <- module(sig, config = list(adapter = ChatAdapter()))
  value <- list(extra = NULL)
  mod$demos <- list(list(inputs = list(text = "sample"), output = value))
  record <- finetune_format_chat_record(
    mod,
    list(text = "example"),
    value,
    strip_demos = FALSE
  )
  prompt <- record$messages[[length(record$messages) - 1L]]$content
  target <- record$messages[[length(record$messages)]]$content
  expect_match(prompt, target, fixed = TRUE)
  expect_match(target, '{"extra":null}', fixed = TRUE)
})

test_that("BootstrapFinetune keeps explicit optional nulls in adapter targets", {
  schema <- ellmer::type_object(
    answer = ellmer::type_integer(),
    note = ellmer::type_object(text = ellmer::type_string(), .required = FALSE),
    details = ellmer::type_object(
      source = ellmer::type_string(required = FALSE)
    )
  )
  sig <- Signature(inputs = list(input("q")), output_type = schema)
  value <- list(answer = 4L, note = NULL, details = list(source = NULL))
  for (adapter in list(
    ChatAdapter(),
    JSONAdapter(),
    JSONAdapter(use_native_structured_output = FALSE)
  )) {
    mod <- module(sig, config = list(adapter = adapter))
    record <- finetune_format_chat_record(mod, list(q = "example"), value)
    target <- record$messages[[length(record$messages)]]$content
    if (S7::S7_inherits(adapter, ChatAdapter)) {
      expect_identical(
        target,
        paste(
          "[[ ## answer ## ]]",
          "4",
          "[[ ## note ## ]]",
          "null",
          "[[ ## details ## ]]",
          '{"source":null}',
          "[[ ## completed ## ]]",
          sep = "\n"
        )
      )
    } else {
      expect_identical(
        jsonlite::fromJSON(target, simplifyVector = FALSE),
        value
      )
    }
  }
})

test_that("BootstrapFinetune preserves pre-decoding decision probability evidence", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  sig <- signature(
    inputs = list(input("issue")),
    output_type = ellmer::type_object(
      urgent = ellmer::type_boolean("Requires immediate attention?")
    )
  )
  dec_mod <- module(sig) |>
    with_decisions(urgent = decision_bool(threshold = 0.8))

  captured <- NULL
  backend <- finetune_backend(
    name = "capture_dec",
    start = function(dataset, target_model, train_kwargs, metadata) {
      captured <<- dataset
      new_finetune_job(
        id = "ft-dec",
        backend = "capture_dec",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:dec-model"
      )
    }
  )

  trainset <- data.frame(
    issue = c("Database down", "Typo in footer"),
    urgent = c(TRUE, FALSE),
    stringsAsFactors = FALSE
  )

  dec_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      prob <- if (grepl("Database down", prompt, fixed = TRUE)) 0.94 else 0.12
      list(urgent = list(probability = prob))
    }
  )

  compile(
    dec_mod,
    BootstrapFinetune(
      metric = function(pred, expected_row) {
        as.numeric(identical(pred$urgent, expected_row$urgent))
      },
      backend = backend
    ),
    trainset,
    .llm = dec_chat
  )

  expect_length(captured, 2L)
  for (rec in captured) {
    asst_json <- jsonlite::fromJSON(
      rec$messages[[length(rec$messages)]]$content,
      simplifyVector = FALSE
    )
    expect_true(is.list(asst_json$urgent))
    expect_true(is.numeric(asst_json$urgent$probability))
    decoded <- dsprrr:::decision_decode_response(
      asst_json,
      module_decisions(dec_mod)
    )
    expect_type(decoded$output$urgent, "logical")
  }

  # Also works cleanly when paired with ChatAdapter()
  dec_chat_mod <- module(sig, config = list(adapter = ChatAdapter())) |>
    with_decisions(urgent = decision_bool(threshold = 0.8))
  captured_chat_dec <- NULL
  backend_chat_dec <- finetune_backend(
    name = "capture_chat_dec",
    start = function(dataset, target_model, train_kwargs, metadata) {
      captured_chat_dec <<- dataset
      new_finetune_job(
        id = "ft-chat-dec",
        backend = "capture_chat_dec",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:chat-dec"
      )
    }
  )
  compile(
    dec_chat_mod,
    BootstrapFinetune(
      metric = function(pred, expected_row) {
        as.numeric(identical(pred$urgent, expected_row$urgent))
      },
      backend = backend_chat_dec
    ),
    trainset,
    .llm = new_test_chat(chat = function(prompt, ...) {
      prob <- if (grepl("Database down", prompt, fixed = TRUE)) 0.94 else 0.12
      sprintf(
        '[[ ## urgent ## ]]\n{"probability":%s}\n[[ ## completed ## ]]',
        prob
      )
    })
  )
  expect_length(captured_chat_dec, 2L)
  req_type <- dsprrr:::decision_request_type(
    dec_chat_mod$signature@output_type,
    module_decisions(dec_chat_mod)
  )
  for (rec in captured_chat_dec) {
    parsed <- adapter_parse(
      ChatAdapter(),
      rec$messages[[length(rec$messages)]]$content,
      req_type
    )
    expect_true(is.numeric(parsed$urgent$probability))
    decoded <- dsprrr:::decision_decode_response(
      parsed,
      module_decisions(dec_chat_mod)
    )
    expect_type(decoded$output$urgent, "logical")
  }

  # Teacher missing matching with_decisions() is rejected before provider calls
  plain_teacher <- module(sig)
  teacher_calls <- 0L
  expect_error(
    compile(
      dec_mod,
      BootstrapFinetune(backend = backend),
      trainset,
      teacher = plain_teacher,
      .llm = new_test_chat(chat_structured = function(...) {
        teacher_calls <<- teacher_calls + 1L
        list(urgent = TRUE)
      })
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_identical(teacher_calls, 0L)
})

test_that("BootstrapFinetune exports evidence only for student decisions", {
  local_reset_cache()
  sig <- signature(
    inputs = list(input("issue")),
    output_type = ellmer::type_object(
      urgent = ellmer::type_boolean("Does this need immediate attention?"),
      label = ellmer::type_enum(c("billing", "technical"), "Who can help?")
    )
  )
  student <- with_decisions(module(sig), urgent = decision_bool())
  teacher <- with_decisions(
    module(sig),
    urgent = decision_bool(),
    label = decision_choice()
  )
  chat <- new_test_chat(chat_structured = function(...) {
    list(
      urgent = list(probability = 0.9),
      label = list(
        probabilities = list(billing = 0.2, technical = 0.8),
        confidence = 0.8
      )
    )
  })
  backend <- finetune_jsonl_backend(dir = withr::local_tempdir())
  compiled <- compile(
    student,
    BootstrapFinetune(backend = backend),
    data.frame(issue = "Service outage"),
    teacher = teacher,
    .llm = chat
  )
  jobs <- optimization_result(compiled)$extensions$bootstrap_finetune$jobs
  record <- jsonlite::fromJSON(
    readLines(jobs$multitask$dataset_path),
    simplifyVector = FALSE
  )
  reply <- record$messages[[length(record$messages)]]$content
  target <- jsonlite::fromJSON(reply, simplifyVector = FALSE)
  expect_identical(target$urgent, list(probability = 0.9))
  expect_identical(target$label, "technical")
})

test_that("BootstrapFinetune preserves singleton schema arrays and rejects submit-finalized ReAct targets", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  arr_sig <- signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      label = ellmer::type_string(),
      tags = ellmer::type_array(ellmer::type_string())
    )
  )
  trainset <- data.frame(text = "green apple", stringsAsFactors = FALSE)

  # 1. Native structured output preserves singleton array ["green"] while keeping scalar "fruit"
  native_mod <- module(arr_sig)
  captured_native <- NULL
  capture_be <- function(sink_fn) {
    finetune_backend(
      name = "cap_arr",
      start = function(dataset, target_model, train_kwargs, metadata) {
        sink_fn(dataset)
        new_finetune_job(
          id = "ft-arr",
          backend = "cap_arr",
          status = "succeeded",
          target_model = target_model,
          fine_tuned_model = "ft:arr"
        )
      }
    )
  }
  compile(
    native_mod,
    BootstrapFinetune(
      backend = capture_be(function(d) {
        captured_native <<- d
      })
    ),
    trainset,
    .llm = new_test_chat(chat_structured = function(...) {
      list(label = "fruit", tags = "green")
    })
  )
  native_asst <- captured_native[[1L]]$messages[[
    length(captured_native[[1L]]$messages)
  ]]$content
  expect_identical(native_asst, '{"label":"fruit","tags":["green"]}')

  # 2. JSONAdapter(use_native_structured_output = FALSE) also preserves ["green"]
  json_mod <- module(
    arr_sig,
    config = list(adapter = JSONAdapter(use_native_structured_output = FALSE))
  )
  captured_json <- NULL
  compile(
    json_mod,
    BootstrapFinetune(
      backend = capture_be(function(d) {
        captured_json <<- d
      })
    ),
    trainset,
    .llm = new_test_chat(chat = function(...) {
      '{"label":"fruit","tags":["green"]}'
    })
  )
  json_asst <- captured_json[[1L]]$messages[[
    length(captured_json[[1L]]$messages)
  ]]$content
  expect_identical(json_asst, '{"label":"fruit","tags":["green"]}')

  # 3. ChatAdapter also formats singleton array as valid JSON ["green"] that round-trips
  chat_mod <- module(arr_sig, config = list(adapter = ChatAdapter()))
  captured_chat <- NULL
  compile(
    chat_mod,
    BootstrapFinetune(
      backend = capture_be(function(d) {
        captured_chat <<- d
      })
    ),
    trainset,
    .llm = new_test_chat(chat = function(...) {
      '[[ ## label ## ]]\nfruit\n[[ ## tags ## ]]\n["green"]\n[[ ## completed ## ]]'
    })
  )
  chat_asst <- captured_chat[[1L]]$messages[[
    length(captured_chat[[1L]]$messages)
  ]]$content
  expect_match(chat_asst, '["green"]', fixed = TRUE)
  parsed_chat <- adapter_parse(ChatAdapter(), chat_asst, arr_sig@output_type)
  expect_identical(parsed_chat$label, "fruit")

  # 4. Submit-finalized ReAct targets are rejected before any provider call
  submit_react <- react("text -> label: string", finalization = "submit")
  react_calls <- 0L
  expect_error(
    compile(
      submit_react,
      BootstrapFinetune(backend = capture_be(function(d) NULL)),
      trainset,
      .llm = new_test_chat(chat = function(...) {
        react_calls <<- react_calls + 1L
        "should not run"
      })
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_identical(react_calls, 0L)
})

test_that("BootstrapFinetune unwraps list-column cells and validates teacher/student decision schemas", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. List-column inputs (e.g. character vector or multimodal Content) are unwrapped per row
  img <- ellmer::ContentImageRemote("https://example.com/pic.png", "auto")
  trainset_list <- tibble::tibble(
    tags = list(c("alpha", "beta")),
    image = list(img)
  )
  seen_args <- NULL
  mod_list <- module(signature(
    inputs = list(input("tags"), input("image")),
    output_type = ellmer::type_object(answer = ellmer::type_string())
  ))
  captured_list <- NULL
  cap_backend <- finetune_backend(
    name = "cap_list",
    start = function(dataset, target_model, train_kwargs, metadata) {
      captured_list <<- dataset
      new_finetune_job(
        id = "ft-list",
        backend = "cap_list",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:list"
      )
    }
  )
  compile(
    mod_list,
    BootstrapFinetune(backend = cap_backend),
    trainset_list,
    .llm = new_test_chat(chat_structured = function(...) {
      seen_args <<- list(...)
      list(answer = "ok")
    })
  )
  # Image attachment must be detected directly as a ContentImageRemote (not wrapped in a list)
  expect_true(any(vapply(
    seen_args,
    inherits,
    logical(1),
    "ellmer::ContentImageRemote"
  )))
  expect_length(captured_list, 1L)

  # Exported user message preserves multimodal image attachment parts
  user_msg_parts <- captured_list[[1L]]$messages[[1L]]$content
  expect_true(is.list(user_msg_parts))
  expect_length(user_msg_parts, 2L)
  expect_identical(user_msg_parts[[1L]]$type, "text")
  expect_identical(user_msg_parts[[2L]]$type, "image_url")
  expect_identical(
    user_msg_parts[[2L]]$image_url$url,
    "https://example.com/pic.png"
  )
  expect_identical(user_msg_parts[[2L]]$image_url$detail, "auto")

  # Inline image and PDF attachments also serialize cleanly, while unknown Content rejects
  inline_img <- ellmer::ContentImageInline("image/png", "AAAA")
  pdf_doc <- ellmer::ContentPDF("application/pdf", "JVBERg==", "doc.pdf")
  rec_mm <- dsprrr:::finetune_format_chat_record(
    mod_list,
    inputs = list(tags = "x", image = inline_img, doc = pdf_doc),
    output = list(answer = "ok")
  )
  mm_parts <- rec_mm$messages[[1L]]$content
  expect_identical(mm_parts[[2L]]$type, "image_url")
  expect_identical(mm_parts[[2L]]$image_url$url, "data:image/png;base64,AAAA")
  expect_identical(mm_parts[[3L]]$type, "file")
  expect_identical(mm_parts[[3L]]$file$filename, "doc.pdf")
  expect_identical(
    mm_parts[[3L]]$file$file_data,
    "data:application/pdf;base64,JVBERg=="
  )

  unsupported_content <- structure(
    list(),
    class = c("CustomContent", "ellmer::Content")
  )
  expect_error(
    dsprrr:::finetune_format_chat_record(
      mod_list,
      inputs = list(tags = "x", image = unsupported_content),
      output = list(answer = "ok")
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )

  # 2. Same decision kind but mismatched choice options / score levels are rejected upfront
  student_choice <- module(signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      verdict = ellmer::type_enum(c("accept", "reject"), "Verdict?")
    )
  )) |>
    with_decisions(verdict = decision_choice())
  teacher_choice <- module(signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      verdict = ellmer::type_enum(c("yes", "no"), "Verdict?")
    )
  )) |>
    with_decisions(verdict = decision_choice())

  choice_calls <- 0L
  expect_error(
    compile(
      student_choice,
      BootstrapFinetune(backend = cap_backend),
      data.frame(text = "sample", stringsAsFactors = FALSE),
      teacher = teacher_choice,
      .llm = new_test_chat(chat_structured = function(...) {
        choice_calls <<- choice_calls + 1L
        list(
          verdict = list(
            probabilities = list(yes = 0.9, no = 0.1),
            confidence = 0.9
          )
        )
      })
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_identical(choice_calls, 0L)

  student_score <- module(signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      severity = ellmer::type_enum(c("low", "medium", "high"), "Severity?")
    )
  )) |>
    with_decisions(severity = decision_score())
  teacher_score <- module(signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      severity = ellmer::type_enum(c("low", "high"), "Severity?")
    )
  )) |>
    with_decisions(severity = decision_score())

  expect_error(
    compile(
      student_score,
      BootstrapFinetune(backend = cap_backend),
      data.frame(text = "sample", stringsAsFactors = FALSE),
      teacher = teacher_score,
      .llm = new_test_chat()
    ),
    class = "dsprrr_optimizer_ineligible_error"
  )
})

test_that("BootstrapFinetune isolates teacher Chat history per training row", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  seen_turns_before <- integer()
  StatefulTestChat <- R6::R6Class(
    "Chat",
    inherit = TestChat,
    public = list(
      chat_structured = function(prompt, type = NULL, ...) {
        seen_turns_before <<- c(seen_turns_before, length(self$turns))
        self$turns <- c(
          self$turns,
          list(
            ellmer::UserTurn(contents = list(ellmer::ContentText(prompt))),
            ellmer::AssistantTurn(
              contents = list(ellmer::ContentText('{"answer":"ok"}'))
            )
          )
        )
        list(answer = "ok")
      }
    ),
    lock_objects = FALSE
  )

  trainset <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("ok", "ok", "ok"),
    stringsAsFactors = FALSE
  )
  cap_backend <- finetune_backend(
    name = "iso_cap",
    start = function(dataset, target_model, train_kwargs, metadata) {
      new_finetune_job(
        id = "ft-iso",
        backend = "iso_cap",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:iso"
      )
    }
  )

  # 1. Explicit .llm is isolated per row and caller Chat is never mutated
  caller_chat <- StatefulTestChat$new(
    turns = list(
      ellmer::UserTurn(contents = list(ellmer::ContentText("prior")))
    )
  )
  mod <- module(signature("question -> answer"))
  compile(
    mod,
    BootstrapFinetune(backend = cap_backend),
    trainset,
    .llm = caller_chat
  )
  expect_identical(seen_turns_before, c(0L, 0L, 0L))
  expect_length(caller_chat$get_turns(), 1L)

  # 2. Module-bound Chat is also isolated per row when .llm is omitted
  seen_turns_before <- integer()
  bound_chat <- StatefulTestChat$new()
  mod_bound <- module(signature("question -> answer"), chat = bound_chat)
  compile(
    mod_bound,
    BootstrapFinetune(backend = cap_backend),
    trainset
  )
  expect_identical(seen_turns_before, c(0L, 0L, 0L))
  expect_length(bound_chat$get_turns(), 0L)
})

test_that("BootstrapFinetune unwraps list-column cells in data-frame array-of-object outputs", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  sig <- signature(
    inputs = list(input("text")),
    output_type = ellmer::type_object(
      items = ellmer::type_array(
        ellmer::type_object(
          name = ellmer::type_string(),
          tags = ellmer::type_array(ellmer::type_string())
        )
      )
    )
  )
  df_items <- tibble::tibble(
    name = c("apple", "pear"),
    tags = list(c("red", "green"), "yellow")
  )
  captured <- NULL
  cap_be <- finetune_backend(
    name = "cap_df_arr",
    start = function(dataset, target_model, train_kwargs, metadata) {
      captured <<- dataset
      new_finetune_job(
        id = "ft-df-arr",
        backend = "cap_df_arr",
        status = "succeeded",
        target_model = target_model,
        fine_tuned_model = "ft:df-arr"
      )
    }
  )
  compile(
    module(sig),
    BootstrapFinetune(backend = cap_be),
    data.frame(text = "fruit basket", stringsAsFactors = FALSE),
    .llm = new_test_chat(chat_structured = function(...) {
      list(items = df_items)
    })
  )
  asst <- captured[[1L]]$messages[[length(captured[[1L]]$messages)]]$content
  expect_identical(
    asst,
    '{"items":[{"name":"apple","tags":["red","green"]},{"name":"pear","tags":["yellow"]}]}'
  )
})

test_that("colliding training labels preserve each completed export", {
  dir <- withr::local_tempdir()
  backend <- finetune_jsonl_backend(dir)
  write_job <- function(label, text) {
    backend$start(
      list(list(messages = list(list(role = "user", content = text)))),
      "m",
      list(),
      list(job_name = label)
    )
  }
  a <- write_job("a/b", "alpha")
  b <- write_job("a b", "bravo")
  expect_identical(basename(a$dataset_path), "a_b.jsonl")
  expect_false(identical(a$id, b$id))
  expect_match(readLines(a$dataset_path), "alpha")
  expect_match(readLines(b$dataset_path), "bravo")
  before <- list.files(dir, all.files = TRUE)
  local_mocked_bindings(artifact_write_lines = function(lines, path) {
    writeLines("partial", path)
    stop("disk full")
  })
  expect_error(write_job("a/b", "gamma"), "disk full")
  expect_identical(list.files(dir, all.files = TRUE), before)
  expect_match(readLines(a$dataset_path), "alpha")
})

test_that("training exports recheck the destination after obtaining its lock", {
  dir <- withr::local_tempdir()
  dest <- file.path(dir, "train.jsonl")
  # Let a second writer finish just before this writer acquires the lock.
  # Override dir.create only on this copy of the publisher.
  publish <- publish_training_jsonl
  environment(publish) <- rlang::env(
    environment(publish),
    dir.create = function(path, ...) {
      if (identical(path, paste0(dest, ".lock"))) {
        publish_training_jsonl('{"job":1}', dest)
      }
      base::dir.create(path, ...)
    }
  )

  other <- publish('{"job":2}', dest)
  expect_identical(readLines(dest), '{"job":1}')
  expect_identical(readLines(other), '{"job":2}')
  expect_setequal(list.files(dir), basename(c(dest, other)))
})
