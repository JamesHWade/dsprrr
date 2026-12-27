# Tests for GRPO teleprompter and provider-neutral RL training backend (#231)

test_that("GRPO validates properties and computes group-relative advantages accurately", {
  tp <- GRPO(
    metric = metric_exact_match(field = "answer"),
    num_train_steps = 3L,
    num_dspy_examples_per_grpo_step = 2L,
    num_rollouts_per_input = 4L,
    kl_coeff = 0.02
  )
  expect_s3_class(tp, "dsprrr::GRPO")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_message(print(tp), "GRPO")

  expect_error(GRPO(num_rollouts_per_input = 1L), "at least 2")
  expect_error(GRPO(kl_coeff = -0.1), "non-negative")
  expect_error(GRPO(backend = list()), "dsprrr_rl_backend")

  # Group advantage math
  adv <- dsprrr:::grpo_compute_group_advantages(c(1, 0, 1, 0), eps = 1e-8)
  expect_false(adv$zero_variance)
  expect_equal(adv$mean_reward, 0.5)
  expect_equal(sum(adv$advantages), 0, tolerance = 1e-7)
  expect_gt(adv$advantages[[1L]], 0)
  expect_lt(adv$advantages[[2L]], 0)

  # Zero-variance group detected cleanly
  zv <- dsprrr:::grpo_compute_group_advantages(c(1, 1, 1, 1))
  expect_true(zv$zero_variance)
  expect_equal(zv$advantages, c(0, 0, 0, 0))
})

test_that("GRPO executes on-policy steps, filters zero-variance groups, tears down backend, and persists artifacts", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  out_dir <- withr::local_tempdir()
  step_log <- list()
  stop_events <- character()
  call_n <- 0L

  # Policy chat: alternates right/wrong on q_var (variance > 0), always right on q_const (zero variance)
  make_policy_chat <- function(model_name) {
    new_test_chat(
      model = model_name,
      chat_structured = function(prompt, type, ...) {
        call_n <<- call_n + 1L
        if (grepl("q_const", prompt, fixed = TRUE)) {
          return(list(answer = "yes"))
        }
        # Alternate so group of 4 gets [1, 0, 1, 0]
        list(answer = if (call_n %% 2L == 1L) "yes" else "no")
      }
    )
  }

  jsonl_backend <- rl_jsonl_backend(
    dir = out_dir,
    chat_factory = function(session, model, template_chat) {
      make_policy_chat(model)
    }
  )
  expect_message(print(jsonl_backend), "RL Training Backend")

  # Wrap backend to verify teardown and inspect dispatched batches
  spy_backend <- rl_training_backend(
    name = "spy-jsonl",
    start = function(model, config) jsonl_backend$start(model, config),
    step = function(session, batch_records, step_index) {
      step_log[[length(step_log) + 1L]] <<- batch_records
      jsonl_backend$step(session, batch_records, step_index)
    },
    stop = function(session, reason) {
      stop_events <<- c(stop_events, reason)
      jsonl_backend$stop(session, reason)
    },
    as_chat = function(session, model, template_chat) {
      jsonl_backend$as_chat(session, model, template_chat)
    }
  )

  mod <- module(signature("question -> answer", instructions = "Reply yes."))
  trainset <- data.frame(
    question = c("q_var", "q_const"),
    answer = c("yes", "yes")
  )
  valset <- data.frame(question = "q_const", answer = "yes")

  compiled <- compile(
    mod,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = spy_backend,
      target_model = "policy-base",
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 2L,
      num_rollouts_per_input = 4L,
      skip_zero_variance = TRUE,
      eval_every = 1L,
      seed = 11L
    ),
    trainset = trainset,
    valset = valset,
    .llm = make_policy_chat("policy-base")
  )

  res <- optimization_result(compiled)
  expect_identical(res$optimizer, "GRPO")
  expect_identical(res$status, "completed")
  ext <- res$extensions$grpo
  expect_identical(ext$total_rollouts, 16L)
  expect_identical(ext$total_groups_used, 2L)
  expect_identical(ext$total_groups_skipped, 2L)
  expect_identical(stop_events, "completed")
  expect_length(step_log, 2L)
  # Only the 4 rollouts from q_var were sent each step (q_const was skipped!)
  expect_length(step_log[[1L]], 4L)
  expect_identical(
    vapply(step_log[[1L]][[1L]]$messages, `[[`, character(1), "role"),
    c("user", "assistant")
  )
  expect_equal(
    sum(vapply(step_log[[1L]], `[[`, numeric(1), "advantage")),
    0,
    tolerance = 1e-7
  )
  # Policy model advanced across steps
  expect_identical(ext$final_model, "policy-base:grpo-step-2")
  expect_true(file.exists(file.path(out_dir, "grpo_step_0001.jsonl")))
  expect_true(file.exists(file.path(out_dir, "grpo_step_0002.jsonl")))

  # Artifact persistence works cleanly
  art <- program_artifact(compiled)
  expect_s3_class(art, "dsprrr_program_artifact")
})

test_that("GRPO records the prepared system prompt of each predictor call", {
  seen <- character()
  make_chat <- function(system_prompt) {
    chat <- new_test_chat(
      system_prompt = system_prompt,
      chat_structured = function(prompt, type, ...) {
        seen <<- c(seen, chat$get_system_prompt())
        # The record must reflect the prompt at request time.
        chat$set_system_prompt("Changed after sampling.")
        if ("draft" %in% names(type@properties)) {
          return(list(draft = "text"))
        }
        list(answer = "yes")
      },
      clone = function(deep = TRUE) make_chat(chat$get_system_prompt())
    )
    chat
  }
  student <- pipeline(
    module(
      signature("question -> draft", instructions = "Draft an answer."),
      chat = make_chat("You write drafts.")
    ),
    module(
      signature("draft -> answer", instructions = "Answer briefly."),
      chat = make_chat("You edit drafts."),
      config = list(prompt_cache = TRUE)
    )
  )
  out_dir <- withr::local_tempdir()
  compile(
    student,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = rl_jsonl_backend(dir = out_dir),
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE
    ),
    trainset = data.frame(question = "q", answer = "yes")
  )

  lines <- readLines(file.path(out_dir, "grpo_step_0001.jsonl"))
  records <- lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE)
  expect_identical(
    seen,
    rep(c("You write drafts.", "You edit drafts.\n\nAnswer briefly."), 2L)
  )
  expect_length(records, length(seen))
  for (i in seq_along(records)) {
    messages <- records[[i]]$messages
    expect_identical(
      vapply(messages, `[[`, character(1), "role"),
      c("system", "user", "assistant")
    )
    expect_identical(messages[[1L]]$content, seen[[i]])
  }
  expect_match(
    records[[1L]]$messages[[2L]]$content,
    "Draft an answer.",
    fixed = TRUE
  )
  expect_false(grepl(
    "Answer briefly.",
    records[[2L]]$messages[[2L]]$content,
    fixed = TRUE
  ))
})

test_that("GRPO credits the sampled adapter exchanges, including JSON retries", {
  out_dir <- withr::local_tempdir()
  prompts <- character()
  bad <- "No markers here."
  native <- '{ "answer" : "yes" }'
  repaired <- 'Here is the answer: {"answer": "no"}'
  direct <- "[[ ## answer ## ]]\nyes"
  replies <- c(bad, bad, repaired, direct)
  text_calls <- 0L
  make_chat <- function() {
    chat <- new_test_chat(
      system_prompt = "Be brief.",
      chat = function(prompt, ...) {
        prompts <<- c(prompts, prompt)
        text_calls <<- text_calls + 1L
        structure(replies[[text_calls]], class = "ellmer_output")
      },
      chat_structured = function(prompt, ...) {
        prompts <<- c(prompts, prompt)
        if (text_calls == 2L) {
          stop("Native output unavailable")
        }
        chat$set_turns(list(
          ellmer::UserTurn(list(ellmer::ContentText(prompt))),
          ellmer::AssistantTurn(list(dsprrr:::ellmer_content_json(
            string = native
          )))
        ))
        list(answer = "yes")
      },
      clone = function(deep = TRUE) make_chat()
    )
    chat
  }
  compile(
    module(
      signature("question -> answer"),
      chat = make_chat(),
      config = list(adapter = ChatAdapter())
    ),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = rl_jsonl_backend(dir = out_dir),
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 3L
    ),
    trainset = data.frame(question = "q", answer = "yes")
  )

  lines <- readLines(file.path(out_dir, "grpo_step_0001.jsonl"))
  records <- lapply(lines, jsonlite::fromJSON, simplifyVector = FALSE)
  expect_length(prompts, 6L)
  expect_length(records, 3L)
  contents <- function(i) {
    vapply(records[[i]]$messages, `[[`, character(1), "content")
  }
  expect_identical(
    vapply(records[[1L]]$messages, `[[`, character(1), "role"),
    c("system", "user", "assistant", "user", "assistant")
  )
  expect_identical(
    contents(1L),
    c("Be brief.", prompts[1], bad, prompts[2], native)
  )
  expect_identical(
    contents(2L),
    c("Be brief.", prompts[3], bad, prompts[5], repaired)
  )
  expect_identical(contents(3L), c("Be brief.", prompts[6], direct))
  expect_gt(records[[1L]]$advantage, 0)
  expect_lt(records[[2L]]$advantage, 0)
})

test_that("GRPO respects OptimizerBudget caps and tears down backend on budget stop", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  stopped_reasons <- character()
  backend <- rl_training_backend(
    name = "budget-test",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      list(session = session, model = session$model)
    },
    stop = function(session, reason) {
      stopped_reasons <<- c(stopped_reasons, reason)
    }
  )

  mod <- module(signature("question -> answer"))
  chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) list(answer = "a")
  )
  trainset <- data.frame(question = c("q1", "q2"), answer = c("a", "a"))

  partial <- compile(
    mod,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 5L,
      num_dspy_examples_per_grpo_step = 2L,
      num_rollouts_per_input = 4L,
      skip_zero_variance = FALSE
    ),
    trainset = trainset,
    .llm = chat,
    control = optimizer_control(max_metric_calls = 3L)
  )

  res <- optimization_result(partial)
  expect_identical(res$status, "partial")
  expect_identical(res$budget$metric_calls, 3L)
  expect_identical(res$budget$stop_reason$code, "max_metric_calls")
  expect_identical(stopped_reasons, "budget_stopped")
})

test_that("GRPO stops before validating or sampling with an unavailable policy", {
  calls <- 0L
  stopped <- NULL
  base <- new_test_chat(
    model = "original",
    chat_structured = function(...) {
      calls <<- calls + 1L
      list(answer = "original")
    }
  )
  data <- data.frame(question = "q", answer = "original")
  train <- function(
    model_id = "new",
    as_chat = NULL,
    chat = NULL,
    eval_every = 1L
  ) {
    backend <- rl_training_backend(
      name = "model_change",
      start = function(model, config) list(),
      step = function(session, batch_records, step_index) {
        list(session = list(step = step_index), model = model_id, chat = chat)
      },
      as_chat = as_chat,
      stop = function(session, reason) {
        stopped <<- list(step = session$step, reason = reason)
      }
    )
    compile(
      module(signature("question -> answer")),
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = backend,
        target_model = "training-id",
        num_train_steps = 2L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        skip_zero_variance = FALSE,
        eval_every = eval_every
      ),
      trainset = data,
      valset = data,
      .llm = base
    )
  }

  expect_error(train(), "as_chat", class = "dsprrr_rl_backend_error")
  expect_identical(calls, 2L)
  expect_identical(stopped, list(step = 1L, reason = "error"))
  expect_error(train(eval_every = NULL), class = "dsprrr_rl_backend_error")
  expect_error(
    train(as_chat = function(...) list()),
    class = "dsprrr_rl_backend_error"
  )
  expect_error(train(chat = "new"), class = "dsprrr_rl_backend_error")

  # An in-place update can retain a Chat whose serving name differs from
  # the backend's training identifier.
  in_place <- train(model_id = "training-id")
  expect_identical(in_place$chat$get_model(), "original")
  expect_identical(
    optimization_result(in_place)$trials$model,
    rep("original", 2L)
  )
  expect_identical(stopped, list(step = 2L, reason = "completed"))
})

test_that("GRPO validates live weights and returns the winning checkpoint", {
  local_reset_cache()
  configure_cache(enable_disk = FALSE)
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  # Each step makes two rollouts and one validation request. Only the first
  # policy gets the validation question right.
  live_answer <- "no"
  snapshots <- integer()
  local_cache_openai_backend(calls, response = function(i) {
    if (i %in% c(1L, 4L)) {
      return(list(answer = "yes"))
    }
    if (i %in% c(2L, 5L)) {
      return(list(answer = "no"))
    }
    list(answer = live_answer)
  })
  backend <- rl_training_backend(
    name = "in_place",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      live_answer <<- if (step_index == 1L) "yes" else "no"
      list(model = session$model, chat = cache_real_chat())
    },
    snapshot_chat = function(session, model, step_index) {
      snapshots <<- c(snapshots, step_index)
      saved_answer <- live_answer
      new_test_chat(
        model = paste0(model, "-checkpoint-", step_index),
        chat_structured = function(...) list(answer = saved_answer)
      )
    }
  )
  compiled <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = 1L
    ),
    trainset = data.frame(question = "train", answer = "yes"),
    valset = data.frame(question = "validate", answer = "yes"),
    .llm = cache_real_chat()
  )

  result <- optimization_result(compiled)
  expect_identical(calls$n, 6L)
  expect_identical(result$trials$val_score, c(1, 0))
  expect_identical(result$best_trial, 1L)
  expect_identical(snapshots, 1L)
  expect_identical(result$best_params$model, "model-a-checkpoint-1")
  expect_identical(result$trials$model, c("model-a-checkpoint-1", "model-a"))
  expect_identical(result$lineage$final_model, "model-a")
  expect_identical(compiled$chat$get_model(), result$best_params$model)
  expect_true(cache_enabled())
  expect_identical(live_answer, "no")
  prediction <- run(compiled, question = "validate", .cache = FALSE)
  expect_identical(prediction$answer, "yes")
  restored <- restore_module_config(program_artifact(compiled))
  expect_identical(
    optimization_result(restored)$best_params$model,
    "model-a-checkpoint-1"
  )
})

test_that("GRPO refuses to return overwritten weights and tears down the session", {
  stop_reason <- NULL
  live_answer <- "no"
  live <- new_test_chat(
    model = "live",
    chat_structured = function(...) list(answer = live_answer)
  )
  train <- function(
    snapshot_chat = NULL,
    second_answer = "no",
    eval_every = 1L
  ) {
    backend <- rl_training_backend(
      name = "in_place",
      start = function(model, config) list(),
      step = function(session, batch_records, step_index) {
        live_answer <<- if (step_index == 1L) "yes" else second_answer
        # Distinct training labels can still route to the same live weights.
        list(model = paste0("step-", step_index), chat = live)
      },
      stop = function(session, reason) {
        stop_reason <<- reason
      },
      snapshot_chat = snapshot_chat
    )
    compile(
      module(signature("question -> answer")),
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = backend,
        num_train_steps = 2L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        skip_zero_variance = FALSE,
        eval_every = eval_every
      ),
      trainset = data.frame(question = "train", answer = "yes"),
      valset = data.frame(question = "validate", answer = "yes"),
      .llm = live
    )
  }

  err <- rlang::catch_cnd(train())
  expect_s3_class(err, "dsprrr_rl_backend_error")
  expect_match(conditionMessage(err), "snapshot_chat")
  expect_identical(stop_reason, "error")
  expect_error(train(function(...) live), class = "dsprrr_rl_backend_error")
  expect_error(train(function(...) NULL), class = "dsprrr_rl_backend_error")
  expect_error(train(TRUE), class = "dsprrr_rl_backend_error")

  # A backend can also serve each checkpoint from its own endpoint.
  pinned <- train(function(session, model, step_index) {
    saved_answer <- live_answer
    new_test_chat(
      model = "live",
      provider = ellmer::Provider(
        name = "test",
        base_url = paste0("https://example.org/", step_index)
      ),
      chat_structured = function(...) list(answer = saved_answer)
    )
  })
  expect_identical(
    run(pinned, question = "validate", .cache = FALSE)$answer,
    "yes"
  )

  # No old weights are needed if the last step wins or validation is off.
  tied <- train(second_answer = "yes")
  expect_identical(optimization_result(tied)$best_trial, 2L)
  final <- train(function(...) stop("unexpected snapshot"), eval_every = NULL)
  expect_identical(optimization_result(final)$best_trial, 2L)
  expect_identical(stop_reason, "completed")
})

test_that("exporting a batch leaves the validated policy intact", {
  data <- data.frame(question = "q", answer = "yes")
  backend <- rl_jsonl_backend(dir = withr::local_tempdir())
  step <- backend$step(
    backend$start("base", list()),
    list(list(reward = 1)),
    1L
  )
  expect_false(step$policy_updated)
  expect_identical(step$model, "base")
  expect_identical(step$session$current_model, "base")
  expect_identical(basename(step$metrics$step_file), "grpo_step_0001.jsonl")
  compiled <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      target_model = "training-target",
      num_train_steps = 3L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE,
      eval_every = 2L
    ),
    trainset = data,
    valset = data,
    .llm = new_test_chat(model = "base", chat_structured = function(...) {
      list(answer = "yes")
    })
  )
  result <- optimization_result(compiled)
  expect_identical(result$best_trial, 2L)
  expect_identical(result$trials$n_records_sent, rep(2L, 3L))
  expect_identical(compiled$chat$get_model(), "base")
  expect_identical(result$trials$model, rep("base", 3L))
  expect_identical(result$best_params$model, "base")
  expect_identical(result$lineage$final_model, "base")
  expect_identical(result$extensions$grpo$final_model, "base")
  restored <- restore_module_config(program_artifact(compiled))
  expect_identical(optimization_result(restored)$best_params$model, "base")
})

test_that("export-only steps cannot replace a previously updated policy", {
  chat <- function(model) {
    new_test_chat(model = model, chat_structured = function(...) {
      list(answer = "yes")
    })
  }
  backend <- rl_training_backend(
    name = "update_then_export",
    start = function(model, config) list(),
    step = function(session, batch_records, step_index) {
      if (step_index == 1L) {
        return(list(model = "backend-id", chat = chat("trained")))
      }
      list(policy_updated = FALSE, model = "export-2")
    },
    as_chat = function(...) stop("Unexpected model lookup for an export")
  )
  compiled <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE
    ),
    trainset = data.frame(question = "q", answer = "yes"),
    .llm = chat("base")
  )
  expect_identical(compiled$chat$get_model(), "trained")
  expect_identical(
    optimization_result(compiled)$trials$model,
    rep("trained", 2L)
  )
})

test_that("GRPO records the final policy when training rewards decline without validation", {
  answers <- c("yes", "yes", "yes", "no", "yes", "no", "no", "no")
  calls <- 0L
  policy <- function(model) {
    new_test_chat(
      model = model,
      chat_structured = function(...) {
        calls <<- calls + 1L
        list(answer = answers[[calls]])
      }
    )
  }
  backend <- rl_jsonl_backend(
    dir = withr::local_tempdir(),
    chat_factory = function(session, model, template_chat) policy(model)
  )
  compiled <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 2L,
      num_rollouts_per_input = 4L
    ),
    trainset = data.frame(question = "q", answer = "yes"),
    .llm = policy("base")
  )

  result <- optimization_result(compiled)
  expect_identical(result$trials$score, c(0.75, 0.25))
  expect_identical(compiled$chat$get_model(), "base:grpo-step-2")
  expect_identical(result$best_trial, 2L)
  expect_identical(result$best_score, 0.25)
  expect_identical(
    result$trials$model[[result$best_trial]],
    result$best_params$model
  )

  restored <- restore_module_config(program_artifact(compiled))
  saved <- optimization_result(restored)
  expect_identical(saved$best_trial, 2L)
  expect_identical(saved$best_score, 0.25)
  expect_identical(saved$best_params$model, compiled$chat$get_model())
})

test_that("GRPO returns updated policy when valset has eval_every = NULL, charges failing metrics, preflights provider caps, and preserves unknown usage", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. valset supplied with default eval_every = NULL still returns updated policy
  call_n <- 0L
  make_chat <- function(model_name) {
    new_test_chat(
      model = model_name,
      chat_structured = function(prompt, type, ...) {
        call_n <<- call_n + 1L
        list(answer = if (call_n %% 2L == 1L) "yes" else "no")
      }
    )
  }
  backend_update <- rl_jsonl_backend(
    dir = withr::local_tempdir(),
    chat_factory = function(session, model, template_chat) {
      make_chat(model)
    }
  )
  mod <- module(signature("question -> answer"))
  trainset <- data.frame(question = "q1", answer = "yes")
  valset <- data.frame(question = "v1", answer = "yes")

  compiled_no_eval <- compile(
    mod,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend_update,
      target_model = "base-m",
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = NULL
    ),
    trainset = trainset,
    valset = valset,
    .llm = make_chat("base-m")
  )
  expect_identical(compiled_no_eval$chat$get_model(), "base-m:grpo-step-1")

  # 2. max_provider_calls = 0L stops at preflight before invoking provider
  provider_invocations <- 0L
  guarded_chat <- new_test_chat(
    chat_structured = function(...) {
      provider_invocations <<- provider_invocations + 1L
      list(answer = "yes")
    }
  )
  zero_cap <- compile(
    mod,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = rl_jsonl_backend(dir = withr::local_tempdir()),
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L
    ),
    trainset = trainset,
    .llm = guarded_chat,
    control = optimizer_control(max_provider_calls = 0L)
  )
  expect_identical(provider_invocations, 0L)
  zero_result <- optimization_result(zero_cap)
  expect_identical(zero_result$best_params$steps_executed, 0L)
  expect_identical(zero_result$best_trial, NA_integer_)
  expect_identical(zero_result$best_score, NA_real_)
  expect_identical(nrow(zero_result$trials), 0L)
  expect_identical(zero_result$budget$trials, 0L)
  expect_identical(
    optimization_result(zero_cap)$budget$stop_reason$code,
    "max_provider_calls"
  )

  # 3. Failing reward metric still charges consumed rollout usage and metric_calls
  metric_calls <- 0L
  failing_metric <- function(pred, expected) {
    metric_calls <<- metric_calls + 1L
    stop("reward metric failed")
  }
  failed_res <- compile(
    mod,
    GRPO(
      metric = failing_metric,
      backend = rl_jsonl_backend(dir = withr::local_tempdir()),
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L
    ),
    trainset = trainset,
    .llm = make_chat("base-m"),
    control = optimizer_control(max_metric_calls = 1L)
  )
  expect_identical(metric_calls, 1L)
  expect_identical(optimization_result(failed_res)$budget$metric_calls, 1L)
  expect_identical(nrow(optimization_result(failed_res)$trials), 1L)
  expect_identical(optimization_result(failed_res)$budget$trials, 1L)
  expect_identical(optimization_result(failed_res)$best_trial, NA_integer_)
  expect_identical(optimization_result(failed_res)$best_score, NA_real_)
  expect_identical(
    optimization_result(failed_res)$budget$stop_reason$code,
    "max_metric_calls"
  )

  # 4. PipelineModule omitting input_tokens triggers fail-closed unknown token accounting under max_input_tokens
  s1 <- module(signature("question -> mid"))
  s2 <- module(signature("mid -> answer"))
  pipe <- pipeline(s1, s2)
  pipe_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      if ("mid" %in% names(type@properties)) {
        list(mid = "m")
      } else {
        list(answer = "yes")
      }
    }
  )
  pipe_res <- compile(
    pipe,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = rl_jsonl_backend(dir = withr::local_tempdir()),
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 4L,
      skip_zero_variance = FALSE
    ),
    trainset = trainset,
    .llm = pipe_chat,
    control = optimizer_control(max_input_tokens = 100L)
  )
  pipe_budget <- optimization_result(pipe_res)$budget
  expect_identical(optimization_result(pipe_res)$status, "partial")
  expect_true(is.na(pipe_budget$input_tokens))
  expect_match(pipe_budget$stop_reason$code, "input_tokens")
  expect_identical(pipe_budget$metric_calls, 1L)
})

test_that("GRPO exports full native tool results while ReAct keeps short summaries", {
  observation <- paste0(strrep("x", 420L), " final evidence")
  request <- ellmer::ContentToolRequest(
    id = "call_1",
    name = "lookup",
    arguments = list(query = "q")
  )
  make_chat <- function() {
    turns <- list()
    new_test_chat(
      system_prompt = "Use native tools.",
      chat = function(prompt, ...) {
        turns <<- list(
          ellmer::UserTurn(list(ellmer::ContentText(prompt))),
          ellmer::AssistantTurn(list(request)),
          ellmer::UserTurn(list(ellmer::ContentToolResult(
            value = observation,
            request = request
          ))),
          ellmer::AssistantTurn(list(ellmer::ContentText("done")))
        )
        "done"
      },
      chat_structured = function(...) list(answer = "yes"),
      get_turns = function(...) turns,
      clone = function(deep = TRUE) make_chat()
    )
  }
  mod <- react(signature("question -> answer"))
  result <- mod$forward(
    list(question = "q"),
    .llm = make_chat(),
    .cache = FALSE
  )
  summary <- result$metadata[[1L]]$trajectory[[1L]]$observation
  expect_identical(summary, paste0(strrep("x", 397L), "..."))

  out_dir <- withr::local_tempdir()
  compile(
    mod,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = rl_jsonl_backend(dir = out_dir),
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE
    ),
    trainset = data.frame(question = "q", answer = "yes"),
    .llm = make_chat()
  )
  lines <- readLines(file.path(out_dir, "grpo_step_0001.jsonl"))
  record <- jsonlite::fromJSON(lines[[1L]], simplifyVector = FALSE)
  expect_identical(
    record$messages[[1L]],
    list(role = "system", content = "Use native tools.")
  )
  tool <- Filter(\(msg) identical(msg$role, "tool"), record$messages)
  expect_identical(tool[[1L]]$content, observation)
  expect_identical(record$trajectory[[1L]]$observation, observation)
})

test_that("GRPO preserves sampled ReAct trajectories, resolves default Chat temperature, and fails closed on rollout error", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. ReAct predictor rollout records preserve sampled tool interactions & observations
  suffix <- paste0(strrep(" ", 420L), "end of observation")
  add_tool <- ellmer::tool(
    function(a, b) paste0(as.numeric(a) + as.numeric(b), suffix),
    name = "add",
    description = "Add two numbers",
    arguments = list(
      a = ellmer::type_number(),
      b = ellmer::type_number()
    )
  )
  react_mod <- react(
    signature("question -> answer", instructions = "Use add tool."),
    tools = list(add_tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  rollout_num <- 0L
  make_react_chat <- function() {
    turn_i <- 0L
    ch <- new_test_chat(
      system_prompt = "Use text tools.",
      chat_structured = function(...) list(answer = "6")
    )
    override_test_chat_method(ch, "chat", function(prompt, ...) {
      turn_i <<- turn_i + 1L
      if (turn_i == 1L) {
        rollout_num <<- rollout_num + 1L
        if (rollout_num == 1L) {
          'Thought: Add 2 and 3\nAction: add\nAction Input: {"a": 2, "b": 3}'
        } else {
          'Thought: Add 2 and 4\nAction: add\nAction Input: {"a": 2, "b": 4}'
        }
      } else if (turn_i == 2L) {
        "Thought: Ready\nAction: finish\nAction Input: {}"
      } else if (rollout_num == 1L) {
        "[[ ## answer ## ]]\n5\n[[ ## completed ## ]]"
      } else {
        "Six, without markers"
      }
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_react_chat()
    })
    ch
  }

  seen_batches <- list()
  capture_backend <- rl_training_backend(
    name = "capture",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      seen_batches[[length(seen_batches) + 1L]] <<- batch_records
      list(policy_updated = FALSE)
    },
    stop = function(session, reason) invisible(NULL)
  )

  compile(
    react_mod,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = capture_backend,
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      seed = 1L
    ),
    trainset = data.frame(question = "2+3", answer = "5"),
    .llm = make_react_chat()
  )

  expect_length(seen_batches, 1L)
  expect_length(seen_batches[[1L]], 2L)
  rec1 <- seen_batches[[1L]][[1L]]
  expect_identical(
    rec1$messages[[1L]],
    list(role = "system", content = "Use text tools.")
  )
  roles1 <- vapply(rec1$messages, `[[`, character(1), "role")
  expect_true("tool" %in% roles1)
  tool_msg <- rec1$messages[[which(roles1 == "tool")[[1L]]]]
  expect_identical(tool_msg$name, "add")
  expect_identical(tool_msg$content, paste0("5", suffix))
  expect_identical(rec1$trajectory[[1L]]$tool_name, "add")
  expect_identical(rec1$trajectory[[1L]]$observation, paste0("5", suffix))
  retried <- seen_batches[[1L]][[2L]]$messages
  expect_match(retried[[2L]]$content, "Available tools:", fixed = TRUE)
  expect_identical(
    tail(vapply(retried, `[[`, character(1), "role"), 6L),
    c("tool", "assistant", "user", "assistant", "user", "assistant")
  )
  expect_identical(
    retried[[length(retried) - 2L]]$content,
    "Six, without markers"
  )
  expect_identical(retried[[length(retried)]]$content, '{"answer":"6"}')

  # 2. Default Chat set via with_lm() receives rollout_temperature before rollouts run
  seen_temps <- numeric()
  make_default_chat <- function(temp = 0) {
    ch <- new_test_chat()
    dsprrr:::ellmer_chat_set_runtime_params(ch, list(temperature = temp))
    override_test_chat_method(
      ch,
      "chat_structured",
      function(prompt, type, ...) {
        st <- dsprrr:::ellmer_chat_private_state(ch, "inspect temp")
        seen_temps <<- c(seen_temps, S7::prop(st$model, "params")$temperature)
        list(answer = if (length(seen_temps) %% 2L == 1L) "ok" else "no")
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      st <- dsprrr:::ellmer_chat_private_state(ch, "clone temp")
      make_default_chat(temp = S7::prop(st$model, "params")$temperature)
    })
    ch
  }
  default_chat <- make_default_chat(temp = 0)
  plain_mod <- module(signature("question -> answer"))

  with_lm(
    default_chat,
    compile(
      plain_mod,
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = rl_jsonl_backend(dir = withr::local_tempdir()),
        num_train_steps = 1L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        rollout_temperature = 0.85,
        seed = 2L
      ),
      trainset = data.frame(question = "q", answer = "ok")
    )
  )
  expect_equal(seen_temps, c(0.85, 0.85))
  # Original default_chat retains temperature = 0
  orig_st <- dsprrr:::ellmer_chat_private_state(default_chat, "orig temp")
  expect_equal(S7::prop(orig_st$model, "params")$temperature, 0)

  # 3. Failed rollout records unknown provider usage and stops under max_provider_calls
  s1 <- module(signature("question -> mid"))
  s2 <- module(signature("mid -> answer"))
  pipe <- pipeline(s1, s2)
  fail_calls <- 0L
  fail_chat <- new_test_chat(
    chat_structured = function(prompt, type, ...) {
      fail_calls <<- fail_calls + 1L
      if ("mid" %in% names(type@properties)) {
        list(mid = "ok")
      } else {
        stop("step 2 failed")
      }
    }
  )
  err_res <- suppressWarnings(compile(
    pipe,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = rl_jsonl_backend(dir = withr::local_tempdir()),
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 4L,
      seed = 3L
    ),
    trainset = data.frame(question = "q", answer = "ok"),
    .llm = fail_chat,
    control = optimizer_control(max_provider_calls = 1L)
  ))
  expect_identical(fail_calls, 2L)
  expect_identical(nrow(optimization_result(err_res)$trials), 1L)
  expect_identical(optimization_result(err_res)$budget$trials, 1L)
  expect_identical(
    optimization_result(err_res)$budget$unknown_usage$provider_calls,
    1L
  )
  expect_identical(
    optimization_result(err_res)$budget$stop_reason$code,
    "unknown_provider"
  )
})

test_that("GRPO rejects unsupported standalone RAGModule targets and overrides module temperature during rollouts", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. Standalone RAGModule is rejected cleanly as ineligible (for both strip_demos = TRUE and FALSE)
  rag <- rag_module(
    "question -> answer",
    retriever = function(q, k = 1L) list(list(text = "doc"))
  )
  for (strip_flag in c(TRUE, FALSE)) {
    expect_error(
      compile(
        rag,
        GRPO(
          metric = metric_exact_match(field = "answer"),
          strip_demos = strip_flag,
          backend = rl_jsonl_backend(dir = withr::local_tempdir())
        ),
        trainset = data.frame(question = "q", answer = "a"),
        .llm = new_test_chat()
      ),
      class = "dsprrr_optimizer_ineligible_error"
    )
  }

  # 2. rollout_temperature overrides module config$temperature = 0 and config$params$temperature = 0
  for (cfg in list(
    list(temperature = 0),
    list(params = list(temperature = 0, max_tokens = 128L))
  )) {
    seen_temps <- numeric()
    seen_max_tokens <- numeric()
    make_spy_chat <- function(temp = 0, max_tok = NA_real_) {
      ch <- new_test_chat()
      params_init <- list(temperature = temp)
      if (!is.na(max_tok)) {
        params_init$max_tokens <- max_tok
      }
      dsprrr:::ellmer_chat_set_runtime_params(ch, params_init)
      override_test_chat_method(
        ch,
        "chat_structured",
        function(prompt, type, ...) {
          st <- dsprrr:::ellmer_chat_private_state(ch, "inspect rollout params")
          p <- S7::prop(st$model, "params")
          seen_temps <<- c(seen_temps, p$temperature %||% NA_real_)
          seen_max_tokens <<- c(seen_max_tokens, p$max_tokens %||% NA_real_)
          list(answer = if (length(seen_temps) %% 2L == 1L) "ok" else "no")
        }
      )
      override_test_chat_method(ch, "clone", function(deep = TRUE) {
        st <- dsprrr:::ellmer_chat_private_state(ch, "clone rollout params")
        p <- S7::prop(st$model, "params")
        make_spy_chat(
          temp = p$temperature %||% 0,
          max_tok = p$max_tokens %||% NA_real_
        )
      })
      ch
    }

    mod_zero <- module(signature("question -> answer"), config = cfg)
    compiled <- compile(
      mod_zero,
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = rl_jsonl_backend(dir = withr::local_tempdir()),
        num_train_steps = 1L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        rollout_temperature = 0.9,
        seed = 5L
      ),
      trainset = data.frame(question = "q", answer = "ok"),
      .llm = make_spy_chat()
    )

    expect_equal(seen_temps, c(0.9, 0.9))
    if (!is.null(cfg$params$max_tokens)) {
      expect_equal(seen_max_tokens, c(128, 128))
    }
    # Original and compiled module retain their configured temperature = 0
    orig_temp <- mod_zero$config$temperature %||%
      mod_zero$config$params$temperature
    comp_temp <- compiled$config$temperature %||%
      compiled$config$params$temperature
    expect_equal(orig_temp, 0)
    expect_equal(comp_temp, 0)
  }
})

test_that("GRPO trains and restores the Chat used for multi-chain attempts and comparison", {
  calls <- character()
  started <- NULL
  paths <- list()
  policy <- function(model) {
    new_test_chat(
      model = model,
      chat_structured = function(...) {
        calls <<- c(calls, model)
        correct <- model %in% c("policy-1", "saved-1")
        list(reasoning = "why", answer = if (correct) "yes" else "no")
      }
    )
  }
  student <- multi_chain_comparison(
    "question -> answer",
    inner_module = chain_of_thought(
      "question -> answer",
      chat = policy("unused")
    ),
    M = 1L,
    chat = policy("base")
  )
  backend <- rl_training_backend(
    name = "multi_chain",
    start = function(model, config) {
      started <<- model
      list()
    },
    step = function(session, batch_records, step_index) {
      paths[[step_index]] <<- vapply(
        batch_records,
        `[[`,
        character(1),
        "predictor_path"
      )
      model <- paste0("policy-", step_index)
      list(model = model, chat = policy(model))
    },
    snapshot_chat = function(session, model, step_index) {
      policy(paste0("saved-", step_index))
    }
  )
  compiled <- compile(
    student,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE,
      eval_every = 1L
    ),
    trainset = data.frame(question = "train", answer = "yes"),
    valset = data.frame(question = "validate", answer = "yes")
  )
  expect_identical(started, "base")
  expect_identical(paths, rep(list(rep("$/inner_module", 2L)), 2L))
  # Each rollout and validation row has one attempt and one comparison.
  expect_identical(calls, rep(c("base", "policy-1", "policy-2"), c(4L, 6L, 2L)))
  expect_identical(optimization_result(compiled)$trials$val_score, c(1, 0))
  expect_identical(optimization_result(compiled)$best_params$model, "saved-1")
  expect_identical(compiled$chat$get_model(), "saved-1")
  expect_identical(compiled$inner_module$chat$get_model(), "saved-1")
  expect_identical(
    run(compiled, question = "new", .cache = FALSE)$answer,
    "yes"
  )
  expect_identical(tail(calls, 2L), rep("saved-1", 2L))
  expect_identical(student$chat$get_model(), "base")
  expect_identical(student$inner_module$chat$get_model(), "unused")
})

test_that("GRPO binds the explicit and updated policy to a nested RLM only", {
  skip_on_cran()
  skip_if_not_installed("callr")
  calls <- character()
  policy <- function(model) {
    new_test_chat(
      model = model,
      chat_structured = function(...) {
        calls <<- c(calls, model)
        list(reasoning = "done", code = "SUBMIT('yes')")
      }
    )
  }
  frozen <- new_test_chat(
    model = "frozen",
    chat_structured = function(...) list(question = "q")
  )
  student <- pipeline(
    freeze_modules(module(signature("input -> question"), chat = frozen)),
    rlm_module(
      "question -> answer: string",
      interpreter_factory = function() r_code_runner(persistent = TRUE),
      max_iterations = 1L,
      max_llm_calls = 0L,
      chat = policy("original")
    )
  )
  backend <- rl_jsonl_backend(
    dir = withr::local_tempdir(),
    chat_factory = function(session, model, template_chat) policy(model)
  )
  compiled <- compile(
    student,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE
    ),
    trainset = data.frame(input = "a", answer = "yes"),
    .llm = policy("explicit")
  )
  expect_identical(calls, rep("explicit", 2L))
  expect_identical(compiled$steps[[1L]]@module$chat$get_model(), "frozen")
  expect_identical(run(compiled, input = "b", .cache = FALSE)$answer, "yes")
  expect_identical(tail(calls, 1L), "explicit:grpo-step-1")
})

test_that("GRPO checks frozen steps and shared predictors before starting a wrapper policy", {
  started <- FALSE
  backend <- rl_training_backend(
    name = "guard",
    start = function(model, config) {
      started <<- TRUE
      stop("unexpected backend start")
    },
    step = function(...) list(policy_updated = FALSE)
  )
  student <- multi_chain_comparison(
    "question -> answer",
    inner_module = pipeline(
      freeze_modules(module(signature("question -> draft"))),
      module(signature("draft -> answer"))
    ),
    M = 1L,
    chat = new_test_chat(chat_structured = function(...) {
      list(draft = "x", answer = "yes")
    })
  )
  train <- function(program) {
    compile(
      program,
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = backend,
        num_train_steps = 1L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L
      ),
      trainset = data.frame(question = "q", answer = "yes")
    )
  }
  expect_error(train(student), class = "dsprrr_optimizer_ineligible_error")

  # A predictor can run both under a wrapper and directly in another branch.
  shared <- module(
    signature("question -> answer"),
    chat = new_test_chat(model = "direct")
  )
  wrapper <- multi_chain_comparison(
    shared$signature,
    inner_module = shared,
    chat = new_test_chat(model = "wrapper")
  )
  expect_error(
    train(ensemble(list(wrapper, shared))),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_false(started)
})

test_that("GRPO requires one initial policy before starting the backend", {
  make_chat <- function(model, endpoint = "https://example.test/v1") {
    new_test_chat(
      model = model,
      provider = ellmer::Provider(name = "test", base_url = endpoint),
      chat_structured = function(prompt, type, ...) {
        if ("draft" %in% names(type@properties)) {
          return(list(draft = "text"))
        }
        list(answer = "yes")
      }
    )
  }
  starts <- character()
  backend <- rl_training_backend(
    name = "one_policy",
    start = function(model, config) {
      starts <<- c(starts, model)
      list()
    },
    step = function(session, batch_records, step_index) {
      list(policy_updated = FALSE)
    }
  )
  train <- function(second, .llm = NULL) {
    compile(
      pipeline(
        module(signature("question -> draft"), chat = make_chat("first")),
        module(signature("draft -> answer"), chat = second)
      ),
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = backend,
        num_train_steps = 1L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        skip_zero_variance = FALSE
      ),
      trainset = data.frame(question = "q", answer = "yes"),
      .llm = .llm
    )
  }
  expect_error(
    train(make_chat("second")),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_error(
    train(make_chat("first", "https://other.test/v1")),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_error(
    with_lm(make_chat("second"), train(NULL)),
    class = "dsprrr_optimizer_ineligible_error"
  )
  expect_length(starts, 0L)
  compiled <- train(make_chat("second"), .llm = make_chat("shared"))
  expect_identical(starts, "shared")
  leaves <- dsprrr:::module_leaf_nodes(compiled)$module
  expect_identical(
    vapply(leaves, \(x) x$chat$get_model(), character(1)),
    rep("shared", 2L)
  )
})

test_that("GRPO preserves predictor-local Chats over default LM and reports error teardown reason on abort", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. Pipeline with predictor-local Chats keeps local Chats even when with_lm() default exists
  default_calls <- 0L
  local1_calls <- 0L
  local2_calls <- 0L
  default_chat <- new_test_chat(
    chat_structured = function(...) {
      default_calls <<- default_calls + 1L
      list(draft = "wrong", answer = "wrong")
    }
  )
  local_chat1 <- new_test_chat(
    chat_structured = function(...) {
      local1_calls <<- local1_calls + 1L
      list(draft = "from-local-1")
    }
  )
  local_chat2 <- new_test_chat(
    chat_structured = function(...) {
      local2_calls <<- local2_calls + 1L
      list(answer = if (local2_calls %% 2L == 1L) "ok" else "no")
    }
  )
  pipe_local <- pipeline(
    module(signature("question -> draft"), chat = local_chat1),
    module(signature("draft -> answer"), chat = local_chat2)
  )

  with_lm(
    default_chat,
    compile(
      pipe_local,
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = rl_jsonl_backend(dir = withr::local_tempdir()),
        num_train_steps = 1L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        seed = 7L
      ),
      trainset = data.frame(question = "q", answer = "ok")
    )
  )
  expect_identical(default_calls, 0L)
  expect_identical(local1_calls, 2L)
  expect_identical(local2_calls, 2L)

  # 2. Aborting inside backend$step() passes reason = "error" to backend$stop()
  observed_stop_reason <- NULL
  failing_backend <- rl_training_backend(
    name = "failing_rl",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      stop("backend step exploded", call. = FALSE)
    },
    stop = function(session, reason) {
      observed_stop_reason <<- reason
      invisible(NULL)
    }
  )
  step_calls <- 0L
  step_chat <- new_test_chat(
    chat_structured = function(...) {
      step_calls <<- step_calls + 1L
      list(answer = if (step_calls %% 2L == 1L) "ok" else "no")
    }
  )
  expect_error(
    compile(
      module(signature("question -> answer")),
      GRPO(
        metric = metric_exact_match(field = "answer"),
        backend = failing_backend,
        num_train_steps = 1L,
        num_dspy_examples_per_grpo_step = 1L,
        num_rollouts_per_input = 2L,
        seed = 8L
      ),
      trainset = data.frame(question = "q", answer = "ok"),
      .llm = step_chat
    ),
    "backend step exploded"
  )
  expect_identical(observed_stop_reason, "error")

  # 3. Validation-selected earlier policy records its own model in best_params$model
  make_named_chat <- function(model_name, val_answer) {
    rollout_n <- 0L
    new_test_chat(
      model = model_name,
      chat_structured = function(prompt, ...) {
        if (grepl("val-q", prompt, fixed = TRUE)) {
          list(answer = val_answer)
        } else {
          rollout_n <<- rollout_n + 1L
          list(answer = if (rollout_n %% 2L == 1L) "ok" else "no")
        }
      }
    )
  }
  val_backend <- rl_training_backend(
    name = "val_select_rl",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      next_model <- paste0("rl-step-", step_index)
      next_chat <- make_named_chat(
        next_model,
        val_answer = if (step_index == 1L) "ok" else "wrong"
      )
      list(model = next_model, chat = next_chat)
    }
  )
  compiled_val <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = val_backend,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = 1L,
      seed = 9L
    ),
    trainset = data.frame(question = "train-q", answer = "ok"),
    valset = data.frame(question = "val-q", answer = "ok"),
    .llm = make_named_chat("base-model", val_answer = "wrong")
  )
  res_val <- optimization_result(compiled_val)
  expect_identical(compiled_val$chat$get_model(), "rl-step-1")
  expect_identical(res_val$best_params$model, "rl-step-1")
  expect_identical(res_val$best_trial, 1L)
  expect_identical(res_val$best_score, 1)
  expect_identical(res_val$lineage$final_model, "rl-step-2")
  expect_identical(
    run(compiled_val, question = "val-q", .cache = FALSE)$answer,
    "ok"
  )

  # 4. Tied validation steps track the exact selected trial alongside best_program/best_model
  tie_backend <- rl_training_backend(
    name = "tie_select_rl",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      next_model <- paste0("rl-tie-", step_index)
      list(
        model = next_model,
        chat = make_named_chat(next_model, val_answer = "ok")
      )
    }
  )
  compiled_tie <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = tie_backend,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = 1L,
      seed = 10L
    ),
    trainset = data.frame(question = "train-q", answer = "ok"),
    valset = data.frame(question = "val-q", answer = "ok"),
    .llm = make_named_chat("base-model", val_answer = "wrong")
  )
  res_tie <- optimization_result(compiled_tie)
  expect_identical(compiled_tie$chat$get_model(), "rl-tie-2")
  expect_identical(res_tie$best_params$model, "rl-tie-2")
  expect_identical(res_tie$best_trial, 2L)

  # 5. Updated policy Chat stays scoped to mutable targets and never overrides a frozen step's Chat
  frozen_calls <- 0L
  updated_on_frozen <- 0L
  frozen_chat <- new_test_chat(
    model = "frozen-model",
    chat_structured = function(prompt, ...) {
      frozen_calls <<- frozen_calls + 1L
      list(draft = "frozen-draft")
    }
  )
  mutable_rollout_n <- 0L
  mutable_chat <- new_test_chat(
    model = "mutable-base",
    chat_structured = function(prompt, ...) {
      mutable_rollout_n <<- mutable_rollout_n + 1L
      list(answer = if (mutable_rollout_n %% 2L == 1L) "ok" else "no")
    }
  )
  frozen_step <- freeze_modules(module(
    signature("question -> draft"),
    chat = frozen_chat
  ))
  mutable_step <- module(signature("draft -> answer"), chat = mutable_chat)
  mixed_pipe <- pipeline(frozen_step, mutable_step)

  scoped_backend <- rl_training_backend(
    name = "scoped_rl",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      upd_n <- 0L
      upd_chat <- new_test_chat(
        model = paste0("mutable-step-", step_index),
        chat_structured = function(prompt, type, ...) {
          if ("draft" %in% names(type@properties)) {
            updated_on_frozen <<- updated_on_frozen + 1L
            return(list(draft = "wrong-override"))
          }
          upd_n <<- upd_n + 1L
          list(answer = if (upd_n %% 2L == 1L) "ok" else "no")
        }
      )
      list(model = paste0("mutable-step-", step_index), chat = upd_chat)
    }
  )
  compiled_mixed <- compile(
    mixed_pipe,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = scoped_backend,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = 1L,
      seed = 11L
    ),
    trainset = data.frame(question = "q", answer = "ok"),
    valset = data.frame(question = "vq", answer = "ok")
  )
  expect_identical(updated_on_frozen, 0L)
  expect_gt(frozen_calls, 4L)
  mixed_leaves <- dsprrr:::module_leaf_nodes(compiled_mixed)
  expect_identical(
    mixed_leaves$module[[1L]]$chat$get_model(),
    "frozen-model"
  )
  expect_match(mixed_leaves$module[[2L]]$chat$get_model(), "^mutable-step-")
})

test_that("GRPO keeps the validation fallback on a frozen predictor after compile", {
  student <- pipeline(
    freeze_modules(module(signature("question -> draft"))),
    module(signature("draft -> answer"))
  )
  fallback <- new_test_chat(
    model = "initial",
    chat_structured = function(prompt, type, ...) {
      if ("draft" %in% names(type@properties)) {
        return(list(draft = "original-draft"))
      }
      list(answer = "untrained")
    }
  )
  backend <- rl_jsonl_backend(
    dir = withr::local_tempdir(),
    chat_factory = function(session, model, template_chat) {
      new_test_chat(
        model = model,
        chat_structured = function(prompt, ...) {
          original <- grepl("original-draft", prompt, fixed = TRUE)
          list(answer = if (original) "yes" else "no")
        }
      )
    }
  )
  data <- data.frame(question = "q", answer = "yes")
  compiled <- compile(
    student,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = backend,
      num_train_steps = 1L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      skip_zero_variance = FALSE,
      eval_every = 1L
    ),
    trainset = data,
    valset = data,
    .llm = fallback
  )
  expect_identical(optimization_result(compiled)$best_score, 1)
  other <- new_test_chat(chat_structured = function(...) {
    list(draft = "different")
  })
  prediction <- with_lm(other, run(compiled, question = "new", .cache = FALSE))
  expect_identical(prediction$answer, "yes")
  leaves <- dsprrr:::module_leaf_nodes(compiled)$module
  expect_identical(leaves[[1L]]$chat$get_model(), "initial")
  expect_false(identical(leaves[[1L]]$chat, fallback))
  expect_identical(leaves[[2L]]$chat$get_model(), "initial:grpo-step-1")
  expect_null(dsprrr:::module_leaf_nodes(student)$module[[1L]]$chat)
})

test_that("GRPO honors explicit .llm over target-local Chats and populates canonical trial score", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  # 1. Explicit .llm overrides an existing target-local Chat on initial step 1
  # rollouts while backend updates still scope to mutable targets on step 2+.
  old_local_calls <- 0L
  override_calls <- 0L
  updated_calls <- 0L
  started_model <- NULL

  old_local_chat <- new_test_chat(
    model = "stale-local-model",
    chat_structured = function(...) {
      old_local_calls <<- old_local_calls + 1L
      list(answer = "stale")
    }
  )
  override_chat <- new_test_chat(
    model = "override-policy-model",
    chat_structured = function(...) {
      override_calls <<- override_calls + 1L
      list(answer = if (override_calls %% 2L == 1L) "ok" else "no")
    }
  )

  be <- rl_training_backend(
    name = "override_check",
    start = function(model, config) {
      started_model <<- model
      list(model = model)
    },
    step = function(session, batch_records, step_index) {
      upd_chat <- new_test_chat(
        model = paste0("rl-updated-", step_index),
        chat_structured = function(...) {
          updated_calls <<- updated_calls + 1L
          list(answer = if (updated_calls %% 2L == 1L) "ok" else "no")
        }
      )
      list(model = paste0("rl-updated-", step_index), chat = upd_chat)
    }
  )

  mod_with_local <- module(
    signature("question -> answer"),
    chat = old_local_chat
  )
  compiled_override <- compile(
    mod_with_local,
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = be,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      seed = 17L
    ),
    trainset = data.frame(question = "q1", answer = "ok"),
    .llm = override_chat
  )

  expect_identical(started_model, "override-policy-model")
  expect_identical(old_local_calls, 0L)
  expect_identical(override_calls, 2L)
  expect_identical(updated_calls, 2L)
  expect_identical(compiled_override$chat$get_model(), "rl-updated-2")

  # 2. Canonical score column makes top_trials() and optimization_summary() work
  res_no_val <- optimization_result(compiled_override)
  expect_true("score" %in% names(res_no_val$trials))
  expect_equal(res_no_val$trials$score, res_no_val$trials$mean_reward)
  expect_identical(res_no_val$best_trial, 2L)
  expect_no_warning(tt_no_val <- top_trials(compiled_override, k = 2L))
  expect_identical(nrow(tt_no_val), 2L)
  summary_no_val <- optimization_summary(compiled_override)
  expect_false(anyNA(summary_no_val$score_range))
  expect_equal(summary_no_val$score_range, c(0.5, 0.5))

  # 3. With valset and eval_every = 2, trials$score tracks validation scores
  val_step_calls <- 0L
  be_val <- rl_training_backend(
    name = "val_score_check",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      val_answer <- if (step_index == 2L) "ok" else "no"
      rollout_n <- 0L
      upd_chat <- new_test_chat(
        model = paste0("rl-val-", step_index),
        chat_structured = function(prompt, ...) {
          if (grepl("val-q", prompt, fixed = TRUE)) {
            val_step_calls <<- val_step_calls + 1L
            return(list(answer = val_answer))
          }
          rollout_n <<- rollout_n + 1L
          list(answer = if (rollout_n %% 2L == 1L) "ok" else "no")
        }
      )
      list(model = paste0("rl-val-", step_index), chat = upd_chat)
    }
  )
  base_n <- 0L
  compiled_val <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = be_val,
      num_train_steps = 2L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = 2L,
      seed = 19L
    ),
    trainset = data.frame(question = "train-q", answer = "ok"),
    valset = data.frame(question = "val-q", answer = "ok"),
    .llm = new_test_chat(
      model = "base",
      chat_structured = function(...) {
        base_n <<- base_n + 1L
        list(answer = if (base_n %% 2L == 1L) "ok" else "no")
      }
    )
  )
  res_val <- optimization_result(compiled_val)
  expect_identical(res_val$trials$score, c(NA_real_, 1))
  expect_no_warning(tt_val <- top_trials(compiled_val, k = 1L))
  expect_identical(tt_val$trial_id, 2L)
  expect_identical(tt_val$score, 1)
  summary_val <- optimization_summary(compiled_val)
  expect_equal(summary_val$score_range, c(1, 1))

  # 4. max_trials limits GRPO training steps both without and with validation
  no_val_steps <- 0L
  no_val_calls <- 0L
  be_trials <- rl_training_backend(
    name = "trial_cap",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      no_val_steps <<- no_val_steps + 1L
      list(model = paste0("rl-cap-", step_index))
    },
    as_chat = function(session, model, template_chat) {
      new_test_chat(model = model)
    }
  )
  capped_no_val <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = be_trials,
      num_train_steps = 3L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      seed = 23L
    ),
    trainset = data.frame(question = "q1", answer = "ok"),
    .llm = new_test_chat(
      model = "base",
      chat_structured = function(...) {
        no_val_calls <<- no_val_calls + 1L
        list(answer = if (no_val_calls %% 2L == 1L) "ok" else "no")
      }
    ),
    control = optimizer_control(max_trials = 1L)
  )
  cap_res <- optimization_result(capped_no_val)
  expect_identical(no_val_steps, 1L)
  expect_identical(capped_no_val$chat$get_model(), "rl-cap-1")
  expect_identical(nrow(cap_res$trials), 1L)
  expect_identical(cap_res$budget$trials, 1L)
  expect_identical(cap_res$status, "partial")
  expect_identical(cap_res$budget$stop_reason$code, "max_trials")

  # With periodic validation, step 1 validation still completes under max_trials = 1L
  val_calls_cap <- 0L
  capped_with_val <- compile(
    module(signature("question -> answer")),
    GRPO(
      metric = metric_exact_match(field = "answer"),
      backend = be_val,
      num_train_steps = 3L,
      num_dspy_examples_per_grpo_step = 1L,
      num_rollouts_per_input = 2L,
      eval_every = 1L,
      seed = 29L
    ),
    trainset = data.frame(question = "train-q", answer = "ok"),
    valset = data.frame(question = "val-q", answer = "ok"),
    .llm = new_test_chat(
      model = "base",
      chat_structured = function(...) {
        val_calls_cap <<- val_calls_cap + 1L
        list(answer = if (val_calls_cap %% 2L == 1L) "ok" else "no")
      }
    ),
    control = optimizer_control(max_trials = 1L)
  )
  cap_val_res <- optimization_result(capped_with_val)
  expect_identical(nrow(cap_val_res$trials), 1L)
  expect_identical(cap_val_res$budget$trials, 1L)
  expect_false(is.na(cap_val_res$trials$val_score[[1L]]))
  expect_identical(cap_val_res$status, "partial")
  expect_identical(cap_val_res$budget$stop_reason$code, "max_trials")
})

test_that("restarting a JSONL session preserves previous step files", {
  backend <- rl_jsonl_backend(withr::local_tempdir())
  step <- function(x) {
    backend$step(backend$start("m", list()), list(list(answer = x)), 1L)
  }
  first <- step("first")
  second <- step("second")
  expect_match(readLines(first$metrics$step_file), "first")
  expect_match(readLines(second$metrics$step_file), "second")
  expect_identical(first$metrics$step_file, first$session$step_files)
})
