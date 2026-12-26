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

test_that("GRPO respects OptimizerBudget caps and tears down backend on budget stop", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  stopped_reasons <- character()
  backend <- rl_training_backend(
    name = "budget-test",
    start = function(model, config) list(model = model),
    step = function(session, batch_records, step_index) {
      list(session = session, model = paste0("m-", step_index))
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
