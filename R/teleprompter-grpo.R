# GRPO Teleprompter
#
# Group Relative Policy Optimization over a provider-neutral RL training
# backend contract.

#' GRPO: group relative policy optimization
#'
#' @include teleprompter.R optimizer-core.R optimizer-logging.R finetune-backend.R rl-backend.R
#'
#' @description
#' `GRPO()` implements DSPy's Group Relative Policy Optimization loop on top of
#' a provider-neutral [rl_training_backend()]. At each training step, GRPO
#' samples a minibatch of training inputs, executes `num_rollouts_per_input`
#' independent rollouts per input, scores every rollout with `metric`, computes
#' group-relative normalized advantages
#' `(r - mean(r)) / (sd(r) + advantage_eps)`, and dispatches qualifying rollout
#' trajectories to the RL backend for a policy update.
#'
#' @details
#' `GRPO()` shares dsprrr's `OptimizerControl` / `OptimizerBudget` accounting,
#' trace capture (`metric_with_trace()` and `metric_with_feedback()`), and
#' artifact persistence (`program_artifact()`), while keeping weight updates
#' behind [rl_training_backend()] so core dsprrr is never coupled to a single
#' external RL service.
#'
#' Backend sessions are always torn down via `backend$stop(session, reason)` on
#' completion, budget stop, or error. When `skip_zero_variance = TRUE` (the
#' default), input groups whose rollouts all achieve identical rewards (zero
#' variance) contribute zero gradient signal and are skipped.
#'
#' Without a validation score, GRPO returns the final policy. In that case,
#' `best_trial` and `best_score` in [optimization_result()] describe the
#' final step and its mean training reward. With validation, they describe
#' the highest-scoring validation step, with ties going to the later step.
#' Both fields are `NA` if no step produced a score.
#'
#' With validation, a backend that updates weights in place should supply
#' `snapshot_chat` to [rl_training_backend()]. GRPO uses the checkpoint Chat
#' for the selected program and records its model in the trial and
#' `best_params`. Training continues on the live policy. If a later update
#' reuses the selected model and endpoint, GRPO fails unless a newer
#' validation result replaces that selection.
#'
#' GRPO trains one policy per backend session. All mutable predictors
#' must use the same model and endpoint. Pass `.llm` to [compile()] to
#' override their local Chats with one policy. Training records include
#' the system prompt used for each call, including the Chat's own
#' instructions and any module prefix. Adapter retries keep the original
#' exchange and the retry together. If a native structured response has no
#' recorded JSON text, GRPO serializes the returned value. ReAct records
#' retain full tool observations, including text beyond the display limit.
#'
#' The compiled program keeps the initial fallback Chat on predictors
#' without their own Chat, including frozen predictors. [multi_chain_comparison()]
#' and [rlm_module()] pass their own Chat to their predictors. GRPO updates
#' that Chat along with the predictors. If the wrapper also controls a
#' frozen or otherwise untargeted predictor, GRPO stops before starting
#' the backend to avoid changing that predictor's policy.
#'
#' @param metric A reward metric function (required), including
#'   [metric_with_trace()] or [metric_with_feedback()] metrics.
#' @param metric_threshold Optional threshold stored for consistency with
#'   [Teleprompter()].
#' @param max_errors Integer; stop after this many consecutive failed rollout
#'   evaluations when [compile()] gets no `control` (default `5L`).
#' @param backend An [rl_training_backend()] object (for example
#'   [rl_jsonl_backend()] or a custom server backend). `NULL` defaults to
#'   `rl_jsonl_backend()`.
#' @param target_model Optional base model name for the RL session. When
#'   `NULL`, inferred from the initial policy Chat if available.
#' @param num_train_steps Positive integer number of GRPO optimization steps
#'   (default `10L`).
#' @param num_dspy_examples_per_grpo_step Positive integer minibatch size per
#'   GRPO step (default `4L`).
#' @param num_rollouts_per_input Integer group size `G >= 2L` (number of
#'   rollouts per training input, default `4L`).
#' @param rollout_temperature Optional sampling temperature applied to cloned
#'   rollout Chats so group samples exhibit reward variance (default `1.0`).
#'   Set to `NULL` to preserve the Chat's configured temperature.
#' @param kl_coeff Non-negative numeric KL penalty coefficient passed in the
#'   backend session configuration (default `0.01`).
#' @param advantage_eps Positive numeric stabilizer added to group standard
#'   deviation when normalizing advantages (default `1e-8`).
#' @param skip_zero_variance Logical scalar: `TRUE` (the default) skips input
#'   groups with zero reward variance (`sd < advantage_eps`).
#' @param eval_every Optional positive integer interval for evaluating `valset`
#'   and tracking the best checkpointed policy (`NULL` disables periodic
#'   validation).
#' @param strip_demos Logical scalar: `TRUE` (the default) clears few-shot
#'   demos on the trained student copy.
#' @param train_kwargs Named list of extra backend-specific RL hyperparameters
#'   passed to `backend$start()`.
#' @param seed Optional random seed (default `0L`).
#' @param log_dir Optional directory for a [TrialLog].
#'
#' @return A `GRPO` object to pass to [compile()].
#' @family teleprompters
#' @export
#' @examples
#' tp <- GRPO(
#'   metric = metric_exact_match(field = "answer"),
#'   backend = rl_jsonl_backend(dir = tempdir()),
#'   num_train_steps = 2L,
#'   num_dspy_examples_per_grpo_step = 2L,
#'   num_rollouts_per_input = 4L
#' )
#' tp
GRPO <- S7::new_class(
  "GRPO",
  parent = Teleprompter,
  properties = list(
    backend = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (!is.null(value) && !inherits(value, "dsprrr_rl_backend")) {
          return("backend must be a dsprrr_rl_backend or NULL")
        }
        NULL
      }
    ),
    target_model = S7::new_property(
      S7::class_any,
      default = NULL,
      validator = function(value) {
        if (is.null(value)) {
          return(NULL)
        }
        if (
          !is.character(value) ||
            length(value) != 1L ||
            is.na(value) ||
            !nzchar(trimws(value))
        ) {
          return("target_model must be a single non-empty string or NULL")
        }
        NULL
      }
    ),
    num_train_steps = prop_scalar_int(
      "num_train_steps",
      default = 10L,
      min = 1L
    ),
    num_dspy_examples_per_grpo_step = prop_scalar_int(
      "num_dspy_examples_per_grpo_step",
      default = 4L,
      min = 1L
    ),
    num_rollouts_per_input = prop_scalar_int(
      "num_rollouts_per_input",
      default = 4L,
      min = 2L
    ),
    rollout_temperature = prop_optional_temperature(
      "rollout_temperature",
      default = 1.0
    ),
    kl_coeff = S7::new_property(
      S7::class_numeric,
      default = 0.01,
      validator = function(value) {
        if (
          length(value) != 1L ||
            is.na(value) ||
            !is.finite(value) ||
            value < 0
        ) {
          return("kl_coeff must be a finite non-negative number")
        }
        NULL
      }
    ),
    advantage_eps = S7::new_property(
      S7::class_numeric,
      default = 1e-8,
      validator = function(value) {
        if (
          length(value) != 1L ||
            is.na(value) ||
            !is.finite(value) ||
            value <= 0
        ) {
          return("advantage_eps must be a finite positive number")
        }
        NULL
      }
    ),
    skip_zero_variance = prop_scalar_bool(
      "skip_zero_variance",
      default = TRUE
    ),
    eval_every = prop_optional_seed(
      default = NULL,
      whole_number = TRUE,
      min = 1L,
      message = "eval_every must be a positive integer or NULL"
    ),
    strip_demos = prop_scalar_bool("strip_demos", default = TRUE),
    train_kwargs = S7::new_property(
      S7::class_list,
      default = list(),
      validator = function(value) {
        if (length(value) > 0L && is.null(names(value))) {
          return("train_kwargs must be a named list")
        }
        NULL
      }
    ),
    seed = prop_optional_seed(default = 0L),
    log_dir = prop_optional_log_dir()
  )
)

#' Compute group-relative normalized advantages for one GRPO input group
#' @noRd
grpo_compute_group_advantages <- function(rewards, eps = 1e-8) {
  rewards <- as.numeric(rewards)
  valid <- !is.na(rewards) & is.finite(rewards)
  n_valid <- sum(valid)
  if (n_valid == 0L) {
    return(list(
      advantages = rep(NA_real_, length(rewards)),
      mean_reward = NA_real_,
      sd_reward = NA_real_,
      zero_variance = TRUE
    ))
  }
  mean_r <- mean(rewards[valid])
  sd_r <- if (n_valid > 1L) stats::sd(rewards[valid]) else 0
  if (is.na(sd_r) || sd_r < eps) {
    adv <- ifelse(valid, 0, NA_real_)
    return(list(
      advantages = adv,
      mean_reward = mean_r,
      sd_reward = 0,
      zero_variance = TRUE
    ))
  }
  adv <- ifelse(valid, (rewards - mean_r) / (sd_r + eps), NA_real_)
  list(
    advantages = adv,
    mean_reward = mean_r,
    sd_reward = sd_r,
    zero_variance = FALSE
  )
}

grpo_user_message <- function(payload) {
  content <- if (is.character(payload)) {
    payload
  } else {
    I(lapply(payload, finetune_serialize_content_part))
  }
  list(role = "user", content = content)
}

grpo_adapter_messages <- function(trace, predictor) {
  messages <- list()
  for (exchange in trace$adapter_exchanges) {
    text <- exchange$text
    if (is.null(text)) {
      # Some native providers expose only the structured result. Use the
      # requested schema and the value before any decision decoding.
      type <- decision_request_type(
        predictor$signature@output_type,
        module_decisions(predictor)
      )
      value <- finetune_prepare_json_value(
        trace$raw_output %||% trace$output,
        type
      )
      text <- as.character(jsonlite::toJSON(
        value,
        auto_unbox = TRUE,
        digits = NA,
        null = "null"
      ))
    }
    messages[[length(messages) + 1L]] <- grpo_user_message(exchange$payload)
    messages[[length(messages) + 1L]] <- list(
      role = "assistant",
      content = text
    )
  }
  messages
}

#' Format one captured rollout predictor trace into a GRPO record
#'
#' Preserves sampled multi-step tool trajectories (thoughts, tool calls,
#' observations, and final answer) when present so RL backends apply group
#' advantages to the actual sampled interaction sequence.
#' @noRd
grpo_format_rollout_record <- function(
  predictor,
  trace,
  strip_demos = TRUE,
  path = "$"
) {
  if (length(trace$adapter_exchanges)) {
    prefix_msgs <- list()
    if (nzchar(trimws(trace$system_prompt %||% ""))) {
      prefix_msgs[[1L]] <- list(role = "system", content = trace$system_prompt)
    }
    if (!is.null(trace$react_prompt)) {
      prefix_msgs[[length(prefix_msgs) + 1L]] <- grpo_user_message(
        trace$react_prompt
      )
    }
    final_msgs <- grpo_adapter_messages(trace, predictor)
  } else {
    base_rec <- finetune_format_chat_record(
      predictor = predictor,
      inputs = trace$inputs,
      output = trace$output,
      strip_demos = strip_demos,
      path = path,
      raw_output = trace$raw_output,
      system_prompt = trace$system_prompt
    )
    n_base <- length(base_rec$messages)
    prefix_msgs <- base_rec$messages[-n_base]
    final_msgs <- base_rec$messages[n_base]
  }

  traj <- react_normalize_trajectory(trace$trajectory, truncate = FALSE)
  traj_msgs <- list()
  for (st in traj) {
    tool_name <- st$tool_name %||% ""
    is_finish <- identical(tolower(tool_name), "finish")
    if (nzchar(tool_name) && !is_finish) {
      parts <- c(
        if (nzchar(st$thought)) paste0("Thought: ", st$thought),
        paste0("Action: ", tool_name),
        paste0("Action Input: ", st$arguments)
      )
      traj_msgs[[length(traj_msgs) + 1L]] <- list(
        role = "assistant",
        content = paste(parts, collapse = "\n"),
        tool_calls = list(list(
          name = tool_name,
          arguments = st$arguments
        ))
      )
      traj_msgs[[length(traj_msgs) + 1L]] <- list(
        role = "tool",
        name = tool_name,
        content = st$observation %||% ""
      )
    } else if (nzchar(st$thought)) {
      traj_msgs[[length(traj_msgs) + 1L]] <- list(
        role = "assistant",
        content = paste0("Thought: ", st$thought)
      )
    }
  }

  record <- list(
    predictor_path = path,
    messages = c(prefix_msgs, traj_msgs, final_msgs)
  )
  if (length(traj)) {
    record$trajectory <- traj
  }
  record
}

# Backend identifiers and serving names may differ. Only a usable Chat
# identifies the policy that subsequent rollouts will actually call.
grpo_backend_chat_model <- function(chat, source) {
  model <- if (is_ellmer_chat(chat)) ellmer_chat_model_name(chat)
  if (!rlang::is_string(model) || !nzchar(trimws(model))) {
    cli::cli_abort(
      "{source} must supply an ellmer Chat with a model name",
      class = "dsprrr_rl_backend_error"
    )
  }
  model
}

# A Chat clone still reads the same remote weights. Compare the actual
# destinations, since a backend's step labels need not be serving model IDs.
grpo_same_policy_endpoint <- function(selected, current, unknown = TRUE) {
  if (identical(selected, current)) {
    return(TRUE)
  }
  selected_model <- ellmer_chat_model_name(selected)
  current_model <- ellmer_chat_model_name(current)
  if (is.null(selected_model) || is.null(current_model)) {
    return(unknown)
  }
  if (!identical(selected_model, current_model)) {
    return(FALSE)
  }
  endpoint <- function(chat) {
    url <- tryCatch(chat$get_provider()@base_url, error = function(e) NULL)
    if (!is.null(url)) sub("/+$", "", url)
  }
  left <- endpoint(selected)
  right <- endpoint(current)
  if (is.null(left) || is.null(right)) {
    return(unknown)
  }
  identical(left, right)
}

#' Prepare an isolated rollout Chat with optional sampling temperature
#' @noRd
grpo_rollout_chat <- function(chat, temperature = NULL) {
  if (is.null(chat)) {
    return(NULL)
  }
  cloned <- clone_ellmer_chat(chat, arg = ".llm", reset_turns = TRUE)
  if (!is.null(temperature)) {
    tryCatch(
      ellmer_chat_set_runtime_params(cloned, list(temperature = temperature)),
      error = function(e) NULL
    )
  }
  cloned
}

#' Override runtime sampling temperature on an isolated rollout module copy
#' @noRd
grpo_apply_rollout_temperature <- function(module, temperature = NULL) {
  if (is.null(temperature)) {
    return(invisible(NULL))
  }
  cfg <- module$config %||% list()
  cfg$temperature <- temperature
  params <- cfg$params %||% list()
  params$temperature <- temperature
  cfg$params <- params
  module$config <- cfg
  invisible(NULL)
}

# Multi-chain and RLM wrappers pass their Chat explicitly to their children.
# Use the outermost such wrapper for policy selection, but continue collecting
# training records at the individual predictor paths.
grpo_policy_modules <- function(program, targets) {
  graph <- module_graph(program, cycles = "error")
  wrapper <- vapply(
    graph$module,
    \(node) inherits(node, c("MultiChainComparisonModule", "RLMModule")),
    logical(1)
  )
  if (!any(wrapper)) {
    return(targets)
  }

  # Follow aliases, stopping at the first policy owner on each branch. A
  # wrapped predictor may also be called directly via a different branch.
  children <- split(graph$canonical_path, graph$parent_path)
  target_ids <- vapply(targets, rlang::obj_address, character(1))
  seen <- character()
  owners <- list()
  visit <- function(path) {
    if (path %in% seen) {
      return()
    }
    seen <<- c(seen, path)
    i <- match(path, graph$path)
    node <- graph$module[[i]]
    if (wrapper[[i]]) {
      mutable <- module_leaf_nodes(node)$id %in% target_ids
      if (!any(mutable)) {
        return()
      }
      if (!all(mutable)) {
        cli::cli_abort(
          c(
            "GRPO cannot update the shared Chat of {.cls {class(node)[1]}} at {.val {path}}.",
            "x" = "The wrapper would pass the updated policy to a frozen or untargeted module."
          ),
          class = "dsprrr_optimizer_ineligible_error"
        )
      }
    } else if (!path %in% names(targets)) {
      for (child in children[[path]]) {
        visit(child)
      }
      return()
    }
    owners[[path]] <<- node
  }
  visit("$")
  owners
}

#' Compile method for GRPO
#' @noRd
compile_grpo <- function(
  teleprompter,
  program,
  trainset,
  valset = NULL,
  .llm = NULL,
  control = NULL,
  ...
) {
  if (!inherits(program, "Module")) {
    cli::cli_abort("GRPO requires a Module object")
  }
  if (!is.data.frame(trainset)) {
    cli::cli_abort("{.arg trainset} must be a data frame")
  }
  if (nrow(trainset) == 0L) {
    cli::cli_warn("Empty trainset provided, returning unmodified program")
    return(program)
  }
  if (is.null(teleprompter@metric)) {
    cli::cli_abort("GRPO requires a reward metric function")
  }

  targets <- Filter(
    function(mod) inherits(mod, "PredictModule"),
    graph_demo_targets(program, boundaries = "respect")
  )
  if (length(targets) == 0L) {
    targets <- Filter(
      function(mod) inherits(mod, "PredictModule"),
      graph_instruction_targets(program, boundaries = "respect")
    )
  }
  if (length(targets) == 0L) {
    cli::cli_abort(
      c(
        "GRPO requires at least one mutable PredictModule target in the program graph",
        "i" = "Modules without prompt-template predictors (such as standalone RAGModule) are not supported."
      ),
      class = "dsprrr_optimizer_ineligible_error"
    )
  }
  target_paths <- names(targets)
  for (path in target_paths) {
    finetune_validate_target_module(targets[[path]], path = path)
  }
  is_single_root <- length(target_paths) == 1L && identical(target_paths, "$")

  control <- optimizer_control_for_teleprompter(
    teleprompter,
    control = control
  )
  budget <- new_optimizer_budget(control)
  backend <- teleprompter@backend %||% rl_jsonl_backend()

  if (!is.null(teleprompter@seed) && !is.na(teleprompter@seed)) {
    withr::local_seed(as.integer(teleprompter@seed))
  }

  policy_modules <- grpo_policy_modules(program, targets)
  binding_paths <- union(target_paths, names(policy_modules))
  needs_fallback <- any(vapply(
    policy_modules,
    \(mod) is.null(mod$chat),
    logical(1)
  ))
  policy_chat <- .llm %||%
    program$chat %||%
    if (needs_fallback) {
      tryCatch(
        get_default_chat(create = TRUE),
        error = function(e) NULL
      )
    } else {
      NULL
    }
  # Match the Chats used by the first rollout. A program-level fallback
  # doesn't override a predictor's own Chat, but an explicit .llm does.
  target_chats <- lapply(policy_modules, function(mod) {
    .llm %||% mod$chat %||% policy_chat
  })
  template_chat <- target_chats[[1L]]
  same_policy <- vapply(
    target_chats,
    grpo_same_policy_endpoint,
    logical(1),
    current = template_chat,
    unknown = FALSE
  )
  if (!all(same_policy)) {
    cli::cli_abort(
      c(
        "GRPO requires all mutable predictors to use the same model and endpoint.",
        "i" = "Pass {.arg .llm} to {.fn compile} to select one policy."
      ),
      class = "dsprrr_optimizer_ineligible_error"
    )
  }
  # A backend can use a different training identifier for the serving Chat.
  initial_model <- ellmer_chat_model_name(template_chat)
  backend_model <- teleprompter@target_model %||% initial_model

  session_config <- utils::modifyList(
    list(
      num_train_steps = teleprompter@num_train_steps,
      batch_size = teleprompter@num_dspy_examples_per_grpo_step,
      group_size = teleprompter@num_rollouts_per_input,
      kl_coeff = teleprompter@kl_coeff,
      advantage_eps = teleprompter@advantage_eps,
      target_paths = target_paths
    ),
    teleprompter@train_kwargs
  )
  session <- backend$start(model = backend_model, config = session_config)
  stop_reason_backend <- "error"
  on.exit(
    tryCatch(
      backend$stop(session, reason = stop_reason_backend),
      error = function(e) NULL
    ),
    add = TRUE
  )

  input_names <- get_input_names(program$signature)
  metric <- teleprompter@metric
  current_model <- initial_model %||% backend_model

  working_program <- copy_module(program)
  bindings <- named_modules(working_program)[binding_paths]
  if (isTRUE(teleprompter@strip_demos)) {
    for (target_mod in bindings[target_paths]) {
      target_mod$demos <- list()
    }
  }
  # Bind once so rollouts, validation and the selected program inherit the
  # same fallback, even on frozen leaves outside the training targets.
  if (!is.null(policy_chat)) {
    for (mod in bindings) {
      if (!is.null(.llm) || is.null(mod$chat)) {
        mod$chat <- clone_ellmer_chat(
          policy_chat,
          arg = ".llm",
          reset_turns = TRUE
        )
      }
    }
    leaves <- module_leaf_nodes(working_program, cycles = "error")
    for (leaf in leaves$module) {
      if (is.null(leaf$chat)) {
        leaf$chat <- clone_ellmer_chat(
          policy_chat,
          arg = ".llm",
          reset_turns = TRUE
        )
      }
    }
  }
  best_program <- copy_module(working_program)
  best_model <- current_model
  best_val_score <- NA_real_
  best_trial <- NULL
  best_overwritten <- FALSE

  step_rows <- list()
  total_rollouts <- 0L
  total_groups_used <- 0L
  total_groups_skipped <- 0L
  steps_executed <- 0L

  for (step in seq_len(teleprompter@num_train_steps)) {
    if (optimizer_budget_stopped(budget)) {
      break
    }
    step_unit_id <- paste0("grpo:step:", step)
    if (
      !optimizer_budget_preflight(
        budget,
        stage = "grpo_step",
        planned = list(trials = 1L),
        unit_id = step_unit_id,
        work_unit = "optimizer_trial",
        max_started = 0L
      )
    ) {
      break
    }

    batch_n <- min(teleprompter@num_dspy_examples_per_grpo_step, nrow(trainset))
    batch_indices <- sample.int(nrow(trainset), size = batch_n)

    step_records <- list()
    step_rewards <- numeric()
    step_groups_used <- 0L
    step_groups_skipped <- 0L
    step_rollouts <- 0L

    for (b_pos in seq_along(batch_indices)) {
      if (optimizer_budget_stopped(budget)) {
        break
      }
      row_idx <- batch_indices[[b_pos]]
      row_df <- trainset[row_idx, , drop = FALSE]
      example_inputs <- finetune_extract_row_inputs(row_df, input_names)
      group_id <- paste0("step:", step, ":row:", row_idx)

      group_rewards <- rep(NA_real_, teleprompter@num_rollouts_per_input)
      group_traces <- vector("list", teleprompter@num_rollouts_per_input)
      group_started <- FALSE

      for (g in seq_len(teleprompter@num_rollouts_per_input)) {
        if (optimizer_budget_stopped(budget)) {
          break
        }
        unit_id <- paste0("grpo:", group_id, ":rollout:", g)
        if (
          !optimizer_budget_preflight(
            budget,
            stage = "grpo_rollout",
            planned = list(
              metric_calls = 1L,
              provider_calls = 1L,
              input_tokens = 1L,
              output_tokens = 1L,
              total_tokens = 1L
            ),
            unit_id = unit_id,
            work_unit = "grpo_rollout",
            max_started = 0L
          )
        ) {
          break
        }

        group_started <- TRUE
        rollout_prog <- copy_module(working_program)
        rollout_bindings <- named_modules(rollout_prog)[binding_paths]
        for (mod in rollout_bindings) {
          grpo_apply_rollout_temperature(
            mod,
            temperature = teleprompter@rollout_temperature
          )
          target_chat <- mod$chat %||% policy_chat
          if (!is.null(target_chat)) {
            mod$chat <- grpo_rollout_chat(
              target_chat,
              temperature = teleprompter@rollout_temperature
            )
          }
        }
        collector <- new_predictor_trace_collector(
          rollout_bindings[target_paths],
          full_trajectory = TRUE
        )

        run_out <- tryCatch(
          {
            on.exit(clear_predictor_trace_collector(collector), add = TRUE)
            with_rollout_scope(
              unit_id,
              with_dsprrr_context_sync(
                list(bootstrap_trace_collector = collector),
                rollout_prog$forward(
                  example_inputs,
                  .llm = NULL,
                  trace = TRUE,
                  .cache = FALSE
                )
              )
            )
          },
          error = function(e) e
        )

        if (inherits(run_out, "condition")) {
          record_optimizer_usage(
            budget,
            optimizer_unknown_provider_usage(),
            stage = "grpo_rollout",
            unit_id = unit_id,
            work_unit = "grpo_rollout",
            max_started = 1L
          )
          record_optimizer_outcome(
            budget,
            success = FALSE,
            stage = "grpo_rollout",
            condition = run_out
          )
          optimizer_budget_complete_unit(budget, unit_id)
          next
        }

        prediction <- optimizer_forward_output(run_out)
        captured <- collect_predictor_traces(collector, target_paths)
        row_meta <- if (
          is.data.frame(run_out) &&
            "metadata" %in% names(run_out) &&
            nrow(run_out) > 0L
        ) {
          run_out$metadata[[1L]] %||% list()
        } else {
          list()
        }
        trace_events <- if (length(rollout_prog$state$traces) > 0L) {
          list(rollout_prog$state$traces[[length(rollout_prog$state$traces)]])
        } else {
          list()
        }
        prog_trace <- new_program_trace(
          events = trace_events,
          metadata = row_meta,
          row_id = row_idx,
          epoch = g
        )

        row_usage <- optimizer_forward_usage(rollout_prog, run_out)
        row_usage$metric_calls <- 1L

        metric_res <- tryCatch(
          normalize_metric_result(
            invoke_metric(metric, prediction, row_df, prog_trace)
          ),
          error = function(e) e
        )
        if (inherits(metric_res, "condition")) {
          record_optimizer_usage(
            budget,
            row_usage,
            stage = "grpo_rollout",
            unit_id = unit_id,
            work_unit = "grpo_rollout",
            max_started = 1L
          )
          record_optimizer_outcome(
            budget,
            success = FALSE,
            stage = "grpo_rollout",
            condition = metric_res
          )
          optimizer_budget_complete_unit(budget, unit_id)
          next
        }

        record_optimizer_usage(
          budget,
          row_usage,
          stage = "grpo_rollout",
          unit_id = unit_id,
          work_unit = "grpo_rollout",
          max_started = 1L
        )
        record_optimizer_outcome(budget, success = TRUE, stage = "grpo_rollout")
        optimizer_budget_complete_unit(budget, unit_id)

        step_rollouts <- step_rollouts + 1L
        total_rollouts <- total_rollouts + 1L
        group_rewards[[g]] <- metric_res$score
        step_rewards <- c(step_rewards, metric_res$score)

        # Format captured predictor calls for this rollout
        rollout_msgs <- list()
        for (path in target_paths) {
          traces <- captured[[path]] %||% list()
          if (length(traces) == 0L && is_single_root) {
            chat <- if (
              is.data.frame(run_out) &&
                "chat" %in% names(run_out) &&
                nrow(run_out) > 0L
            ) {
              run_out$chat[[1L]]
            }
            traces <- list(list(
              inputs = example_inputs,
              output = prediction,
              system_prompt = graph_rollout_system_prompt(collector, chat),
              trajectory = row_meta$trajectory %||% NULL
            ))
          }
          student_target <- bindings[[path]]
          for (tr in traces) {
            rollout_msgs[[
              length(rollout_msgs) + 1L
            ]] <- grpo_format_rollout_record(
              predictor = student_target,
              trace = tr,
              strip_demos = teleprompter@strip_demos,
              path = path
            )
          }
        }
        group_traces[[g]] <- rollout_msgs
      }

      if (!group_started) {
        break
      }
      adv_info <- grpo_compute_group_advantages(
        group_rewards,
        eps = teleprompter@advantage_eps
      )
      if (
        isTRUE(teleprompter@skip_zero_variance) &&
          isTRUE(adv_info$zero_variance)
      ) {
        step_groups_skipped <- step_groups_skipped + 1L
        total_groups_skipped <- total_groups_skipped + 1L
        next
      }

      step_groups_used <- step_groups_used + 1L
      total_groups_used <- total_groups_used + 1L

      for (g in seq_len(teleprompter@num_rollouts_per_input)) {
        if (is.na(adv_info$advantages[[g]]) || is.null(group_traces[[g]])) {
          next
        }
        for (rec in group_traces[[g]]) {
          step_rec <- list(
            step = as.integer(step),
            group_id = group_id,
            rollout = as.integer(g),
            predictor_path = rec$predictor_path,
            messages = rec$messages,
            reward = as.numeric(group_rewards[[g]]),
            advantage = as.numeric(adv_info$advantages[[g]]),
            group_mean_reward = as.numeric(adv_info$mean_reward),
            group_sd_reward = as.numeric(adv_info$sd_reward)
          )
          if (!is.null(rec$trajectory)) {
            step_rec$trajectory <- rec$trajectory
          }
          step_records[[length(step_records) + 1L]] <- step_rec
        }
      }
    }

    # Charge a trial once a rollout starts, even if the provider or metric
    # fails. A budget that blocks the first rollout leaves no trial.
    if (step_groups_used + step_groups_skipped == 0L) {
      break
    }

    # Dispatch policy update step when qualifying rollout records exist
    policy_updated <- FALSE
    if (length(step_records) > 0L) {
      step_out <- backend$step(
        session = session,
        batch_records = step_records,
        step_index = step
      )
      if (!is.null(step_out$session)) {
        session <- step_out$session
      }
      policy_updated <- !isFALSE(step_out$policy_updated)
      if (policy_updated) {
        previous_model <- backend_model
        if (!is.null(step_out$model)) {
          backend_model <- as.character(step_out$model)[[1L]]
        }
        updated_chat <- step_out$chat %||%
          backend$as_chat(session, backend_model, template_chat = template_chat)
        if (
          is.null(updated_chat) && !identical(backend_model, previous_model)
        ) {
          cli::cli_abort(
            c(
              "The GRPO backend changed models without providing a Chat at step {step}",
              "i" = "Return the updated Chat from {.fn step} or {.fn as_chat}.",
              "i" = "For export-only steps, return {.code policy_updated = FALSE}."
            ),
            class = "dsprrr_rl_backend_error"
          )
        }
        if (!is.null(updated_chat)) {
          current_model <- grpo_backend_chat_model(
            updated_chat,
            "step() or as_chat()"
          )
          for (mod in bindings) {
            mod$chat <- updated_chat
          }
        }
      }
    }

    steps_executed <- step
    val_score <- NA_real_
    if (
      !is.null(valset) &&
        !is.null(teleprompter@eval_every) &&
        (step %% teleprompter@eval_every == 0L) &&
        !optimizer_budget_stopped(budget)
    ) {
      val_prog <- copy_module(working_program)
      val_eval <- optimizer_eval_program(
        val_prog,
        valset,
        metric = metric,
        .llm = NULL,
        # A backend can update weights without changing the model or endpoint.
        .cache = FALSE,
        control = control,
        budget = budget,
        stage = "grpo_validation",
        unit_id = paste0("grpo:step:", step, ":val"),
        complete_unit = FALSE
      )
      val_score <- val_eval@mean_score
    }

    # Follow the latest policy until a validation score selects a checkpoint.
    trial_model <- current_model
    if (
      is.na(best_val_score) ||
        (!is.na(val_score) && val_score >= best_val_score)
    ) {
      best_val_score <- val_score
      best_program <- copy_module(working_program)
      if (!is.na(val_score) && !is.null(backend$snapshot_chat)) {
        snapshot <- backend$snapshot_chat(session, backend_model, step)
        trial_model <- grpo_backend_chat_model(snapshot, "snapshot_chat()")
        for (mod in named_modules(best_program)[binding_paths]) {
          mod$chat <- clone_ellmer_chat(
            snapshot,
            arg = "snapshot_chat()",
            reset_turns = FALSE
          )
        }
      }
      best_model <- trial_model
      best_trial <- as.integer(step)
      best_overwritten <- FALSE
    } else if (policy_updated && !best_overwritten) {
      # Remember reuse even if a later step moves to a different endpoint.
      best_overwritten <- any(vapply(
        names(policy_modules),
        function(path) {
          grpo_same_policy_endpoint(
            graph_target_module(best_program, path)$chat %||% policy_chat,
            bindings[[path]]$chat %||% policy_chat
          )
        },
        logical(1)
      ))
    }

    step_rows[[length(step_rows) + 1L]] <- tibble::tibble(
      trial_id = as.integer(step),
      step = as.integer(step),
      score = NA_real_,
      mean_reward = if (length(step_rewards) > 0L) {
        mean(step_rewards, na.rm = TRUE)
      } else {
        NA_real_
      },
      val_score = as.numeric(val_score),
      n_rollouts = as.integer(step_rollouts),
      n_groups_used = as.integer(step_groups_used),
      n_groups_skipped = as.integer(step_groups_skipped),
      n_records_sent = as.integer(length(step_records)),
      model = as.character(trial_model %||% NA_character_)
    )
    optimizer_budget_count_trial(budget, "grpo_step", step_unit_id)
    optimizer_budget_complete_unit(budget, step_unit_id)

    if (optimizer_budget_stopped(budget)) {
      break
    }
  }

  if (best_overwritten) {
    cli::cli_abort(
      c(
        "GRPO cannot return the policy selected at validation step {best_trial}",
        "x" = "A later update reused its model and endpoint.",
        "i" = "Return versioned Chats or supply {.arg snapshot_chat} to {.fn rl_training_backend}."
      ),
      class = "dsprrr_rl_backend_error"
    )
  }

  if (!is_single_root) {
    module_graph_refresh_all(best_program)
  }

  trials <- if (length(step_rows) > 0L) {
    purrr::list_rbind(step_rows)
  } else {
    tibble::tibble(
      trial_id = integer(),
      step = integer(),
      score = numeric(),
      mean_reward = numeric(),
      val_score = numeric(),
      n_rollouts = integer(),
      n_groups_used = integer(),
      n_groups_skipped = integer(),
      n_records_sent = integer(),
      model = character()
    )
  }

  trials$score <- if (is.na(best_val_score)) {
    trials$mean_reward
  } else {
    trials$val_score
  }
  if (all(is.na(trials$score))) {
    best_trial <- NULL
  }
  best_score <- if (is.null(best_trial)) {
    NA_real_
  } else {
    trials$score[[best_trial]]
  }

  budget_summary <- optimizer_budget_summary(budget)
  record_optimization_result(
    best_program,
    optimizer = "GRPO",
    status = if (optimizer_budget_stopped(budget)) "partial" else "completed",
    best_score = best_score,
    best_trial = best_trial,
    best_params = list(
      backend = backend$name,
      steps_executed = as.integer(steps_executed),
      model = best_model %||% NA_character_
    ),
    trials = trials,
    lineage = list(
      target_paths = target_paths,
      steps_executed = as.integer(steps_executed),
      final_model = current_model %||% NA_character_
    ),
    budget = budget_summary,
    stop_reason = optimization_stop_reason(budget_summary),
    extensions = list(
      backend = backend$name,
      num_train_steps = teleprompter@num_train_steps,
      num_dspy_examples_per_grpo_step = teleprompter@num_dspy_examples_per_grpo_step,
      num_rollouts_per_input = teleprompter@num_rollouts_per_input,
      kl_coeff = teleprompter@kl_coeff,
      skip_zero_variance = teleprompter@skip_zero_variance,
      target_paths = target_paths,
      total_rollouts = as.integer(total_rollouts),
      total_groups_used = as.integer(total_groups_used),
      total_groups_skipped = as.integer(total_groups_skipped),
      final_model = current_model %||% NA_character_
    )
  )

  stop_reason_backend <- if (optimizer_budget_stopped(budget)) {
    "budget_stopped"
  } else {
    "completed"
  }
  best_program
}

# Print a GRPO object through its S7 method.
print_grpo <- function(x, ...) {
  cli::cli_h3("GRPO Teleprompter")
  cli::cli_text(
    "{.field backend}: {if (is.null(x@backend)) 'jsonl (default)' else x@backend$name}"
  )
  cli::cli_text("{.field num_train_steps}: {x@num_train_steps}")
  cli::cli_text(
    "{.field batch_size}: {x@num_dspy_examples_per_grpo_step} examples/step"
  )
  cli::cli_text(
    "{.field num_rollouts_per_input}: {x@num_rollouts_per_input}"
  )
  cli::cli_text("{.field kl_coeff}: {x@kl_coeff}")
  cli::cli_text("{.field skip_zero_variance}: {x@skip_zero_variance}")
  if (!is.null(x@seed)) {
    cli::cli_text("{.field seed}: {x@seed}")
  }
  invisible(x)
}
