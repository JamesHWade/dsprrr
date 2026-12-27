test_that("module_fn() propagates .metadata tokens, cost, model, and decisions into traces", {
  with_prompt_history({
    mod <- module_fn(
      "text -> label: enum('spam', 'ham')",
      function(text) {
        list(
          label = "spam",
          .metadata = list(
            model = "typesafe/jev-1.14",
            prompt = text,
            tokens = list(input_tokens = 120L, output_tokens = 0L),
            cost = 0.00004,
            confidence = c(label = 0.96),
            probabilities = list(label = c(spam = 0.96, ham = 0.04))
          )
        )
      }
    )

    res <- run(mod, text = "Win a free prize!", .return_format = "structured")
    expect_identical(res$output, list(label = "spam"))
    expect_identical(res$metadata$input_tokens, 120L)
    expect_identical(res$metadata$output_tokens, 0L)
    expect_identical(res$metadata$total_tokens, 120L)
    expect_equal(res$metadata$cost, 0.00004)
    expect_identical(res$metadata$model, "typesafe/jev-1.14")

    summary <- summarize_traces(mod)
    expect_identical(summary$n_traces, 1L)
    expect_equal(summary$total_input_tokens, 120)
    expect_equal(summary$total_tokens, 120)
    expect_equal(summary$total_cost, 0.00004)

    sc <- session_cost()
    expect_identical(sc$n_calls, 1L)
    expect_identical(sc$tokens_in, 120L)
    expect_equal(sc$cost, 0.00004)
  })

  # Output-only partial token telemetry is also recorded in session history
  with_prompt_history({
    out_only <- module_fn(
      "text -> label: string",
      function(text) {
        list(
          label = "ok",
          .metadata = list(tokens = list(output_tokens = 10L))
        )
      }
    )
    run(out_only, text = "hello")
    sc2 <- session_cost()
    expect_identical(sc2$n_calls, 1L)
    expect_identical(sc2$tokens_out, 10L)
  })
})

test_that("system_one_module() maps signature primitives, decodes evidence, and integrates with evaluate()", {
  captured <- list()
  transport <- function(body, url, headers) {
    captured <<- append(
      captured,
      list(list(body = body, url = url, headers = headers))
    )
    list(
      model = "typesafe/jev-1.14",
      answers = list(
        kind = list(
          choice = "bug",
          confidence = 0.93,
          probabilities = list(bug = 0.93, feature = 0.07)
        ),
        urgent = list(probability = 0.82),
        severity = list(
          score = 1.7,
          confidence = 0.85,
          probabilities = list(low = 0.05, medium = 0.2, high = 0.75)
        )
      ),
      usage = list(prompt_tokens = 85L, completion_tokens = 0L, cost = 0.00003)
    )
  }

  sig <- signature(
    inputs = list(input("issue", description = "Issue text")),
    output_type = ellmer::type_object(
      kind = ellmer::type_enum(
        values = c("bug", "feature"),
        description = "Issue category"
      ),
      urgent = ellmer::type_boolean(description = "Requires urgent triage?"),
      severity = ellmer::type_enum(
        values = c("low", "medium", "high"),
        description = "Severity rubric"
      )
    ),
    instructions = "Classify repository issues."
  )

  mod <- system_one_module(
    sig,
    model = "typesafe/jev-1.14",
    provider = "openrouter",
    api_key = "test-key",
    criteria = list(
      kind = c(bug = "Defect report", feature = "Enhancement request")
    ),
    decisions = list(
      urgent = decision_bool(threshold = 0.8),
      severity = decision_score(criteria = c("Minor", "Degraded", "Outage"))
    ),
    .transport = transport
  )

  expect_s3_class(mod, "SystemOneModule")
  expect_s3_class(mod, "FnModule")

  res <- run(
    mod,
    issue = "Checkout returns HTTP 500",
    .return_format = "structured"
  )
  expect_identical(res$output$kind, "bug")
  expect_true(res$output$urgent)
  expect_identical(res$output$severity, "high")
  expect_identical(res$metadata$provider_calls, 1L)
  expect_equal(res$metadata$cost, 0.00003)
  expect_identical(res$metadata$total_tokens, 85L)
  expect_equal(res$metadata$min_confidence, 0.025, tolerance = 1e-12)

  # Request payload matches OpenRouter Decisions API schema
  expect_length(captured, 1L)
  req <- captured[[1L]]
  expect_identical(req$url, "https://openrouter.ai/api/v1/decisions")
  expect_identical(req$headers$Authorization, "Bearer test-key")
  expect_identical(req$body$model, "typesafe/jev-1.14")
  expect_identical(req$body$questions$kind$type, "choice")
  expect_identical(req$body$questions$kind$criteria$bug, "Defect report")
  expect_identical(req$body$questions$urgent$type, "noul")
  expect_identical(req$body$questions$severity$type, "score")

  # decision_evidence() extracts calibrated probabilities seamlessly
  ev <- decision_evidence(res)
  expect_s3_class(ev, "tbl_df")
  expect_identical(nrow(ev), 3L)
  expect_identical(ev$field, c("kind", "urgent", "severity"))
  expect_equal(ev$probability[[2L]], 0.82)
  expect_equal(ev$score[[3L]], 1.7)
  expect_identical(ev$level[[3L]], 2L)

  # summarize_traces() reflects cost & tokens
  ts <- summarize_traces(mod)
  expect_equal(ts$total_input_tokens, 85)
  expect_equal(ts$total_cost, 0.00003)

  # Choice weights override winning label locally
  mod_weighted <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(
      kind = decision_choice(weights = c(bug = 0.01, feature = 10)),
      urgent = decision_bool(threshold = 0.9),
      severity = decision_score()
    ),
    .transport = transport
  )
  res_w <- run(mod_weighted, issue = "Test")
  expect_identical(res_w$kind, "feature")
  expect_false(res_w$urgent)
  expect_identical(captured[[2L]]$url, "http://localhost:11434/v1/systemone")
})

test_that("System One counts one transport per row and respects provider limits", {
  calls <- 0L
  classify <- system_one_module(
    "text -> urgent: bool",
    provider = "ollama",
    .transport = function(...) {
      calls <<- calls + 1L
      list(answers = list(urgent = list(probability = 0.8)))
    }
  )
  prepare <- module_fn("issue -> text", function(issue) issue)
  program <- pipeline(prepare, classify)
  data <- data.frame(issue = letters[1:3], urgent = TRUE)
  metric <- metric_exact_match(field = "urgent")
  evaluated <- eval_program(program, data, metric, .cache = FALSE)
  expect_identical(calls, 3L)
  expect_identical(evaluated@provider_calls, 3L)
  expect_false(evaluated@provider_usage_unknown)

  for (limit in c(0L, 2L)) {
    calls <- 0L
    control <- optimizer_control(max_provider_calls = limit)
    budget <- new_optimizer_budget(control)
    optimizer_eval_program(
      classify,
      data.frame(text = data$issue, urgent = TRUE),
      metric,
      control = control,
      budget = budget,
      stage = "baseline",
      unit_id = "system-one",
      .cache = FALSE
    )
    expect_identical(calls, limit)
    expect_equal(budget$provider_calls, limit)
    expect_identical(budget$stop_reason$code, "max_provider_calls")
  }
})

test_that("system_one_module() validates unsupported output types and missing answers", {
  expect_error(
    system_one_module("text -> freeform: string"),
    class = "dsprrr_system_one_schema_error"
  )

  bad_mod <- system_one_module(
    "text -> ok: bool",
    provider = "ollama",
    .transport = function(body, url, headers) list(answers = list())
  )
  expect_error(
    run(bad_mod, text = "hi"),
    class = "dsprrr_system_one_response_error"
  )

  # Single-field scalar signature works cleanly
  scalar_mod <- system_one_module(
    "text -> ok: bool",
    provider = "ollama",
    .transport = function(body, url, headers) {
      list(
        answers = list(ok = list(probability = 0.91)),
        usage = list(prompt_tokens = 12L, cost = 0.00001)
      )
    }
  )
  res <- run(scalar_mod, text = "valid", .return_format = "structured")
  expect_identical(res$output, list(ok = TRUE))
  expect_equal(res$metadata$cost, 0.00001)
})

test_that("system_one_module() excludes .llm/.cache controls and aligns ordered-enum probabilities", {
  seen_inputs <- NULL
  seen_state <- NULL
  transport <- function(body, url, headers) {
    seen_state <<- body$state
    list(
      answers = list(
        severity = list(
          # Deliberately reversed JSON member order relative to low/medium/high
          probabilities = list(high = 0.9, medium = 0.1, low = 0)
        )
      ),
      usage = list(prompt_tokens = 20L, completion_tokens = 0L, cost = 0.00001)
    )
  }

  sig <- signature(
    "issue -> severity: enum('low', 'medium', 'high')",
    instructions = "Rate issue severity."
  )
  mod_default <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(severity = decision_score()),
    .transport = transport
  )

  # Passing .llm, scoped LM, and .cache must not leak into formatted state
  dummy_chat <- new_test_chat()
  res <- with_lm(
    dummy_chat,
    run(
      mod_default,
      issue = "Production outage",
      .llm = dummy_chat,
      .cache = FALSE,
      .return_format = "structured"
    )
  )
  expect_identical(res$output$severity, "high")
  expect_equal(res$metadata$decisions$severity$score, 1.9, tolerance = 1e-12)
  expect_identical(
    names(res$metadata$decisions$severity$probabilities),
    c("low", "medium", "high")
  )
  expect_match(seen_state, "issue: Production outage")
  expect_false(grepl("\\.llm|\\.cache", seen_state))

  # Custom state_fn also receives only signature inputs
  mod_custom_state <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(severity = decision_score()),
    state_fn = function(inputs) {
      seen_inputs <<- inputs
      paste("STATE:", inputs$issue)
    },
    .transport = transport
  )
  res2 <- run(
    mod_custom_state,
    issue = "Minor typo",
    .llm = dummy_chat,
    .cache = FALSE
  )
  expect_identical(names(seen_inputs), "issue")
  expect_identical(res2$severity, "high")
})

test_that("system_one_module() rejects choices with zero remaining weighted probability mass", {
  transport <- function(body, url, headers) {
    list(
      answers = list(
        kind = list(
          choice = "blocked",
          probabilities = list(blocked = 1, allowed = 0)
        )
      ),
      usage = list(prompt_tokens = 10L, completion_tokens = 0L)
    )
  }

  sig <- signature("text -> kind: enum('blocked', 'allowed')")
  mod <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(kind = decision_choice(weights = c(blocked = 0))),
    .transport = transport
  )

  expect_error(
    run(mod, text = "test"),
    class = "dsprrr_decision_evidence_error"
  )

  # Choice weights also require probability evidence to be present
  mod_no_probs <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(kind = decision_choice(weights = c(blocked = 0))),
    .transport = function(body, url, headers) {
      list(
        answers = list(kind = list(choice = "blocked")),
        usage = list(prompt_tokens = 10L, completion_tokens = 0L)
      )
    }
  )
  expect_error(
    run(mod_no_probs, text = "test"),
    class = "dsprrr_decision_evidence_error"
  )
})

test_that("system_one_module() validates decision settings eagerly and breaks weighted ties in enum order", {
  sig_bool <- signature("text -> urgent: bool")
  expect_error(
    system_one_module(
      sig_bool,
      provider = "ollama",
      decisions = list(urgent = decision_bool(threshold = 2))
    ),
    class = "dsprrr_decision_config_error"
  )

  sig_choice <- signature("text -> kind: enum('a', 'b', 'c')")
  expect_error(
    system_one_module(
      sig_choice,
      provider = "ollama",
      decisions = list(kind = decision_choice(weights = c(bloked = 0)))
    ),
    class = "dsprrr_decision_config_error"
  )
  expect_error(
    system_one_module(
      sig_choice,
      provider = "ollama",
      decisions = list(kind = decision_choice(weights = c(a = 0, b = 0, c = 0)))
    ),
    class = "dsprrr_decision_config_error"
  )
  expect_error(
    system_one_module(
      sig_choice,
      provider = "ollama",
      decisions = list(unknown_field = decision_choice())
    ),
    class = "dsprrr_decision_config_error"
  )

  # Weighted tie resolves in declared enum order regardless of JSON member order
  for (prob_payload in list(
    list(c = 0.5, b = 0.25, a = 0.25),
    list(a = 0.25, b = 0.25, c = 0.5),
    list(b = 0.25, c = 0.5, a = 0.25)
  )) {
    mod_tie <- system_one_module(
      sig_choice,
      provider = "ollama",
      decisions = list(kind = decision_choice(weights = c(c = 0))),
      .transport = function(body, url, headers) {
        list(
          answers = list(
            kind = list(choice = "c", probabilities = prob_payload)
          ),
          usage = list(prompt_tokens = 10L, completion_tokens = 0L)
        )
      }
    )
    expect_identical(run(mod_tie, text = "test")$kind, "a")
  }

  # Ordered-enum score rejects zero-mass and negative probabilities
  sig_score <- signature("text -> sev: enum('low', 'medium', 'high')")
  for (bad_probs in list(
    list(low = 0, medium = 0, high = 0),
    list(low = -0.2, medium = 0.7, high = 0.5)
  )) {
    mod_bad_score <- system_one_module(
      sig_score,
      provider = "ollama",
      decisions = list(sev = decision_score()),
      .transport = function(body, url, headers) {
        list(
          answers = list(sev = list(probabilities = bad_probs)),
          usage = list(prompt_tokens = 10L, completion_tokens = 0L)
        )
      }
    )
    expect_error(
      run(mod_bad_score, text = "test"),
      class = "dsprrr_decision_evidence_error"
    )
  }
})

test_that("system_one_module() preserves all enum options when partial named choice criteria are given", {
  seen_questions <- NULL
  transport <- function(body, url, headers) {
    seen_questions <<- body$questions
    list(
      answers = list(
        kind = list(
          choice = "feature",
          probabilities = list(bug = 0.2, feature = 0.8)
        )
      ),
      usage = list(prompt_tokens = 10L, completion_tokens = 0L)
    )
  }

  sig <- signature("issue -> kind: enum('bug', 'feature')")
  mod <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(
      kind = decision_choice(criteria = c(bug = "Defect report"))
    ),
    .transport = transport
  )

  res <- run(mod, issue = "Add dark mode")
  expect_identical(res$kind, "feature")
  expect_identical(names(seen_questions$kind$criteria), c("bug", "feature"))
  expect_identical(seen_questions$kind$criteria$bug, "Defect report")
  expect_identical(seen_questions$kind$criteria$feature, "feature")
})

test_that("system_one_module() persists and restores cleanly via save_program() / load_program()", {
  mock_transport <- function(body, url, headers) {
    list(
      answers = list(
        kind = list(
          choice = "bug",
          probabilities = list(bug = 0.9, feature = 0.1)
        )
      ),
      usage = list(prompt_tokens = 15L, completion_tokens = 0L)
    )
  }

  sig <- signature(
    "issue -> kind: enum('bug', 'feature')",
    instructions = "Triage issues."
  )

  # Default transport requires no registry and trusted = FALSE
  mod_default <- system_one_module(
    sig,
    model = "typesafe/jev-latest",
    provider = "openrouter",
    decisions = list(
      kind = decision_choice(
        weights = c(bug = 1.5),
        criteria = c(bug = "Defect report")
      )
    )
  )
  path_default <- tempfile(fileext = ".rds")
  withr::defer(unlink(path_default))
  save_program(mod_default, path_default)
  restored_default <- load_program(path_default)
  expect_s3_class(restored_default, "SystemOneModule")
  expect_identical(
    program_artifact_id(restored_default),
    program_artifact_id(program_artifact(mod_default))
  )

  # Custom transport persists via named registry, including inside a PipelineModule
  mod_custom <- system_one_module(
    sig,
    provider = "ollama",
    decisions = list(kind = decision_choice(weights = c(bug = 2))),
    .transport = mock_transport
  )
  pipe <- pipeline(mod_custom)
  path_pipe <- tempfile(fileext = ".rds")
  withr::defer(unlink(path_pipe))
  save_program(pipe, path_pipe, registry = list(mock_t = mock_transport))
  restored_pipe <- load_program(
    path_pipe,
    registry = list(mock_t = mock_transport)
  )
  res <- run(restored_pipe, issue = "Crash on startup")
  expect_identical(res$kind, "bug")
})

test_that("explicit choices use the selected option's validated evidence", {
  predict_choice <- function(probabilities) {
    mod <- system_one_module(
      "issue -> kind: enum('bug', 'feature')",
      provider = "ollama",
      .transport = function(body, url, headers) {
        list(
          answers = list(
            kind = list(choice = "bug", probabilities = probabilities)
          )
        )
      }
    )
    run(mod, issue = "test", .return_format = "structured")
  }

  result <- predict_choice(list(0.1, 0.9))
  expect_identical(result$output$kind, "bug")
  expect_equal(result$metadata$min_confidence, 0.1)
  expect_equal(
    result$metadata$decisions$kind$probabilities,
    c(bug = 0.1, feature = 0.9)
  )
  expect_error(
    predict_choice(list(bug = -0.1, feature = 1.1)),
    class = "dsprrr_decision_evidence_error"
  )
  expect_error(
    predict_choice(list(bug = 0.2, unknown = 0.8)),
    class = "dsprrr_system_one_response_error"
  )
})

test_that("System One rejects malformed provider confidence", {
  for (confidence in list(-0.1, Inf, list(0.7, 0.3))) {
    mod <- system_one_module(
      "issue -> urgent: bool",
      provider = "ollama",
      .transport = function(body, url, headers) {
        list(
          answers = list(
            urgent = list(probability = 0.8, confidence = confidence)
          )
        )
      }
    )
    expect_error(
      run(mod, issue = "test"),
      class = "dsprrr_decision_evidence_error"
    )
  }
})

test_that("system_one_module() validates probability evidence for unweighted choices", {
  sig <- signature("issue -> kind: enum('bug', 'feature')")

  for (bad_probs in list(
    list(bug = 0, feature = 0),
    list(bug = -0.2, feature = 0.8),
    list(bug = NA_real_, feature = 0.8),
    list(bug = Inf, feature = 0.2),
    list(bug = 1.5, feature = 0),
    list()
  )) {
    mod <- system_one_module(
      sig,
      provider = "ollama",
      .transport = function(body, url, headers) {
        list(
          answers = list(kind = list(probabilities = bad_probs)),
          usage = list(prompt_tokens = 10L, completion_tokens = 0L)
        )
      }
    )
    expect_error(
      run(mod, issue = "test"),
      class = "dsprrr_decision_evidence_error"
    )
  }

  # Unknown probability level names are rejected cleanly
  mod_unknown <- system_one_module(
    sig,
    provider = "ollama",
    .transport = function(body, url, headers) {
      list(
        answers = list(
          kind = list(probabilities = list(bogus = 0.9, bug = 0.1))
        ),
        usage = list(prompt_tokens = 10L, completion_tokens = 0L)
      )
    }
  )
  expect_error(
    run(mod_unknown, issue = "test"),
    class = "dsprrr_system_one_response_error"
  )

  # Valid probability-only response works (including declared-order tie breaking)
  mod_tie <- system_one_module(
    sig,
    provider = "ollama",
    .transport = function(body, url, headers) {
      list(
        answers = list(
          kind = list(probabilities = list(feature = 0.5, bug = 0.5))
        ),
        usage = list(prompt_tokens = 10L, completion_tokens = 0L)
      )
    }
  )
  expect_identical(run(mod_tie, issue = "test")$kind, "bug")

  # Boolean confidence is always threshold-relative even when provider sends confidence
  sig_bool <- signature("issue -> urgent: bool")
  mod_bool <- system_one_module(
    sig_bool,
    provider = "ollama",
    decisions = list(urgent = decision_bool(threshold = 0.8)),
    .transport = function(body, url, headers) {
      list(
        answers = list(urgent = list(probability = 0.8, confidence = 0.95)),
        usage = list(prompt_tokens = 10L, completion_tokens = 0L)
      )
    }
  )
  res_bool <- run(mod_bool, issue = "edge", .return_format = "structured")
  ev_bool <- decision_evidence(res_bool)
  expect_true(isTRUE(res_bool$output$urgent))
  expect_equal(ev_bool$confidence[[1L]], 0)
  expect_equal(res_bool$metadata$decisions$urgent$provider_confidence, 0.95)
})

test_that("System One rejects malformed aliases, scores and unknown criteria", {
  decode <- function(answer, type = "bool") {
    mod <- system_one_module(
      paste0("q -> ok: ", type),
      provider = "ollama",
      .transport = function(...) list(answers = list(ok = answer))
    )
    run(mod, q = "test")
  }
  for (bad in list(
    list(probabilities = 0.9),
    list(probability = c(0.1, 0.2)),
    list(p = NA_real_),
    list(p = "0.5"),
    list(probability = Inf)
  )) {
    expect_error(decode(bad), class = "dsprrr_system_one_response_error")
  }
  expect_error(
    decode(list(score = 1e15), "integer"),
    class = "dsprrr_system_one_response_error"
  )
  expect_error(
    system_one_module("q -> ok: bool", criteria = list(typo = "bad")),
    class = "dsprrr_system_one_config_error"
  )
  expect_true(decode(list(p = 0.5))$ok)
})

test_that("System One copies and restored modules send their current instructions", {
  sent <- list()
  transport <- function(body, url, headers) {
    sent[[length(sent) + 1L]] <<- body
    list(answers = list(ok = list(probability = 0.6)))
  }
  m <- system_one_module(
    signature("q -> ok: bool", instructions = "Initial"),
    provider = "ollama",
    .transport = transport
  )
  m$signature <- with_instructions(m$signature, "Revised")
  file <- withr::local_tempfile()
  registry <- list(mock = transport)
  save_program(m, file, registry = registry)
  restored <- load_program(file, registry = registry)
  for (x in list(m, m$deepcopy(), m$reset_copy(), restored)) {
    expect_s3_class(x, "FnModule")
    expect_true(run(x, q = "hi")$ok)
    expect_identical(tail(sent, 1)[[1]], sent[[1]])
  }
  expect_match(sent[[1]]$state, "^Revised")
  expect_identical(
    program_artifact_id(restored, registry = registry),
    program_artifact_id(m, registry = registry)
  )
})
