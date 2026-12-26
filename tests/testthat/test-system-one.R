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
