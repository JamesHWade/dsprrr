test_that("export_traces renders turn content with tool fallbacks", {
  mod <- module(signature("question -> answer"))

  tool_request <- ellmer::ContentToolRequest(
    id = "tool-1",
    name = "lookup",
    arguments = list(question = "What is R?")
  )
  tool_result <- ellmer::ContentToolResult(
    value = list(answer = "A language"),
    request = tool_request
  )

  mod$state$traces <- list(
    list(
      timestamp = Sys.time(),
      user_turn = ellmer::UserTurn(
        contents = list(ellmer::ContentText("Question"), tool_request)
      ),
      assistant_turn = ellmer::AssistantTurn(
        contents = list(tool_result)
      ),
      turns = list(),
      output = list(answer = "A language"),
      model = "mock-model",
      latency_ms = 100,
      tokens = list(input_tokens = 10L, output_tokens = 5L, total_tokens = 15L),
      cost = 0.001
    )
  )

  traces <- export_traces(mod, include_prompts = TRUE, include_outputs = TRUE)

  expect_true(grepl("Question", traces$prompt[[1]], fixed = TRUE))
  expect_true(grepl(
    "tool result",
    traces$response_text[[1]],
    ignore.case = TRUE
  ))
  expect_true(grepl("lookup", traces$response_text[[1]], fixed = TRUE))
  expect_true(grepl("<p>", traces$prompt_html[[1]], fixed = TRUE))
})

test_that("export_traces omits prompts and responses unless requested", {
  mod <- module(signature("question -> answer"))
  mod$state$traces <- list(
    list(
      timestamp = Sys.time(),
      prompt = "What is the secret?",
      output = list(answer = "hunter2"),
      model = "mock-model",
      latency_ms = 100,
      tokens = list(input_tokens = 10L, output_tokens = 5L, total_tokens = 15L),
      cost = 0.001
    )
  )

  metrics_only <- export_traces(mod)
  expect_false("prompt" %in% names(metrics_only))
  expect_false("response" %in% names(metrics_only))
  expect_identical(metrics_only$total_tokens, 15L)

  with_prompts <- export_traces(mod, include_prompts = TRUE)
  expect_true("prompt" %in% names(with_prompts))
  expect_false("response" %in% names(with_prompts))

  with_outputs <- export_traces(mod, include_outputs = TRUE)
  expect_false("prompt" %in% names(with_outputs))
  expect_true("response" %in% names(with_outputs))
})

test_that("summarize_traces handles traces with missing model names", {
  old_chat <- set_default_chat(NULL)
  clear_default_chat()
  withr::defer({
    clear_default_chat()
    set_default_chat(old_chat)
  })

  shout <- module_fn(
    "text -> out",
    function(text) list(out = toupper(text))
  )
  run(shout, text = "hello")

  summary <- summarize_traces(shout)
  expect_s3_class(summary, "dsprrr_trace_summary")
  expect_identical(summary$n_traces, 1L)
  expect_s3_class(summary$model_usage, "data.frame")
  expect_identical(names(summary$model_usage), c("model", "n_requests"))
  expect_identical(nrow(summary$model_usage), 0L)
})

test_that("trace summaries distinguish missing latency from measured zero", {
  mod <- module(signature("question -> answer"))
  set_latencies <- function(ms) {
    mod$state$traces <- lapply(ms, function(value) {
      list(timestamp = Sys.time(), latency_ms = value, prompt = "test")
    })
    list(summarize_traces(mod), summarize_traces_df(export_traces(mod)))
  }

  for (summary in set_latencies(c(NA_real_, NA_real_))) {
    expect_identical(summary$total_latency_ms, NA_real_)
    expect_identical(summary$avg_latency_ms, NA_real_)
    report <- cli::cli_fmt(print(summary))
    expect_match(report, "row latency: unknown", all = FALSE)
  }
  expect_identical(mod$trace_summary()$total_duration_s, NA_real_)

  for (summary in set_latencies(c(0, 60, NA_real_))) {
    expect_identical(summary$total_latency_ms, NA_real_)
    expect_identical(summary$avg_latency_ms, 30)
  }
  for (summary in set_latencies(c(0, 0))) {
    expect_identical(summary$total_latency_ms, 0)
    expect_identical(summary$avg_latency_ms, 0)
  }
})

# Each stubbed provider call reports 8 input and 2 output tokens.
expect_counted_tokens <- function(mod, n_calls, ..., n_runs = 1L) {
  calls <- new.env()
  calls$n <- 0L
  local_cache_openai_backend(calls)
  for (i in seq_len(n_runs)) {
    suppressMessages(run(mod, question = "q", .llm = cache_real_chat(), ...))
  }
  expect_identical(calls$n, n_calls)

  exported <- export_traces(mod)
  expect_equal(sum(exported$total_tokens), 10 * n_calls)
  for (summary in list(
    mod$trace_summary(),
    summarize_traces(mod),
    summarize_traces_df(exported)
  )) {
    expect_equal(summary$total_tokens, 10 * n_calls)
    expect_equal(summary$total_input_tokens, 8 * n_calls)
    expect_equal(summary$total_output_tokens, 2 * n_calls)
  }
  expect_equal(mod$trace_summary()$total_cached_tokens, 0)
}

qa_module <- function() module(signature("question -> answer"))

qa_ensemble <- function() {
  ensemble(list(qa_module(), qa_module()), reduce_fn = reduce_first())
}

qa_pipeline <- function() {
  qa_module() %>>% module(signature("answer -> final"))
}

never_enough <- function(...) 0.1

qa_knn <- function(module) {
  KNNFewShotModule$new(
    module = module,
    k = 1L,
    vectorizer = function(x) matrix(1, nrow = length(x), ncol = 2L),
    input_text = function(row) "question",
    train_embeddings = matrix(1, nrow = 1L, ncol = 2L),
    trainset_demos = list(list(
      inputs = list(question = "a"),
      output = list(answer = "b")
    ))
  )
}

test_that("trace summaries count every provider call of a module once", {
  local_reset_cache()
  programs <- list(
    predict = list(qa_module(), 1L),
    ensemble = list(qa_ensemble(), 2L),
    best_of_n = list(
      best_of_n(qa_module(), N = 3L, reward_fn = never_enough, threshold = 1),
      3L
    ),
    refine = list(
      refine(qa_module(), N = 3L, reward_fn = never_enough, threshold = 1),
      3L
    ),
    pipeline = list(qa_pipeline(), 2L),
    parallel = list(parallel(a = qa_module(), b = qa_module()), 2L),
    multichain = list(
      multi_chain_comparison("question -> answer", M = 2L),
      3L
    ),
    assertions = list(
      with_assertions(
        qa_module(),
        list(assert_output(function(output) FALSE, "never passes")),
        max_retries = 2L,
        on_failure = "warn"
      ),
      3L
    ),
    knn = list(qa_knn(qa_module()), 1L),
    flex = list(suppressWarnings(flex("question -> answer")), 1L)
  )

  for (name in names(programs)) {
    program <- programs[[name]]
    withCallingHandlers(
      expect_counted_tokens(program[[1L]], program[[2L]], .cache = FALSE),
      warning = function(w) {
        if (name == "assertions") invokeRestart("muffleWarning")
      }
    )
  }
})

test_that("trace summaries count nested modules once", {
  local_reset_cache()
  expect_counted_tokens(
    qa_ensemble() %>>% module(signature("answer -> final")),
    3L,
    .cache = FALSE
  )
  expect_counted_tokens(
    ensemble(
      list(
        qa_pipeline(),
        best_of_n(qa_module(), N = 3L, reward_fn = never_enough, threshold = 1)
      ),
      reduce_fn = reduce_first()
    ),
    5L,
    .cache = FALSE
  )
  expect_counted_tokens(qa_knn(qa_ensemble()), 2L, .cache = FALSE)
})

test_that("runs without a provider call count as zero tokens", {
  local_reset_cache()
  rule <- function() {
    module_fn("question -> answer", function(question) list(answer = "a"))
  }
  finish <- module_fn("answer -> final", function(answer) list(final = answer))

  expect_counted_tokens(rule(), 0L)
  expect_counted_tokens(rule() %>>% finish, 0L)
  expect_counted_tokens(qa_module() %>>% finish, 1L, .cache = FALSE)

  # Only the first run of each program reaches the provider.
  expect_counted_tokens(qa_module(), 1L, n_runs = 2L)
  local_reset_cache()
  expect_counted_tokens(qa_pipeline(), 2L, n_runs = 2L)
})

test_that("trace summaries report unknown token usage as NA", {
  local_reset_cache()
  expect_unknown_tokens <- function(mod) {
    exported <- export_traces(mod)
    expect_true(anyNA(exported$total_tokens))
    for (summary in list(
      summarize_traces(mod),
      summarize_traces_df(exported)
    )) {
      expect_true(is.na(summary$total_tokens))
      expect_true(is.na(summary$total_input_tokens))
      expect_true(is.na(summary$total_output_tokens))
      expect_true(is.na(summary$token_breakdown$ratio))
      report <- cli::cli_fmt(print(summary))
      expect_match(report, "unknown total tokens", all = FALSE)
      expect_match(report, "Input/Output ratio: unknown", all = FALSE)
    }
    capture.output({
      report <- cli::cli_fmt(mod$inspect())
    })
    expect_match(report, "unknown tokens", all = FALSE)
  }

  # The fake Chat records no turns, so usage cannot be known.
  llm <- new_test_chat()
  for (mod in list(qa_module(), qa_ensemble())) {
    run(mod, question = "q", .llm = llm, .cache = FALSE)
    expect_unknown_tokens(mod)
    expect_identical(summarize_traces(mod)$avg_tokens_per_request, NA_real_)
  }

  # One unknown trace makes the total unknown. The average keeps known traces.
  mod <- qa_module()
  run(mod, question = "q", .llm = llm, .cache = FALSE)
  local_cache_openai_backend(list2env(list(n = 0L)))
  run(mod, question = "q", .llm = cache_real_chat(), .cache = FALSE)
  expect_unknown_tokens(mod)
  expect_equal(summarize_traces(mod)$avg_tokens_per_request, 10)
  capture.output({
    report <- cli::cli_fmt(mod$print())
  })
  expect_match(
    report,
    "Total tokens: unknown (in: unknown, out: unknown)",
    fixed = TRUE,
    all = FALSE
  )
})

test_that("a failed ensemble member makes the token total unknown", {
  local_reset_cache()
  local_cache_openai_backend(
    list2env(list(n = 0L)),
    response = function(n) if (n == 1L) stop("offline") else list(answer = "a")
  )
  mod <- qa_ensemble()
  expect_warning(
    run(mod, question = "q", .llm = cache_real_chat(), .cache = FALSE),
    "failed"
  )
  expect_identical(summarize_traces(mod)$total_tokens, NA_real_)
})

test_that("composite traces carry the known cost of their calls", {
  priced <- function() {
    module_fn("question -> answer", function(question) {
      list(
        answer = "a",
        .metadata = list(
          tokens = list(input_tokens = 8L, output_tokens = 2L),
          cost = 0.01,
          provider_calls = 1L
        )
      )
    })
  }
  mod <- ensemble(list(priced(), priced()), reduce_fn = reduce_first())
  run(mod, question = "q")
  expect_equal(summarize_traces(mod)$total_cost, 0.02)
  expect_equal(summarize_traces(mod)$total_tokens, 20)
})
