test_that("Adapter, ChatAdapter, and JSONAdapter validate properties and print", {
  base <- Adapter()
  expect_true(S7::S7_inherits(base, Adapter))
  expect_true(base@use_native_function_calling)
  expect_true(base@fallback)
  expect_invisible(print(base))

  chat_ad <- ChatAdapter()
  expect_true(S7::S7_inherits(chat_ad, Adapter))
  expect_true(S7::S7_inherits(chat_ad, ChatAdapter))
  expect_null(chat_ad@fallback_adapter)
  expect_invisible(print(chat_ad))

  json_ad <- JSONAdapter(
    use_native_structured_output = FALSE,
    repair_json = TRUE
  )
  expect_true(S7::S7_inherits(json_ad, Adapter))
  expect_true(S7::S7_inherits(json_ad, JSONAdapter))
  expect_false(json_ad@use_native_structured_output)
  expect_true(json_ad@repair_json)
  expect_invisible(print(json_ad))

  expect_error(Adapter(use_native_function_calling = "yes"))
  expect_error(Adapter(fallback = NA))
  expect_error(ChatAdapter(fallback_adapter = "not-an-adapter"))
  expect_error(JSONAdapter(repair_json = 1))
})

test_that("ChatAdapter formats and parses [[ ## field ## ]] markers with types", {
  sig <- signature(
    "text -> sentiment: enum('positive', 'negative', 'neutral'), score: number, urgent: bool, tags: array(string)",
    instructions = "Analyze support text."
  )
  demos <- list(
    list(
      inputs = list(text = "Great job!"),
      output = list(
        sentiment = "positive",
        score = 0.95,
        urgent = FALSE,
        tags = c("praise")
      )
    )
  )

  adapter <- ChatAdapter()
  prompt <- adapter_format(
    adapter,
    sig,
    list(text = "App crashed!"),
    demos = demos
  )
  expect_match(prompt, "Analyze support text\\.")
  expect_match(prompt, "\\[\\[ ## text ## \\]\\]")
  expect_match(prompt, "\\[\\[ ## sentiment ## \\]\\]")
  expect_match(prompt, "\\[\\[ ## completed ## \\]\\]")
  expect_match(prompt, "Great job!")
  expect_match(prompt, "App crashed!")

  raw_reply <- paste(
    "[[ ## sentiment ## ]]",
    "negative",
    "[[ ## score ## ]]",
    "0.87",
    "[[ ## urgent ## ]]",
    "true",
    "[[ ## tags ## ]]",
    '["crash", "mobile"]',
    "[[ ## completed ## ]]",
    sep = "\n"
  )
  parsed <- adapter_parse(adapter, raw_reply, sig@output_type)
  expect_identical(parsed$sentiment, "negative")
  expect_equal(parsed$score, 0.87)
  expect_true(parsed$urgent)
  expect_identical(parsed$tags, c("crash", "mobile"))

  expect_error(
    adapter_parse(adapter, "No markers here at all", sig@output_type),
    class = "dsprrr_adapter_parse_error"
  )
})

test_that("JSONAdapter parses JSON with markdown fences, prose wrappers, and trailing commas", {
  sig <- signature("q -> answer: string, count: int")
  adapter <- JSONAdapter(
    use_native_structured_output = FALSE,
    repair_json = TRUE
  )

  prompt <- adapter_format(adapter, sig, list(q = "How many?"))
  expect_match(prompt, '"answer"')
  expect_match(prompt, '"count"')

  messy <- paste(
    "Sure, here is the result:",
    "```json",
    '{"answer": "three", "count": 3,}',
    "```",
    sep = "\n"
  )
  parsed <- adapter_parse(adapter, messy, sig@output_type)
  expect_identical(parsed, list(answer = "three", count = 3L))

  strict_adapter <- JSONAdapter(repair_json = FALSE)
  expect_error(
    adapter_parse(strict_adapter, messy, sig@output_type),
    class = "dsprrr_adapter_parse_error"
  )
})

test_that("ChatAdapter executes via chat() and falls back to JSONAdapter on parse error", {
  sig <- signature("q -> answer: string")
  mod <- module(sig, config = list(adapter = ChatAdapter()))

  # Success path: ChatAdapter parses markers without invoking chat_structured
  structured_calls <- 0L
  chat_ok <- new_test_chat(
    chat = function(...) "[[ ## answer ## ]]\nParis\n[[ ## completed ## ]]",
    chat_structured = function(...) {
      structured_calls <<- structured_calls + 1L
      list(answer = "wrong")
    }
  )
  res_ok <- run(
    mod,
    q = "Capital of France?",
    .llm = chat_ok,
    .return_format = "structured",
    .cache = FALSE
  )
  expect_identical(res_ok$output, list(answer = "Paris"))
  expect_identical(res_ok$metadata$adapter, "ChatAdapter")
  expect_false(res_ok$metadata$adapter_fallback)
  expect_identical(structured_calls, 0L)

  # Fallback path: unparseable chat() triggers JSONAdapter fallback
  chat_fb <- new_test_chat(
    chat = function(...) "The capital is Paris (no markers).",
    chat_structured = function(...) {
      structured_calls <<- structured_calls + 1L
      list(answer = "Paris")
    }
  )
  res_fb <- run(
    mod,
    q = "Capital of France?",
    .llm = chat_fb,
    .return_format = "structured",
    .cache = FALSE
  )
  expect_identical(res_fb$output, list(answer = "Paris"))
  expect_identical(res_fb$metadata$adapter, "ChatAdapter->JSONAdapter")
  expect_true(res_fb$metadata$adapter_fallback)
  expect_identical(structured_calls, 1L)

  # Fallback disabled: typed parse error propagates
  mod_nofb <- module(
    sig,
    config = list(adapter = ChatAdapter(fallback = FALSE))
  )
  expect_error(
    run(mod_nofb, q = "Capital of France?", .llm = chat_fb, .cache = FALSE),
    class = "dsprrr_adapter_parse_error"
  )
})

test_that("JSONAdapter falls back from failed chat_structured() to chat() JSON repair", {
  sig <- signature("q -> answer: string, n: int")
  mod <- module(sig, config = list(adapter = JSONAdapter()))

  chat_calls <- 0L
  chat <- new_test_chat(
    chat_structured = function(...) stop("Structured output unsupported"),
    chat = function(...) {
      chat_calls <<- chat_calls + 1L
      '```json\n{"answer": "ok", "n": 7,}\n```'
    }
  )

  res <- run(
    mod,
    q = "Test",
    .llm = chat,
    .return_format = "structured",
    .cache = FALSE
  )
  expect_identical(res$output, list(answer = "ok", n = 7L))
  expect_identical(res$metadata$adapter, "JSONAdapter")
  expect_true(res$metadata$adapter_fallback)
  expect_identical(chat_calls, 1L)
})

test_that("with_adapter() and local_adapter() scope adapters and respect module precedence", {
  expect_null(get_adapter())

  sig <- signature("q -> answer: string")
  mod_scoped <- module(sig)
  mod_pinned <- module(
    sig,
    config = list(adapter = JSONAdapter(use_native_structured_output = TRUE))
  )

  chat <- new_test_chat(
    chat = function(...) "[[ ## answer ## ]]\nfrom-chat\n[[ ## completed ## ]]",
    chat_structured = function(...) list(answer = "from-structured")
  )

  with_adapter(ChatAdapter(), {
    expect_true(S7::S7_inherits(get_adapter(), ChatAdapter))
    expect_identical(
      run(mod_scoped, q = "hi", .llm = chat, .cache = FALSE),
      list(answer = "from-chat")
    )
    expect_identical(
      run(mod_pinned, q = "hi", .llm = chat, .cache = FALSE),
      list(answer = "from-structured")
    )
  })
  expect_null(get_adapter())

  f <- function() {
    local_adapter(ChatAdapter())
    S7::S7_inherits(get_adapter(), ChatAdapter)
  }
  expect_true(f())
  expect_null(get_adapter())

  expect_error(
    with_adapter("bad", 1),
    class = "dsprrr_adapter_config_error"
  )
})

test_that("use_native_function_calling = FALSE runs text-based ReAct tool loop", {
  add_tool <- ellmer::tool(
    function(a, b) a + b,
    name = "add",
    description = "Add two numbers.",
    arguments = list(a = ellmer::type_number(), b = ellmer::type_number())
  )

  mod <- react(
    "question -> answer: string",
    tools = list(add_tool),
    max_iterations = 3L,
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  step <- 0L
  registered <- FALSE
  chat <- new_test_chat(
    chat = function(prompt, ...) {
      step <<- step + 1L
      if (step == 1L) {
        'Thought: I should add 3 and 4.\nAction: add\nAction Input: {"a": 3, "b": 4}'
      } else if (step == 2L) {
        expect_match(prompt, "Observation: 7")
        "Thought: I have the sum.\nAction: finish\nAction Input: {}"
      } else {
        "[[ ## answer ## ]]\n7\n[[ ## completed ## ]]"
      }
    }
  )
  chat$register_tool <- function(...) {
    registered <<- TRUE
  }

  res <- run(
    mod,
    question = "What is 3 + 4?",
    .llm = chat,
    .return_format = "structured",
    .cache = FALSE
  )
  expect_false(registered)
  expect_identical(res$output, list(answer = "7"))
  expect_false(res$metadata$native_function_calling)
  expect_identical(res$metadata$iterations, 1L)
  expect_length(res$metadata$trajectory, 2L)
  expect_identical(res$metadata$trajectory[[1L]]$observation, "7")
})

test_that("run_async() supports ChatAdapter with JSONAdapter fallback", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  sig <- signature("q -> answer: string")
  mod <- module(sig, config = list(adapter = ChatAdapter()))

  chat <- new_test_chat()
  chat$chat_async <- function(...) {
    promises::promise_resolve("Unformatted prose reply")
  }
  chat$chat_structured_async <- function(...) {
    promises::promise_resolve(list(answer = "async-fallback"))
  }

  out <- NULL
  promises::then(
    run_async(
      mod,
      q = "hello",
      .llm = chat,
      .return_format = "structured",
      .cache = FALSE
    ),
    function(val) {
      out <<- val
    }
  )
  while (!later::loop_empty()) {
    later::run_now()
  }

  expect_identical(out$output, list(answer = "async-fallback"))
})

test_that("adapters format with effective with_decisions() output schema (sync and async)", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  sig <- signature("text -> urgent: bool")
  mod_chat <- with_decisions(
    module(sig, config = list(adapter = ChatAdapter(fallback = FALSE))),
    urgent = decision_bool(threshold = 0.5, description = "Is this urgent?")
  )
  mod_json <- with_decisions(
    module(
      sig,
      config = list(
        adapter = JSONAdapter(
          use_native_structured_output = FALSE,
          fallback = FALSE
        )
      )
    ),
    urgent = decision_bool(threshold = 0.5, description = "Is this urgent?")
  )

  seen_prompts <- character()
  chat <- new_test_chat(
    chat = function(prompt, ...) {
      seen_prompts <<- c(seen_prompts, prompt)
      if (grepl("\\[\\[ ## urgent ## \\]\\]", prompt)) {
        '[[ ## urgent ## ]]\n{"probability": 0.9}\n[[ ## completed ## ]]'
      } else {
        '{"urgent": {"probability": 0.2}}'
      }
    }
  )
  chat$chat_async <- function(prompt, ...) {
    seen_prompts <<- c(seen_prompts, prompt)
    promises::promise_resolve(
      '[[ ## urgent ## ]]\n{"probability": 0.85}\n[[ ## completed ## ]]'
    )
  }
  chat$chat_structured_async <- function(...) {
    stop("should not fall back to native structured output")
  }

  res_chat <- run(mod_chat, text = "Fire!", .llm = chat, .cache = FALSE)
  expect_true(isTRUE(res_chat$urgent))
  expect_match(seen_prompts[[1L]], '"probability"')

  res_json <- run(mod_json, text = "FYI", .llm = chat, .cache = FALSE)
  expect_false(isTRUE(res_json$urgent))
  expect_match(seen_prompts[[2L]], '"probability"')

  async_out <- NULL
  promises::then(
    run_async(mod_chat, text = "Urgent!", .llm = chat, .cache = FALSE),
    function(val) {
      async_out <<- val
    }
  )
  while (!later::loop_empty()) {
    later::run_now()
  }
  expect_true(isTRUE(async_out$urgent))
  expect_match(seen_prompts[[3L]], '"probability"')
})

test_that("adapters preserve PredictModule templates in both ChatAdapter and JSONAdapter", {
  sig <- signature("text -> summary: string")
  tpl <- "CUSTOM FRAMING: summarize for executives -> {text}"

  mod_chat <- module(
    sig,
    template = tpl,
    config = list(adapter = ChatAdapter(fallback = FALSE))
  )
  mod_json <- module(
    sig,
    template = tpl,
    config = list(
      adapter = JSONAdapter(
        use_native_structured_output = FALSE,
        fallback = FALSE
      )
    )
  )

  seen <- character()
  chat <- new_test_chat(
    chat = function(prompt, ...) {
      seen <<- c(seen, prompt)
      if (grepl("\\[\\[ ## summary ## \\]\\]", prompt)) {
        "[[ ## summary ## ]]\nDone\n[[ ## completed ## ]]"
      } else {
        '{"summary": "Done"}'
      }
    }
  )

  expect_identical(
    run(mod_chat, text = "Q3 revenue rose 12%", .llm = chat, .cache = FALSE),
    list(summary = "Done")
  )
  expect_match(
    seen[[1L]],
    "CUSTOM FRAMING: summarize for executives -> Q3 revenue rose 12%"
  )

  expect_identical(
    run(mod_json, text = "Q3 revenue rose 12%", .llm = chat, .cache = FALSE),
    list(summary = "Done")
  )
  expect_match(
    seen[[2L]],
    "CUSTOM FRAMING: summarize for executives -> Q3 revenue rose 12%"
  )
})

test_that("run_async() with native JSONAdapter honors response caching", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  clear_cache()
  on.exit(clear_cache(), add = TRUE)
  configure_cache(enable_memory = TRUE, enable_disk = FALSE)

  testthat::local_mocked_bindings(
    ellmer_chat_cache_methods_supported = function(chat, async = FALSE) TRUE,
    cache_request_fingerprint = function(
      llm,
      payload,
      output_type,
      rollout_id = NULL
    ) {
      list(payload = payload, rollout_id = rollout_id)
    },
    cache_turn_snapshot = function(llm) list(),
    cache_turn_delta = function(llm, before) list(turns = list()),
    cache_replay_turn_delta = function(llm, turn_delta) TRUE,
    .package = "dsprrr"
  )

  sig <- signature("q -> answer: string")
  mod <- module(sig, config = list(adapter = JSONAdapter()))

  provider_calls <- 0L
  chat <- new_test_chat()
  chat$chat_structured_async <- function(...) {
    provider_calls <<- provider_calls + 1L
    promises::promise_resolve(list(answer = "cached-42"))
  }

  res1 <- NULL
  promises::then(
    run_async(
      mod,
      q = "cache-me",
      .llm = chat,
      .return_format = "structured",
      .cache = TRUE
    ),
    function(val) {
      res1 <<- val
    }
  )
  while (!later::loop_empty()) {
    later::run_now()
  }

  res2 <- NULL
  promises::then(
    run_async(
      mod,
      q = "cache-me",
      .llm = chat,
      .return_format = "structured",
      .cache = TRUE
    ),
    function(val) {
      res2 <<- val
    }
  )
  while (!later::loop_empty()) {
    later::run_now()
  }

  expect_identical(provider_calls, 1L)
  expect_identical(res1$output, list(answer = "cached-42"))
  expect_identical(res2$output, list(answer = "cached-42"))
  expect_identical(res1$metadata$cache, "miss")
  expect_identical(res2$metadata$cache, "hit")
})
