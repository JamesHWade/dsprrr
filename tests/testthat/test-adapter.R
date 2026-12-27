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

test_that("ChatAdapter reads non-ASCII field markers without a fallback", {
  field <- "r\u00e9sum\u00e9"
  skip_if_not(valid_signature_field_name(field))
  sig <- Signature(
    inputs = list(input("text")),
    output_type = ellmer::TypeObject(
      properties = stats::setNames(
        list(ellmer::type_string(), ellmer::type_integer()),
        c(field, "count")
      )
    )
  )
  adapter <- ChatAdapter(fallback = FALSE)
  marker <- paste0("[[ ## ", field, " ## ]]")
  prompt <- adapter_format(adapter, sig, list(text = "Example"))
  expect_match(prompt, marker, fixed = TRUE)
  response <- paste(
    marker,
    "Caf\u00e9",
    "[[ ## count ## ]]",
    "2",
    "[[ ## completed ## ]]",
    sep = "\n"
  )
  parsed <- adapter_parse(adapter, response, sig@output_type)
  expect_identical(parsed[[field]], "Caf\u00e9")
  expect_identical(parsed$count, 2L)
})

test_that("ChatAdapter uses a single JSON section for an open object", {
  schema <- ellmer::TypeObject(
    description = "Keep all keys.",
    additional_properties = TRUE
  )
  sig <- Signature(inputs = list(input("text")), output_type = schema)
  adapter <- ChatAdapter(fallback = FALSE)
  demo <- list(inputs = list(text = "example"), output = list(key = "value"))
  prompt <- adapter_format(
    adapter,
    sig,
    list(text = "item"),
    demos = list(demo)
  )
  expect_match(prompt, "Keep all keys.", fixed = TRUE)
  expect_match(prompt, '[[ ## answer ## ]]\n{"key":"value"}', fixed = TRUE)
  expect_match(prompt, "starting with `[[ ## answer ## ]]", fixed = TRUE)

  reply <- paste(
    "[[ ## answer ## ]]",
    '{"answer":"nested","meta":{"code":2},"other":null}',
    "[[ ## completed ## ]]",
    sep = "\n"
  )
  expected <- list(answer = "nested", meta = list(code = 2L), other = NULL)
  calls <- 0L
  chat <- new_test_chat(chat = function(...) {
    calls <<- calls + 1L
    reply
  })
  mod <- module(sig, config = list(adapter = adapter))
  expect_identical(
    run(mod, text = "item", .llm = chat, .cache = FALSE),
    expected
  )
  expect_identical(calls, 1L)
  expect_error(
    adapter_parse(adapter, "[[ ## answer ## ]]\n[1,2]", schema),
    class = "dsprrr_adapter_parse_error"
  )
  expect_error(
    adapter_parse(adapter, "[[ ## completed ## ]]", schema),
    class = "dsprrr_adapter_parse_error"
  )
})

test_that("adapters handle empty object demos and ignore hidden fields", {
  schema <- ellmer::type_object(hidden = ellmer::type_ignore())
  schema@additional_properties <- TRUE
  sig <- Signature(inputs = list(input("text")), output_type = schema)
  demo <- list(inputs = list(text = "example"), output = list())
  chat <- ChatAdapter()
  json <- JSONAdapter(use_native_structured_output = FALSE)
  prompt <- adapter_format(chat, sig, list(text = "item"), demos = list(demo))
  expect_match(prompt, "[[ ## answer ## ]]\n{}", fixed = TRUE)
  prompt <- adapter_format(json, sig, list(text = "item"), demos = list(demo))
  expect_match(prompt, "JSON: {}", fixed = TRUE)
  reply <- '[[ ## answer ## ]]\n{"hidden":0,"visible":1}\n[[ ## completed ## ]]'
  expect_identical(adapter_parse(chat, reply, schema), list(visible = 1L))
})

test_that("JSONAdapter preserves permitted extras while coercing declared fields", {
  adapter <- JSONAdapter(use_native_structured_output = FALSE)
  schema <- ellmer::type_object(
    answer = ellmer::type_integer(),
    hidden = ellmer::type_ignore()
  )
  response <- '{"answer":"4","hidden":"skip","confidence":0.9,"meta":{"note":null}}'
  expect_identical(adapter_parse(adapter, response, schema), list(answer = 4L))

  schema@additional_properties <- TRUE
  expect_identical(
    adapter_parse(adapter, response, schema),
    list(answer = 4L, confidence = 0.9, meta = list(note = NULL))
  )
  expect_error(
    adapter_parse(adapter, '{"confidence":0.9}', schema),
    class = "dsprrr_adapter_parse_error"
  )

  open <- ellmer::TypeObject(additional_properties = TRUE)
  expect_identical(names(adapter_parse(adapter, "{}", open)), character())
  expect_identical(
    adapter_parse(adapter, '{"key":"value","other":null}', open),
    list(key = "value", other = NULL)
  )
})

test_that("adapter coercion distinguishes optional nulls from omitted fields", {
  adapter <- JSONAdapter(use_native_structured_output = FALSE)
  schema <- ellmer::type_object(
    answer = ellmer::type_integer(),
    note = ellmer::type_string(required = FALSE),
    details = ellmer::type_object(
      source = ellmer::type_string(required = FALSE),
      .required = FALSE
    )
  )
  response <- '{"answer":"4","note":null,"details":{"source":null}}'
  expected <- list(answer = 4L, note = NULL, details = list(source = NULL))
  expect_identical(adapter_parse(adapter, response, schema), expected)
  expect_identical(
    adapter_parse(adapter, '{"answer":"4"}', schema),
    list(answer = 4L)
  )
  expect_error(
    adapter_parse(adapter, '{"answer":null}', schema),
    class = "dsprrr_adapter_parse_error"
  )
  schema@additional_properties <- TRUE
  expect_identical(adapter_parse(adapter, response, schema), expected)
  expect_identical(
    adapter_parse(
      ChatAdapter(),
      "[[ ## answer ## ]]\n4\n[[ ## details ## ]]\nnull",
      schema
    ),
    list(answer = 4L, details = NULL)
  )

  sig <- Signature(inputs = list(input("q")), output_type = schema)
  demos <- list(list(inputs = list(q = "example"), output = expected))
  for (format in list(adapter, ChatAdapter())) {
    prompt <- adapter_format(format, sig, list(q = "item"), demos = demos)
    expect_match(prompt, '{"source":null}', fixed = TRUE)
  }
})

test_that("ChatAdapter preserves bare nulls only for optional scalar fields", {
  schema <- ellmer::type_object(
    answer = ellmer::type_string(),
    note = ellmer::type_string(required = FALSE),
    count = ellmer::type_integer(required = FALSE),
    score = ellmer::type_number(required = FALSE),
    flag = ellmer::type_boolean(required = FALSE),
    label = ellmer::type_enum(c("a", "b"), required = FALSE)
  )
  expected <- list(
    answer = "null",
    note = NULL,
    count = NULL,
    score = NULL,
    flag = NULL,
    label = NULL
  )
  adapter <- ChatAdapter()
  reply <- paste(
    paste0("[[ ## ", names(expected), " ## ]]\n  null  "),
    collapse = "\n"
  )
  expect_identical(adapter_parse(adapter, reply, schema), expected)
  expect_null(adapter_parse(
    adapter,
    "[[ ## output ## ]]\nnull",
    schema@properties$note
  ))
  expect_error(
    adapter_parse(adapter, "[[ ## output ## ]]\nnull", ellmer::type_integer()),
    class = "dsprrr_adapter_parse_error"
  )
  sig <- Signature(inputs = list(input("q")), output_type = schema)
  mod <- module(sig, config = list(adapter = adapter))
  calls <- 0L
  chat <- new_test_chat(
    chat = function(...) {
      calls <<- calls + 1L
      reply
    },
    chat_structured = function(...) stop("unexpected fallback")
  )
  expect_identical(run(mod, q = "test", .llm = chat, .cache = FALSE), expected)
  expect_identical(calls, 1L)
})

test_that("JSONAdapter keeps output instructions in text and fallback prompts", {
  sig <- Signature(
    inputs = list(input(name = "q", type = "string")),
    output_type = ellmer::type_object(
      length = ellmer::type_number("Report in millimeters."),
      parts = ellmer::type_array(
        ellmer::type_object(code = ellmer::type_string("Use the printed ID.")),
        description = "List parts in order."
      ),
      count = ellmer::type_integer()
    )
  )
  for (native in c(FALSE, TRUE)) {
    adapter <- JSONAdapter(use_native_structured_output = native)
    mod <- module(sig, config = list(adapter = adapter))
    seen <- NULL
    chat <- new_test_chat(
      chat_structured = function(...) stop("Structured output unsupported"),
      chat = function(prompt, ...) {
        seen <<- prompt
        '{"length": 10, "parts": [{"code": "A"}], "count": 1}'
      }
    )

    run(mod, q = "Measure", .llm = chat, .cache = FALSE)
    expect_match(
      seen,
      '"length": <number: Report in millimeters.>',
      fixed = TRUE
    )
    expect_match(seen, "List parts in order.", fixed = TRUE)
    expect_match(seen, '"code": <string: Use the printed ID.>', fixed = TRUE)
    expect_match(seen, '"count": <integer>', fixed = TRUE)
  }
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

  out <- promise_value(run_async(
    mod,
    q = "hello",
    .llm = chat,
    .return_format = "structured",
    .cache = FALSE
  ))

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

  async_out <- promise_value(run_async(
    mod_chat,
    text = "Urgent!",
    .llm = chat,
    .cache = FALSE
  ))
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

  res1 <- promise_value(run_async(
    mod,
    q = "cache-me",
    .llm = chat,
    .return_format = "structured",
    .cache = TRUE
  ))

  res2 <- promise_value(run_async(
    mod,
    q = "cache-me",
    .llm = chat,
    .return_format = "structured",
    .cache = TRUE
  ))

  expect_identical(provider_calls, 1L)
  expect_identical(res1$output, list(answer = "cached-42"))
  expect_identical(res2$output, list(answer = "cached-42"))
  expect_identical(res1$metadata$cache, "miss")
  expect_identical(res2$metadata$cache, "hit")
})

test_that("JSON repair preserves commas inside quoted string values", {
  adapter <- JSONAdapter(
    use_native_structured_output = FALSE,
    repair_json = TRUE
  )
  sig <- signature("q -> answer: string, n: int")

  # Trailing comma outside string is removed while comma before } inside string is kept
  raw <- '{"answer":"keep,}","n":1,}'
  parsed <- adapter_parse(adapter, raw, sig@output_type)
  expect_identical(parsed$answer, "keep,}")
  expect_identical(parsed$n, 1L)

  # Markdown-fenced valid JSON with escaped quotes and comma-brace inside string
  fenced <- paste(
    "```json",
    '{"answer": "say \\",}\\" and [,]", "n": 2}',
    "```",
    sep = "\n"
  )
  parsed_fenced <- adapter_parse(adapter, fenced, sig@output_type)
  expect_identical(parsed_fenced$answer, 'say ",}" and [,]')
  expect_identical(parsed_fenced$n, 2L)
})

test_that("text-based ReAct rejects malformed Action Input JSON without invoking the tool", {
  tool_calls <- 0L
  side_effect_tool <- ellmer::tool(
    function(x = "default") {
      tool_calls <<- tool_calls + 1L
      paste0("ran:", x)
    },
    name = "side_effect",
    description = "Performs a side effect.",
    arguments = list(x = ellmer::type_string("Value", required = FALSE))
  )

  sig <- signature("q -> answer: string")
  mod <- react(
    sig,
    tools = list(side_effect_tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  prompts_seen <- character()
  turn_idx <- 0L
  chat <- new_test_chat()
  override_test_chat_method(chat, "chat", function(prompt, ...) {
    turn_idx <<- turn_idx + 1L
    prompts_seen <<- c(prompts_seen, prompt)
    if (turn_idx == 1L) {
      paste(
        "Thought: Call tool with bad json",
        "Action: side_effect",
        "Action Input: {bad json",
        sep = "\n"
      )
    } else if (turn_idx == 2L) {
      "Thought: Done\nAction: finish\nAction Input: {}"
    } else {
      "[[ ## answer ## ]]\nrecovered\n[[ ## completed ## ]]"
    }
  })

  res <- run(mod, q = "test", .llm = chat, .return_format = "structured")
  expect_identical(tool_calls, 0L)
  expect_identical(res$output, list(answer = "recovered"))
  expect_match(prompts_seen[[2L]], "Error: Invalid Action Input JSON")
  expect_match(
    res$metadata$trajectory[[1L]]$observation,
    "Error: Invalid Action Input JSON"
  )
})

test_that("text-based ReAct preserves continuation history when .history is supplied", {
  sig <- signature("q -> answer: string")
  mod <- react(
    sig,
    tools = list(),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  prior <- conversation_history(list(
    ellmer::UserTurn(list(ellmer::ContentText("prior question"))),
    ellmer::AssistantTurn(list(ellmer::ContentText("prior answer")))
  ))

  turn_idx <- 0L
  make_hist_chat <- function(turns = list()) {
    turns_state <- turns
    ch <- new_test_chat()
    override_test_chat_method(ch, "get_turns", function() turns_state)
    override_test_chat_method(ch, "set_turns", function(t) {
      turns_state <<- t
      invisible(ch)
    })
    override_test_chat_method(ch, "chat", function(prompt, ...) {
      turn_idx <<- turn_idx + 1L
      reply <- if (turn_idx == 1L) {
        "Thought: Ready\nAction: finish\nAction Input: {}"
      } else {
        "[[ ## answer ## ]]\ncontinued\n[[ ## completed ## ]]"
      }
      turns_state <<- c(
        turns_state,
        list(
          ellmer::UserTurn(list(ellmer::ContentText(prompt))),
          ellmer::AssistantTurn(list(ellmer::ContentText(reply)))
        )
      )
      reply
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_hist_chat(turns = turns_state)
    })
    ch
  }

  chat <- make_hist_chat()
  res <- run(
    mod,
    q = "follow-up",
    .llm = chat,
    .history = prior,
    .return_format = "structured"
  )
  expect_identical(res$output, list(answer = "continued"))
  expect_s3_class(
    res$metadata$conversation_history,
    "dsprrr_history"
  )
  expect_gt(
    length(res$metadata$conversation_history$turns),
    length(prior$turns)
  )
})

test_that("run_async() honors use_native_function_calling = FALSE on ReactModule", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  add_tool <- ellmer::tool(
    function(a, b) as.numeric(a) + as.numeric(b),
    name = "add",
    description = "Add two numbers",
    arguments = list(
      a = ellmer::type_number("First number"),
      b = ellmer::type_number("Second number")
    )
  )

  sig <- signature("q -> answer: string")
  mod <- react(
    sig,
    tools = list(add_tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  turn_idx <- 0L
  chat <- new_test_chat()
  chat$register_tool <- function(...) {
    stop("Native tool registration must not be called")
  }
  chat$chat_async <- function(prompt, ...) {
    turn_idx <<- turn_idx + 1L
    reply <- if (turn_idx == 1L) {
      'Thought: Add 2 and 3\nAction: add\nAction Input: {"a": 2, "b": 3}'
    } else if (turn_idx == 2L) {
      "Thought: Result is 5\nAction: finish\nAction Input: {}"
    } else {
      "[[ ## answer ## ]]\n5\n[[ ## completed ## ]]"
    }
    promises::promise_resolve(reply)
  }

  res <- promise_value(run_async(
    mod,
    q = "2+3",
    .llm = chat,
    .return_format = "structured"
  ))

  expect_s3_class(res, "dsprrr_result")
  expect_identical(res$output, list(answer = "5"))
  expect_false(isTRUE(res$metadata$native_function_calling))
  expect_identical(res$metadata$iterations, 1L)
  expect_identical(res$metadata$trajectory[[1L]]$observation, "5")
})

test_that("text-based ReAct attaches multimodal content on initial step and emits async progress events", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  img <- ellmer::ContentImageRemote("https://example.com/chart.png", "auto")
  add_tool <- ellmer::tool(
    function(x) as.character(x),
    name = "echo_tool",
    description = "Echo value",
    arguments = list(x = ellmer::type_string())
  )
  mod <- react(
    signature("image -> answer: string"),
    tools = list(add_tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  # Sync: first chat() turn receives the multimodal ContentImageRemote attachment
  sync_first_args <- NULL
  sync_idx <- 0L
  sync_chat <- new_test_chat()
  override_test_chat_method(sync_chat, "chat", function(...) {
    sync_idx <<- sync_idx + 1L
    if (sync_idx == 1L) {
      sync_first_args <<- list(...)
      "Thought: Saw image\nAction: finish\nAction Input: {}"
    } else {
      "[[ ## answer ## ]]\nchart\n[[ ## completed ## ]]"
    }
  })
  expect_identical(
    run(mod, image = img, .llm = sync_chat),
    list(answer = "chart")
  )
  expect_true(any(vapply(
    sync_first_args,
    inherits,
    logical(1),
    "ellmer::ContentImageRemote"
  )))

  # Async: first chat_async() turn receives multimodal attachment AND emits progress events
  async_first_args <- NULL
  async_idx <- 0L
  async_chat <- new_test_chat()
  async_chat$chat_async <- function(...) {
    async_idx <<- async_idx + 1L
    if (async_idx == 1L) {
      async_first_args <<- list(...)
      'Thought: Use tool\nAction: echo_tool\nAction Input: {"x": "hi"}'
    } else if (async_idx == 2L) {
      "Thought: Done\nAction: finish\nAction Input: {}"
    } else {
      "[[ ## answer ## ]]\nchart-async\n[[ ## completed ## ]]"
    }
  }

  events <- character()
  ctrl <- react_async_control(on_progress = function(ev) {
    events <<- c(events, ev$type)
  })
  out <- promise_value(run_async(
    mod,
    image = img,
    .llm = async_chat,
    .control = ctrl
  ))

  expect_identical(out, list(answer = "chart-async"))
  expect_true(any(vapply(
    async_first_args,
    inherits,
    logical(1),
    "ellmer::ContentImageRemote"
  )))
  expect_true(all(
    c(
      "run_start",
      "provider_request_start",
      "provider_request_end",
      "tool_start",
      "tool_end",
      "finalization_start",
      "complete"
    ) %in%
      events
  ))
})

test_that("ChatAdapter fallback hitting JSONAdapter cache still counts the initial provider call", {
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
  mod <- module(sig, config = list(adapter = ChatAdapter(fallback = TRUE)))

  provider_calls <- character()
  local_lifecycle_listener(lifecycle_listener(
    function(event) {
      provider_calls <<- c(provider_calls, event$component_name)
    },
    components = "provider",
    phases = "end"
  ))
  chat_calls <- 0L
  struct_calls <- 0L
  make_fb_chat <- function() {
    ch <- new_test_chat(
      chat = function(...) {
        chat_calls <<- chat_calls + 1L
        "unstructured reply without markers"
      },
      chat_structured = function(...) {
        struct_calls <<- struct_calls + 1L
        list(answer = "from-fallback")
      }
    )
    ch
  }

  res1 <- mod$forward(list(q = "same"), .llm = make_fb_chat(), .cache = TRUE)
  res2 <- mod$forward(list(q = "same"), .llm = make_fb_chat(), .cache = TRUE)

  expect_identical(chat_calls, 2L)
  expect_identical(struct_calls, 1L)
  expect_identical(provider_calls, c("chat", "chat_structured", "chat"))
  expect_identical(res1$output[[1L]], list(answer = "from-fallback"))
  expect_identical(res2$output[[1L]], list(answer = "from-fallback"))
  # Second call still made a real ChatAdapter text request -> must NOT be marked cache == "hit" (0 provider calls)
  expect_false(identical(res2$metadata[[1L]]$cache, "hit"))
  expect_false(identical(res2$metadata[[1L]]$provider_calls, 0L))
})

test_that("text-based ReAct rejects submit finalization and preserves async trace correlation", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  # 1. Submit finalization is rejected before any provider calls in sync and async
  calls <- 0L
  submit_chat <- new_test_chat(
    chat = function(...) {
      calls <<- calls + 1L
      "should not run"
    }
  )
  submit_chat$chat_async <- function(...) {
    calls <<- calls + 1L
    promises::promise_resolve("should not run")
  }
  submit_mod <- react(
    "q -> answer: string",
    finalization = "submit",
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  expect_error(
    run(submit_mod, q = "hi", .llm = submit_chat),
    class = "dsprrr_react_finalization_error"
  )
  expect_error(
    run_async(submit_mod, q = "hi", .llm = submit_chat),
    class = "dsprrr_react_finalization_error"
  )
  expect_identical(calls, 0L)
  expect_no_error(assert_async_chat_available(submit_chat))

  # 2. Async text-based ReAct preserves .trace_context and program_artifact_id
  mod <- react(
    "q -> answer: string",
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )
  idx <- 0L
  trace_chat <- new_test_chat()
  trace_chat$chat_async <- function(...) {
    idx <<- idx + 1L
    if (idx == 1L) {
      promises::promise_resolve(
        "Thought: ready\nAction: finish\nAction Input: {}"
      )
    } else {
      promises::promise_resolve("[[ ## answer ## ]]\nok\n[[ ## completed ## ]]")
    }
  }
  res <- promise_value(run_async(
    mod,
    q = "trace me",
    .llm = trace_chat,
    .return_format = "structured",
    .trace_context = list(request_id = "req-text-42", experiment = "exp-1")
  ))

  expect_s3_class(res, "dsprrr_result")
  expect_identical(res$metadata$trace_context$request_id, "req-text-42")
  expect_identical(res$metadata$trace_context$experiment, "exp-1")
  expect_true(is.character(res$metadata$program_artifact_id))
  expect_true(nzchar(res$metadata$program_artifact_id))
  expect_length(mod$state$traces, 1L)
  expect_identical(
    mod$state$traces[[1L]]$trace_context$request_id,
    "req-text-42"
  )
  expect_identical(
    mod$state$traces[[1L]]$program_artifact_id,
    res$metadata$program_artifact_id
  )
})

test_that("adapter-configured batches fall back cleanly under auto and reject explicit parallel backends", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  mod <- module(
    signature("q -> answer: string"),
    config = list(adapter = ChatAdapter())
  )
  seen_chat_calls <- 0L
  test_chat <- new_test_chat(
    chat = function(prompt, ...) {
      seen_chat_calls <<- seen_chat_calls + 1L
      "[[ ## answer ## ]]\nfrom-chat-adapter\n[[ ## completed ## ]]"
    },
    chat_structured = function(...) {
      stop("Native chat_structured must not bypass ChatAdapter")
    }
  )

  # Mock normalize_concurrency_runtime to simulate a trusted parallel-capable Chat
  testthat::local_mocked_bindings(
    normalize_concurrency_runtime = function(
      control,
      .llm = NULL,
      .chat = .llm
    ) {
      list(
        requested_backend = control$backend,
        effective_backend = if (identical(control$backend, "auto")) {
          "ellmer"
        } else {
          control$backend
        },
        effective_workers = as.integer(control$max_active),
        fallback_reason = NA_character_,
        max_errors = control$max_errors,
        task_timeout = control$task_timeout,
        total_timeout = control$total_timeout,
        cancel = control$cancel
      )
    },
    .package = "dsprrr"
  )

  # backend = "auto" falls back to sequential and runs every row through ChatAdapter
  auto_out <- run(
    mod,
    q = c("first", "second"),
    .llm = test_chat,
    .concurrency = concurrency_control(backend = "auto", max_active = 2L)
  )
  expect_identical(seen_chat_calls, 2L)
  expect_identical(
    auto_out,
    list(list(answer = "from-chat-adapter"), list(answer = "from-chat-adapter"))
  )

  # Explicit parallel backend ("ellmer" or "mirai") rejects cleanly before provider work
  expect_error(
    run(
      mod,
      q = c("first", "second"),
      .llm = test_chat,
      .concurrency = concurrency_control(backend = "ellmer", max_active = 2L)
    ),
    class = "dsprrr_adapter_batch_unsupported"
  )
  expect_identical(seen_chat_calls, 2L)
})

test_that("async ChatAdapter fallback stores native JSONAdapter misses in cache while counting initial call", {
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
  mod <- module(sig, config = list(adapter = ChatAdapter(fallback = TRUE)))

  provider_calls <- character()
  local_lifecycle_listener(lifecycle_listener(
    function(event) {
      provider_calls <<- c(provider_calls, event$component_name)
    },
    components = "provider",
    phases = "start"
  ))
  chat_calls <- 0L
  struct_calls <- 0L
  make_async_fb_chat <- function() {
    ch <- new_test_chat()
    ch$chat_async <- function(...) {
      chat_calls <<- chat_calls + 1L
      promises::promise_resolve("unstructured reply without markers")
    }
    ch$chat_structured_async <- function(...) {
      struct_calls <<- struct_calls + 1L
      promises::promise_resolve(list(answer = "from-async-fallback"))
    }
    ch
  }

  res1 <- promise_value(run_async(
    mod,
    q = "same-async",
    .llm = make_async_fb_chat(),
    .cache = TRUE,
    .return_format = "structured"
  ))
  res2 <- promise_value(run_async(
    mod,
    q = "same-async",
    .llm = make_async_fb_chat(),
    .cache = TRUE,
    .return_format = "structured"
  ))

  expect_identical(chat_calls, 2L)
  expect_identical(struct_calls, 1L)
  expect_identical(
    provider_calls,
    c("chat_async", "chat_structured_async", "chat_async")
  )
  expect_identical(res1$output, list(answer = "from-async-fallback"))
  expect_identical(res2$output, list(answer = "from-async-fallback"))
  expect_false(identical(res2$metadata$cache, "hit"))
  expect_false(identical(res2$metadata$provider_calls, 0L))
})

test_that("native-tool ReAct routes structured finalization through active adapter and text-tool async preserves local_prompt_history", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  # 1. Native tools + ChatAdapter() routes sync and async finalization via ChatAdapter (never chat_structured)
  mod_native <- react(
    "q -> answer: string",
    config = list(adapter = ChatAdapter(use_native_function_calling = TRUE))
  )

  sync_calls <- 0L
  sync_chat <- new_test_chat(
    chat = function(prompt, ...) {
      sync_calls <<- sync_calls + 1L
      if (sync_calls == 1L) {
        "native tool loop summary"
      } else {
        "[[ ## answer ## ]]\nsync-adapted\n[[ ## completed ## ]]"
      }
    },
    chat_structured = function(...) {
      stop(
        "chat_structured must not be called when ChatAdapter handles finalization"
      )
    }
  )
  expect_identical(
    run(mod_native, q = "hello", .llm = sync_chat),
    list(answer = "sync-adapted")
  )
  expect_identical(sync_calls, 2L)

  # Async native tools + ChatAdapter() works even on a Chat without chat_structured_async
  async_calls <- 0L
  tools_box <- list()
  async_chat <- new_test_chat()
  async_chat$get_tools <- function() tools_box
  async_chat$set_tools <- function(tools) {
    tools_box <<- tools
    invisible(async_chat)
  }
  async_chat$register_tool <- function(tool) {
    tools_box <<- c(tools_box, list(tool))
    invisible(async_chat)
  }
  async_chat$on_request_start <- function(cb) function() invisible(NULL)
  async_chat$on_request_end <- function(cb) function() invisible(NULL)
  async_chat$on_tool_request <- function(cb) function() invisible(NULL)
  async_chat$on_tool_result <- function(cb) function() invisible(NULL)
  async_chat$chat_async <- function(...) {
    async_calls <<- async_calls + 1L
    if (async_calls == 1L) {
      promises::promise_resolve("native async loop summary")
    } else {
      promises::promise_resolve(
        "[[ ## answer ## ]]\nasync-adapted\n[[ ## completed ## ]]"
      )
    }
  }
  async_out <- promise_value(run_async(
    mod_native,
    q = "hello async",
    .llm = async_chat
  ))
  expect_identical(async_out, list(answer = "async-adapted"))
  expect_identical(async_calls, 2L)

  # 2. Async text-tool ReAct captures and restores local_prompt_history() across callbacks
  scoped_history_store <- NULL
  launch_in_scope <- function() {
    local_prompt_history()
    scoped_history_store <<- dsprrr:::dsprrr_context_get("prompt_history_store")
    mod_txt <- react(
      "q -> answer: string",
      config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
    )
    txt_idx <- 0L
    txt_chat <- new_test_chat()
    txt_chat$chat_async <- function(...) {
      txt_idx <<- txt_idx + 1L
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            if (txt_idx == 1L) {
              resolve("Thought: done\nAction: finish\nAction Input: {}")
            } else {
              resolve("[[ ## answer ## ]]\nscoped\n[[ ## completed ## ]]")
            }
          },
          delay = 0.02
        )
      })
    }
    run_async(mod_txt, q = "scoped test", .llm = txt_chat)
  }

  with_prompt_history({
    p_scoped <- launch_in_scope()
    scoped_out <- promise_value(p_scoped)
    expect_identical(scoped_out, list(answer = "scoped"))
    expect_identical(
      dsprrr:::with_dsprrr_context_sync(
        list(prompt_history_store = scoped_history_store),
        nrow(suppressMessages(inspect_history()))
      ),
      1L
    )
    expect_identical(nrow(suppressMessages(inspect_history())), 0L)
  })
})

test_that("run_async validates Chat methods according to active adapter", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  make_chat_async_only <- function(reply) {
    turns <- list()
    env <- new.env(parent = emptyenv())
    env$get_model <- function() "test-model"
    env$get_turns <- function(...) turns
    env$set_turns <- function(x) {
      turns <<- x
      invisible(env)
    }
    env$last_turn <- function(role = "assistant") NULL
    env$chat_async <- function(...) {
      promises::promise_resolve(reply)
    }
    structure(env, class = c("Chat", "R6"))
  }

  # ChatAdapter(fallback = FALSE) only requires chat_async()
  mod_chat <- module(
    signature("q -> answer: string"),
    config = list(adapter = ChatAdapter(fallback = FALSE))
  )
  out_chat <- promise_value(run_async(
    mod_chat,
    q = "hi",
    .llm = make_chat_async_only(
      "[[ ## answer ## ]]\nchat-ok\n[[ ## completed ## ]]"
    ),
    .cache = FALSE
  ))
  expect_identical(out_chat, list(answer = "chat-ok"))

  # JSONAdapter(use_native_structured_output = FALSE) only requires chat_async()
  mod_json_text <- module(
    signature("q -> answer: string"),
    config = list(
      adapter = JSONAdapter(use_native_structured_output = FALSE)
    )
  )
  out_json <- promise_value(run_async(
    mod_json_text,
    q = "hi",
    .llm = make_chat_async_only('{"answer": "json-ok"}'),
    .cache = FALSE
  ))
  expect_identical(out_json, list(answer = "json-ok"))

  # JSONAdapter(use_native_structured_output = TRUE, fallback = TRUE) falls back to chat_async()
  mod_json_fb <- module(
    signature("q -> answer: string"),
    config = list(
      adapter = JSONAdapter(
        use_native_structured_output = TRUE,
        fallback = TRUE
      )
    )
  )
  out_json_fb <- promise_value(run_async(
    mod_json_fb,
    q = "hi",
    .llm = make_chat_async_only('{"answer": "fallback-ok"}'),
    .cache = FALSE
  ))
  expect_identical(out_json_fb, list(answer = "fallback-ok"))

  # JSONAdapter(use_native_structured_output = TRUE, fallback = FALSE) still requires chat_structured_async()
  mod_json_strict <- module(
    signature("q -> answer: string"),
    config = list(
      adapter = JSONAdapter(
        use_native_structured_output = TRUE,
        fallback = FALSE
      )
    )
  )
  expect_error(
    run_async(
      mod_json_strict,
      q = "hi",
      .llm = make_chat_async_only('{"answer": "nope"}'),
      .cache = FALSE
    ),
    class = "dsprrr_async_chat_method_unsupported"
  )
})

test_that("sync native-tool ReAct aggregates every adapter finalization turn", {
  turns <- list()
  chat_calls <- 0L
  struct_calls <- 0L

  make_turn <- function(role, text, input = 0, output = 0, cost = 0, dur = 0) {
    if (identical(role, "user")) {
      return(ellmer::UserTurn(contents = list(ellmer::ContentText(text))))
    }
    ellmer::AssistantTurn(
      contents = list(ellmer::ContentText(text)),
      tokens = c(input, output, 0),
      cost = cost,
      duration = dur
    )
  }

  fake_chat <- structure(new.env(parent = emptyenv()), class = c("Chat", "R6"))
  fake_chat$get_model <- function() "test-model"
  fake_chat$get_turns <- function(...) turns
  fake_chat$set_turns <- function(x) {
    turns <<- x
    invisible(fake_chat)
  }
  fake_chat$get_tools <- function() list()
  fake_chat$set_tools <- function(x) invisible(fake_chat)
  fake_chat$register_tool <- function(x) invisible(fake_chat)
  fake_chat$last_turn <- function(role = "assistant") {
    matching <- Filter(function(t) identical(t@role, role), turns)
    if (length(matching) == 0L) NULL else matching[[length(matching)]]
  }
  fake_chat$chat <- function(..., echo = "none") {
    chat_calls <<- chat_calls + 1L
    if (chat_calls == 1L) {
      turns <<- c(
        turns,
        list(
          make_turn("user", "question"),
          make_turn(
            "assistant",
            "tool loop summary",
            input = 10,
            output = 5,
            cost = 0.01,
            dur = 0.1
          )
        )
      )
      return("tool loop summary")
    }
    # First adapter finalization attempt: malformed markers triggers fallback
    turns <<- c(
      turns,
      list(
        make_turn("user", "finalize markers"),
        make_turn(
          "assistant",
          "unformatted final response",
          input = 20,
          output = 8,
          cost = 0.02,
          dur = 0.2
        )
      )
    )
    "unformatted final response"
  }
  fake_chat$chat_structured <- function(..., type = NULL, echo = "none") {
    struct_calls <<- struct_calls + 1L
    turns <<- c(
      turns,
      list(
        make_turn("user", "finalize json"),
        make_turn(
          "assistant",
          '{"answer":"done"}',
          input = 30,
          output = 12,
          cost = 0.03,
          dur = 0.3
        )
      )
    )
    list(answer = "done")
  }

  mod <- react(
    "q -> answer: string",
    config = list(adapter = ChatAdapter(fallback = TRUE))
  )
  res <- run(
    mod,
    q = "test",
    .llm = fake_chat,
    .return_format = "structured"
  )

  expect_identical(res$output, list(answer = "done"))
  expect_identical(chat_calls, 2L)
  expect_identical(struct_calls, 1L)
  expect_equal(res$metadata$input_tokens, 60)
  expect_equal(res$metadata$output_tokens, 25)
  expect_equal(res$metadata$total_tokens, 85)
  expect_equal(res$metadata$cost, 0.06)
  expect_equal(res$metadata$duration_s, 0.6)
  trace <- mod$state$traces[[1L]]
  expect_equal(trace$tokens$input_tokens, 60)
  expect_equal(trace$tokens$output_tokens, 25)
  expect_equal(trace$cost, 0.06)
  expect_length(trace$all_turns, 3L)
})

test_that("ChatAdapter distinguishes a completed output field from the end marker", {
  sig_single <- signature("q -> completed: boolean")
  resp_with_sentinel <- paste(
    "[[ ## completed ## ]]",
    "true",
    "[[ ## completed ## ]]",
    sep = "\n"
  )
  expect_identical(
    adapter_parse(ChatAdapter(), resp_with_sentinel, sig_single@output_type),
    list(completed = TRUE)
  )

  # Without a second trailing sentinel marker
  resp_no_sentinel <- "[[ ## completed ## ]]\nfalse"
  expect_identical(
    adapter_parse(ChatAdapter(), resp_no_sentinel, sig_single@output_type),
    list(completed = FALSE)
  )

  # Multi-field signature where completed precedes another field + trailing sentinel text
  sig_multi <- signature("q -> completed: boolean, note: string")
  resp_multi <- paste(
    "[[ ## completed ## ]]",
    "true",
    "[[ ## note ## ]]",
    "all set",
    "[[ ## completed ## ]]",
    "extra trailing text",
    sep = "\n"
  )
  expect_identical(
    adapter_parse(ChatAdapter(), resp_multi, sig_multi@output_type),
    list(completed = TRUE, note = "all set")
  )

  # Empty string value for a completed: string field followed by sentinel
  sig_str <- signature("q -> completed: string")
  resp_empty_val <- "[[ ## completed ## ]]\n\n[[ ## completed ## ]]"
  expect_identical(
    adapter_parse(ChatAdapter(), resp_empty_val, sig_str@output_type),
    list(completed = "")
  )

  # Lone empty sentinel still fails as missing required field
  expect_error(
    adapter_parse(
      ChatAdapter(),
      "[[ ## completed ## ]]",
      sig_single@output_type
    ),
    class = "dsprrr_adapter_parse_error"
  )
})

test_that("text-tool ReAct temporarily clears and restores native Chat tools", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  lookup <- ellmer::tool(
    function(q) paste0("found:", q),
    name = "lookup",
    description = "Look up a term",
    arguments = list(q = ellmer::type_string("Query"))
  )

  # 1. Sync text-tool ReAct clears pre-registered native tools during requests and restores on exit
  native_registry <- list(lookup = lookup)
  observed_sync_tool_counts <- integer()
  sync_idx <- 0L
  sync_chat <- structure(new.env(parent = emptyenv()), class = c("Chat", "R6"))
  sync_chat$get_model <- function() "test-model"
  sync_chat$get_turns <- function(...) list()
  sync_chat$set_turns <- function(x) invisible(sync_chat)
  sync_chat$last_turn <- function(role = "assistant") NULL
  sync_chat$get_tools <- function() native_registry
  sync_chat$set_tools <- function(tools) {
    native_registry <<- tools
    invisible(sync_chat)
  }
  sync_chat$chat <- function(..., echo = "none") {
    sync_idx <<- sync_idx + 1L
    observed_sync_tool_counts <<- c(
      observed_sync_tool_counts,
      length(native_registry)
    )
    if (sync_idx == 1L) {
      'Thought: look it up\nAction: lookup\nAction Input: {"q":"r"}'
    } else if (sync_idx == 2L) {
      "Thought: done\nAction: finish\nAction Input: {}"
    } else {
      "[[ ## answer ## ]]\nfound:r\n[[ ## completed ## ]]"
    }
  }

  mod <- react(
    "q -> answer: string",
    tools = list(lookup),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )
  out_sync <- run(mod, q = "r", .llm = sync_chat)
  expect_identical(out_sync, list(answer = "found:r"))
  expect_identical(observed_sync_tool_counts, c(0L, 0L, 0L))
  expect_identical(names(native_registry), "lookup")

  # Also restores native tools if sync execution errors
  sync_chat$chat <- function(..., echo = "none") {
    expect_length(native_registry, 0L)
    stop("provider boom")
  }
  expect_error(run(mod, q = "r", .llm = sync_chat), "provider boom")
  expect_identical(names(native_registry), "lookup")

  # 2. Async text-tool ReAct clears native tools and restores on both success and failure
  async_registry <- list(lookup = lookup)
  observed_async_tool_counts <- integer()
  async_idx <- 0L
  async_chat <- structure(new.env(parent = emptyenv()), class = c("Chat", "R6"))
  async_chat$get_model <- function() "test-model"
  async_chat$get_turns <- function(...) list()
  async_chat$set_turns <- function(x) invisible(async_chat)
  async_chat$last_turn <- function(role = "assistant") NULL
  async_chat$get_tools <- function() async_registry
  async_chat$set_tools <- function(tools) {
    async_registry <<- tools
    invisible(async_chat)
  }
  async_chat$chat_async <- function(...) {
    async_idx <<- async_idx + 1L
    observed_async_tool_counts <<- c(
      observed_async_tool_counts,
      length(async_registry)
    )
    if (async_idx == 1L) {
      promises::promise_resolve(
        'Thought: look it up\nAction: lookup\nAction Input: {"q":"async"}'
      )
    } else if (async_idx == 2L) {
      promises::promise_resolve(
        "Thought: done\nAction: finish\nAction Input: {}"
      )
    } else {
      promises::promise_resolve(
        "[[ ## answer ## ]]\nfound:async\n[[ ## completed ## ]]"
      )
    }
  }

  async_out <- promise_value(run_async(mod, q = "async", .llm = async_chat))
  expect_identical(async_out, list(answer = "found:async"))
  expect_identical(observed_async_tool_counts, c(0L, 0L, 0L))
  expect_identical(names(async_registry), "lookup")
})

test_that("async text-tool ReAct records partial failure traces with trajectory and turns", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  lookup <- ellmer::tool(
    function(q) paste0("obs:", q),
    name = "lookup",
    description = "Look up a term",
    arguments = list(q = ellmer::type_string("Query"))
  )

  # 1. Provider error after a completed text-tool iteration
  with_prompt_history({
    turns <- list()
    call_n <- 0L
    chat <- structure(new.env(parent = emptyenv()), class = c("Chat", "R6"))
    chat$get_model <- function() "test-model"
    chat$get_turns <- function(...) turns
    chat$set_turns <- function(x) {
      turns <<- x
      invisible(chat)
    }
    chat$last_turn <- function(role = "assistant") NULL
    chat$chat_async <- function(...) {
      call_n <<- call_n + 1L
      if (call_n == 1L) {
        turns <<- c(
          turns,
          list(
            ellmer::UserTurn(contents = list(ellmer::ContentText("step 1"))),
            ellmer::AssistantTurn(
              contents = list(ellmer::ContentText(
                'Thought: search\nAction: lookup\nAction Input: {"q":"x"}'
              )),
              tokens = c(12, 6, 0),
              cost = 0.01
            )
          )
        )
        return(promises::promise_resolve(
          'Thought: search\nAction: lookup\nAction Input: {"q":"x"}'
        ))
      }
      promises::promise_reject(simpleError("step 2 provider failed"))
    }

    mod <- react(
      "q -> answer: string",
      tools = list(lookup),
      config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
    )
    caught <- settle_promise(run_async(
      mod,
      q = "x",
      .llm = chat,
      .trace_context = list(run_id = "fail-1")
    ))$error
    expect_s3_class(caught, "error")
    expect_length(mod$state$traces, 1L)
    tr <- mod$state$traces[[1L]]
    expect_length(tr$trajectory, 1L)
    expect_identical(tr$trajectory[[1L]]$observation, "obs:x")
    expect_length(tr$turns, 2L)
    expect_equal(tr$tokens$input_tokens, 12)
    expect_identical(tr$metadata$error_stage, "provider")
    expect_identical(tr$trace_context$run_id, "fail-1")
    expect_identical(nrow(suppressMessages(inspect_history())), 1L)
  })

  # 2. Iteration limit failure records error_stage = "tool_loop" and partial trajectory
  with_prompt_history({
    turns_lim <- list()
    chat_lim <- structure(new.env(parent = emptyenv()), class = c("Chat", "R6"))
    chat_lim$get_model <- function() "test-model"
    chat_lim$get_turns <- function(...) turns_lim
    chat_lim$set_turns <- function(x) {
      turns_lim <<- x
      invisible(chat_lim)
    }
    chat_lim$last_turn <- function(role = "assistant") NULL
    chat_lim$chat_async <- function(...) {
      turns_lim <<- c(
        turns_lim,
        list(
          ellmer::UserTurn(contents = list(ellmer::ContentText("loop"))),
          ellmer::AssistantTurn(
            contents = list(ellmer::ContentText(
              'Thought: keep going\nAction: lookup\nAction Input: {"q":"y"}'
            )),
            tokens = c(5, 3, 0)
          )
        )
      )
      promises::promise_resolve(
        'Thought: keep going\nAction: lookup\nAction Input: {"q":"y"}'
      )
    }

    mod_lim <- react(
      "q -> answer: string",
      tools = list(lookup),
      max_iterations = 1L,
      config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
    )
    caught_lim <- settle_promise(run_async(
      mod_lim,
      q = "y",
      .llm = chat_lim
    ))$error
    expect_s3_class(caught_lim, "dsprrr_react_iteration_limit")
    expect_length(mod_lim$state$traces, 1L)
    expect_identical(
      mod_lim$state$traces[[1L]]$metadata$error_stage,
      "tool_loop"
    )
    expect_length(mod_lim$state$traces[[1L]]$trajectory, 1L)
    expect_length(mod_lim$state$traces[[1L]]$turns, 4L)
  })

  # 3. Cancellation inside tool_end callback still preserves the completed tool observation
  with_prompt_history({
    chat_cancel <- structure(
      new.env(parent = emptyenv()),
      class = c("Chat", "R6")
    )
    chat_cancel$get_model <- function() "test-model"
    chat_cancel$get_turns <- function(...) list()
    chat_cancel$set_turns <- function(x) invisible(chat_cancel)
    chat_cancel$last_turn <- function(role = "assistant") NULL
    chat_cancel$chat_async <- function(...) {
      promises::promise_resolve(
        'Thought: search\nAction: lookup\nAction Input: {"q":"z"}'
      )
    }

    mod_cancel <- react(
      "q -> answer: string",
      tools = list(lookup),
      config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
    )
    ctrl <- NULL
    ctrl <- react_async_control(on_progress = function(ev) {
      if (identical(ev$type, "tool_end")) {
        ctrl$cancel("stop after tool")
      }
    })
    caught_cancel <- settle_promise(run_async(
      mod_cancel,
      q = "z",
      .llm = chat_cancel,
      .control = ctrl
    ))$error
    expect_s3_class(caught_cancel, "dsprrr_react_async_cancelled")
    expect_length(mod_cancel$state$traces, 1L)
    tr_cancel <- mod_cancel$state$traces[[1L]]
    expect_identical(tr_cancel$metadata$error_stage, "cancelled")
    expect_length(tr_cancel$trajectory, 1L)
    expect_identical(tr_cancel$trajectory[[1L]]$action, "lookup")
    expect_identical(tr_cancel$trajectory[[1L]]$observation, "obs:z")
  })
})

test_that("adapter_batch_runtime rejects finite timeouts before falling back to sequential", {
  mod <- module(
    signature("q -> answer: string"),
    config = list(adapter = ChatAdapter())
  )
  fake_mirai_runtime <- list(
    requested_backend = "auto",
    effective_backend = "mirai",
    effective_workers = 2L,
    task_timeout = 5,
    total_timeout = Inf
  )
  expect_error(
    dsprrr:::adapter_batch_runtime(mod, fake_mirai_runtime),
    class = "dsprrr_adapter_batch_unsupported"
  )
  fake_total_timeout <- utils::modifyList(
    fake_mirai_runtime,
    list(task_timeout = Inf, total_timeout = 10)
  )
  expect_error(
    dsprrr:::adapter_batch_runtime(mod, fake_total_timeout),
    class = "dsprrr_concurrency_unsupported_error"
  )
})

test_that("adapter configuration checks dispatch before provider work", {
  bad <- ChatAdapter(fallback_adapter = Adapter())
  sig <- signature("q -> answer")
  expect_error(
    module(sig, config = list(adapter = bad)),
    class = "dsprrr_adapter_config_error"
  )
  expect_error(with_adapter(bad, 1), class = "dsprrr_adapter_config_error")
  expect_error(local_adapter(Adapter()), class = "dsprrr_adapter_config_error")
  custom <- S7::new_class("ExampleAdapter", parent = Adapter)
  S7::method(adapter_format, custom) <- function(
    adapter,
    signature,
    inputs,
    demos = list(),
    ...
  ) {
    inputs$q
  }
  mod <- module(sig)
  expect_error(
    mod$apply_optimization_params(list(adapter = custom())),
    class = "dsprrr_adapter_config_error"
  )
  S7::method(adapter_parse, custom) <- function(
    adapter,
    response,
    output_type,
    ...
  ) {
    list(answer = response)
  }
  mod$apply_optimization_params(list(adapter = custom()))
  ch <- new_test_chat(chat = function(prompt, ...) as.character(prompt))
  expect_identical(
    run(mod, q = "yes", .llm = ch, .cache = FALSE),
    list(answer = "yes")
  )
  mod$apply_optimization_params(list(adapter = NULL))
  expect_null(resolve_module_adapter(mod))
})

test_that("cached instructions work with zero-input adapter requests", {
  instructions <- "Generate a constant"
  sig <- signature(" -> answer", instructions = instructions)
  make_chat <- function() {
    check_prompt <- function(prompt) {
      expect_identical(ch$get_system_prompt(), instructions)
      expect_false(grepl(instructions, prompt, fixed = TRUE))
    }
    ch <- new_test_chat(
      clone = function(deep = TRUE) make_chat(),
      chat = function(prompt, ...) {
        check_prompt(prompt)
        if (grepl("## answer ##", prompt, fixed = TRUE)) {
          "[[ ## answer ## ]]\nok\n[[ ## completed ## ]]"
        } else {
          '{"answer":"ok"}'
        }
      },
      chat_structured = function(prompt, ...) {
        check_prompt(prompt)
        list(answer = "ok")
      }
    )
    ch$chat_async <- function(...) promises::promise_resolve(ch$chat(...))
    ch$chat_structured_async <- function(...) {
      promises::promise_resolve(ch$chat_structured(...))
    }
    ch
  }
  for (adapter in list(
    ChatAdapter(fallback = FALSE),
    JSONAdapter(fallback = FALSE),
    JSONAdapter(use_native_structured_output = FALSE)
  )) {
    m <- module(sig, config = list(adapter = adapter, prompt_cache = TRUE))
    expect_identical(
      run(m, .llm = make_chat(), .cache = FALSE),
      list(answer = "ok")
    )
    async <- run_async(m, .llm = make_chat(), .cache = FALSE)
    expect_identical(promise_value(async), list(answer = "ok"))
    expect_identical(m$signature, sig)
  }
})

test_that("Predict renders once and retains each attempt through fallback", {
  original <- build_prompt_parts
  renders <- 0L
  local_mocked_bindings(build_prompt_parts = function(module, inputs) {
    renders <<- renders + 1L
    original(module, inputs)
  })
  local_prompt_history()
  make_chat <- function() {
    record <- function(prompt, ...) {
      seen <<- c(seen, paste(ch$get_system_prompt(), prompt, sep = "\n\n"))
      if (path == "retry") {
        "missing markers"
      } else {
        "[[ ## answer ## ]]\nok\n[[ ## completed ## ]]"
      }
    }
    native <- function(prompt, ...) {
      record(prompt)
      list(answer = "ok")
    }
    ch <- new_test_chat(
      chat = record,
      chat_structured = native,
      clone = function(deep = TRUE) make_chat()
    )
    ch$chat_async <- function(...) promises::promise_resolve(record(...))
    ch$chat_structured_async <- function(...) {
      promises::promise_resolve(native(...))
    }
    ch
  }
  for (path in c("success", "disabled", "retry")) {
    m <- module(
      signature("q -> answer", instructions = "PREFIX"),
      template = "query {q}",
      demos = list(list(
        inputs = list(q = "example"),
        output = list(answer = "demo")
      )),
      config = list(
        adapter = ChatAdapter(fallback = path != "disabled"),
        prompt_cache = prompt_cache_control(prefix = "instructions_and_demos")
      )
    )
    for (mode in c("sync", "async", "dataset")) {
      seen <- character()
      renders <- 0L
      ch <- make_chat()
      if (mode == "sync") {
        run(m, q = "hi", .llm = ch, .cache = FALSE)
      } else if (mode == "async") {
        promise_value(run_async(m, q = "hi", .llm = ch, .cache = FALSE))
      } else {
        run_dataset(m, data.frame(q = "hi"), .llm = ch, .cache = FALSE)
      }
      expect_identical(renders, 1L)
      expect_length(seen, if (path == "retry") 2L else 1L)
      expect_match(seen, "query hi")
      expect_match(seen, "^PREFIX")
      expect_match(seen, "Example 1:")
      tr <- tail(m$state$traces, 1)[[1]]
      expect_identical(tr$prompt, tail(seen, 1))
      expect_identical(get_last_prompt()$prompt, tr$prompt)
      expect_identical(
        tr$metadata$adapter_prompts %||% tr$adapter_prompts,
        seen
      )
    }
  }
})

test_that("JSON retry counts native errors even without a recorded turn", {
  ch <- new_test_chat(
    chat_structured = function(...) stop("unavailable"),
    chat = function(...) '{"answer":"ok"}'
  )
  m <- module(signature("q -> answer"), config = list(adapter = JSONAdapter()))
  res <- run(
    m,
    q = "hi",
    .llm = ch,
    .cache = FALSE,
    .return_format = "structured"
  )
  expect_identical(res$metadata$provider_calls, 2L)
  expect_identical(
    m$state$traces[[1]]$prompt,
    res$metadata$adapter_prompts[[2]]
  )
})

test_that("adapter examples match typed fine-tuning answers", {
  schema <- ellmer::type_object(
    tags = ellmer::type_array(items = ellmer::type_string()),
    nested = ellmer::type_object(
      ids = ellmer::type_array(items = ellmer::type_integer())
    ),
    note = ellmer::type_string(required = FALSE)
  )
  s <- signature(inputs = list(input("q")), output_type = schema)
  for (a in list(
    ChatAdapter(),
    JSONAdapter(use_native_structured_output = FALSE)
  )) {
    m <- module(s, config = list(adapter = a))
    for (tags in list("green", character())) {
      value <- list(tags = tags, nested = list(ids = 1L), note = NULL)
      demo <- list(inputs = list(q = "a"), output = value)
      prompt <- adapter_format(a, s, list(q = "b"), list(demo))
      record <- finetune_format_chat_record(m, demo$inputs, value)
      answer <- tail(record$messages, 1)[[1]]$content
      expect_match(prompt, answer, fixed = TRUE)
      parsed <- adapter_parse(a, answer, schema)
      expect_identical(parsed$nested$ids, 1L)
      expect_length(parsed$tags, length(tags))
      expect_named(parsed, names(value))
      expect_null(parsed$note)
    }
  }
})

test_that("nested adapter diagnostics identify the field without RLM jargon", {
  schema <- ellmer::type_object(
    wrap = ellmer::type_object(ok = ellmer::type_boolean())
  )
  err <- tryCatch(
    adapter_parse(JSONAdapter(), '{"wrap":{"ok":"maybe"}}', schema),
    error = identity
  )
  expect_s3_class(err, "dsprrr_adapter_parse_error")
  expect_match(conditionMessage(err), "wrap$ok", fixed = TRUE)
  expect_false(grepl("RLM", conditionMessage(err)))
})
