test_that("prompt_cache_control() validates arguments and normalizes shorthands", {
  ctrl <- prompt_cache_control()
  expect_s3_class(ctrl, "dsprrr_prompt_cache_control")
  expect_true(ctrl$enabled)
  expect_identical(ctrl$prefix, "instructions_and_demos")
  expect_null(ctrl$ttl)
  expect_null(ctrl$cache_key)
  expect_null(ctrl$retention)
  expect_invisible(print(ctrl))

  expect_identical(
    dsprrr:::normalize_prompt_cache_control(TRUE),
    prompt_cache_control(enabled = TRUE)
  )
  expect_identical(
    dsprrr:::normalize_prompt_cache_control(FALSE),
    prompt_cache_control(enabled = FALSE)
  )
  expect_identical(
    dsprrr:::normalize_prompt_cache_control("1h"),
    prompt_cache_control(enabled = TRUE, ttl = "1h")
  )
  expect_identical(
    dsprrr:::normalize_prompt_cache_control("none"),
    prompt_cache_control(enabled = FALSE, ttl = "none")
  )

  expect_error(
    prompt_cache_control(enabled = "yes"),
    class = "dsprrr_prompt_cache_config_error"
  )
  expect_error(
    prompt_cache_control(ttl = "10m"),
    class = "dsprrr_prompt_cache_config_error"
  )
  expect_error(
    prompt_cache_control(cache_key = "  "),
    class = "dsprrr_prompt_cache_config_error"
  )
  expect_error(
    prompt_cache_control(retention = ""),
    class = "dsprrr_prompt_cache_config_error"
  )
  expect_error(
    dsprrr:::normalize_prompt_cache_control(list(bogus = TRUE)),
    class = "dsprrr_prompt_cache_config_error"
  )
})

test_that("default disabled prompt caching preserves legacy single-user-message layout", {
  sig <- signature(
    "question -> answer",
    instructions = "Answer concisely."
  )
  mod <- module(
    sig,
    demos = list(list(
      inputs = list(question = "1+1"),
      output = list(answer = "2")
    ))
  )

  req <- dsprrr:::build_module_request(mod, list(question = "2+2"))
  expect_null(req$system_prompt)
  expect_match(req$payload, "Answer concisely\\.")
  expect_match(req$payload, "Example 1:")
  expect_match(req$payload, "question: 2\\+2")
})

test_that("prompt caching separates static instructions and demos into system_prompt", {
  sig <- signature(
    "question -> answer",
    instructions = "Answer concisely."
  )
  demos <- list(
    list(inputs = list(question = "1+1"), output = list(answer = "2"))
  )

  mod_both <- module(
    sig,
    demos = demos,
    config = list(
      prompt_cache = prompt_cache_control(prefix = "instructions_and_demos")
    )
  )
  req_both <- dsprrr:::build_module_request(mod_both, list(question = "2+2"))
  expect_match(req_both$system_prompt, "Answer concisely\\.")
  expect_match(req_both$system_prompt, "Example 1:")
  expect_false(grepl("2\\+2", req_both$system_prompt))
  expect_identical(req_both$payload, "# Input: question\nquestion: 2+2")

  mod_inst <- module(
    sig,
    demos = demos,
    config = list(prompt_cache = prompt_cache_control(prefix = "instructions"))
  )
  req_inst <- dsprrr:::build_module_request(mod_inst, list(question = "2+2"))
  expect_identical(req_inst$system_prompt, "Answer concisely.")
  expect_match(req_inst$payload, "Example 1:")
  expect_match(req_inst$payload, "question: 2\\+2")
  expect_false(grepl("Answer concisely\\.", req_inst$payload))

  mod_none <- module(
    sig,
    demos = demos,
    config = list(
      prompt_cache = prompt_cache_control(prefix = "none", cache_key = "k1")
    )
  )
  req_none <- dsprrr:::build_module_request(mod_none, list(question = "2+2"))
  expect_null(req_none$system_prompt)
  expect_match(req_none$payload, "Answer concisely\\.")
  expect_match(req_none$payload, "Example 1:")
})

test_that("PredictModule sends separated system_prompt without mutating caller Chat", {
  seen <- new.env(parent = emptyenv())
  seen$system_prompts <- list()
  seen$user_prompts <- list()

  base_chat <- new_test_chat(
    system_prompt = "Caller base persona.",
    chat_structured = function(prompt, ...) {
      seen$user_prompts <- append(seen$user_prompts, list(prompt))
      list(answer = "4")
    }
  )
  override_test_chat_method(base_chat, "clone", function(deep = TRUE) {
    cloned <- new_test_chat(
      system_prompt = base_chat$get_system_prompt(),
      chat_structured = function(prompt, ...) {
        seen$system_prompts <- append(
          seen$system_prompts,
          list(cloned$get_system_prompt())
        )
        seen$user_prompts <- append(seen$user_prompts, list(prompt))
        list(answer = "4")
      }
    )
    cloned
  })

  sig <- signature(
    "question -> answer",
    instructions = "Return only the number."
  )
  mod <- module(
    sig,
    demos = list(list(
      inputs = list(question = "1+1"),
      output = list(answer = "2")
    )),
    config = list(prompt_cache = TRUE)
  )

  res <- run(mod, question = "2+2", .llm = base_chat, .cache = FALSE)
  expect_identical(res, list(answer = "4"))
  expect_identical(base_chat$get_system_prompt(), "Caller base persona.")
  expect_length(seen$system_prompts, 1L)
  expect_match(seen$system_prompts[[1L]], "^Caller base persona\\.")
  expect_match(seen$system_prompts[[1L]], "Return only the number\\.")
  expect_match(seen$system_prompts[[1L]], "Example 1:")
  expect_identical(seen$user_prompts[[1L]], "# Input: question\nquestion: 2+2")
})

test_that("with_prompt_caching() and local_prompt_caching() scope defaults and respect module override", {
  sig <- signature("question -> answer", instructions = "Static rules.")
  mod_default <- module(sig)
  mod_disabled <- module(sig, config = list(prompt_cache = FALSE))

  with_prompt_caching(
    {
      req1 <- dsprrr:::build_module_request(mod_default, list(question = "hi"))
      req2 <- dsprrr:::build_module_request(mod_disabled, list(question = "hi"))
      expect_identical(req1$system_prompt, "Static rules.")
      expect_identical(req1$payload, "# Input: question\nquestion: hi")
      expect_null(req2$system_prompt)
      expect_match(req2$payload, "Static rules\\.")
    },
    control = prompt_cache_control(prefix = "instructions")
  )

  req_after <- dsprrr:::build_module_request(mod_default, list(question = "hi"))
  expect_null(req_after$system_prompt)

  helper <- function() {
    local_prompt_caching(prompt_cache_control(prefix = "instructions"))
    dsprrr:::build_module_request(
      mod_default,
      list(question = "hi")
    )$system_prompt
  }
  expect_identical(helper(), "Static rules.")
  expect_null(
    dsprrr:::build_module_request(
      mod_default,
      list(question = "hi")
    )$system_prompt
  )
})

test_that("ellmer Anthropic and OpenAI Chats receive provider cache headers/args and distinct cache keys", {
  sig <- signature("question -> answer", instructions = "Static system prompt.")
  demos <- list(list(
    inputs = list(question = "1+1"),
    output = list(answer = "2")
  ))
  mod_anth <- module(
    sig,
    demos = demos,
    config = list(prompt_cache = prompt_cache_control(ttl = "1h"))
  )

  anth_chat <- ellmer::chat_anthropic(
    credentials = function() "dummy-key",
    model = "claude-sonnet-5-5",
    cache = "5m"
  )
  req_anth <- dsprrr:::build_module_request(mod_anth, list(question = "2+2"))
  prepared_anth <- dsprrr:::prepare_chat_for_request(anth_chat, req_anth)

  # Original Chat is untouched
  expect_null(anth_chat$get_system_prompt())
  expect_identical(S7::prop(anth_chat$get_provider(), "cache"), "5m")

  # Prepared Chat sets system_prompt and cache TTL, producing Anthropic cache_control
  expect_match(prepared_anth$get_system_prompt(), "Static system prompt\\.")
  expect_match(prepared_anth$get_system_prompt(), "Example 1:")
  expect_identical(S7::prop(prepared_anth$get_provider(), "cache"), "1h")
  anth_body <- ellmer:::chat_body(
    prepared_anth$get_provider(),
    prepared_anth$get_model_object(),
    turns = prepared_anth$get_turns(include_system_prompt = TRUE)
  )
  expect_identical(
    anth_body$system[[1L]]$cache_control,
    list(type = "ephemeral", ttl = "1h")
  )

  # OpenAI receives system prompt + prompt_cache_key + prompt_cache_retention
  mod_oai <- module(
    sig,
    demos = demos,
    config = list(
      prompt_cache = prompt_cache_control(
        cache_key = "triage-v1",
        retention = "24h"
      )
    )
  )
  oai_chat <- ellmer::chat_openai(
    credentials = function() "dummy-key",
    model = "gpt-6-luna"
  )
  req_oai <- dsprrr:::build_module_request(mod_oai, list(question = "2+2"))
  prepared_oai <- dsprrr:::prepare_chat_for_request(oai_chat, req_oai)

  expect_null(oai_chat$get_system_prompt())
  expect_identical(oai_chat$get_model_object()@extra_args, list())
  expect_identical(
    prepared_oai$get_model_object()@extra_args$prompt_cache_key,
    "triage-v1"
  )
  expect_identical(
    prepared_oai$get_model_object()@extra_args$prompt_cache_retention,
    "24h"
  )

  # Response cache fingerprint differentiates prompt_cache settings
  fp_default <- dsprrr:::cache_key(
    dsprrr:::cache_request_fingerprint(
      oai_chat,
      req_oai$full_prompt,
      sig@output_type
    )
  )
  fp_cached <- dsprrr:::cache_key(
    dsprrr:::cache_request_fingerprint(
      prepared_oai,
      req_oai$payload,
      sig@output_type
    )
  )
  expect_false(identical(fp_default, fp_cached))
})

test_that("run_async() applies provider prompt caching without mutating caller Chat", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  seen <- new.env(parent = emptyenv())
  seen$system_prompt <- NULL
  seen$user_prompt <- NULL

  make_async_chat <- function(sys = NULL) {
    chat <- new_test_chat(system_prompt = sys)
    chat$chat_structured_async <- function(prompt, type, ...) {
      seen$system_prompt <- chat$get_system_prompt()
      seen$user_prompt <- prompt
      promises::promise_resolve(list(answer = "42"))
    }
    override_test_chat_method(chat, "clone", function(deep = TRUE) {
      make_async_chat(sys = chat$get_system_prompt())
    })
    chat
  }

  chat <- make_async_chat()
  sig <- signature("question -> answer", instructions = "Async static prefix.")
  mod <- module(sig, config = list(prompt_cache = TRUE))

  out <- NULL
  promises::then(
    run_async(mod, question = "meaning", .llm = chat, .cache = FALSE),
    function(val) {
      out <<- val
    }
  )
  while (!later::loop_empty()) {
    later::run_now()
  }

  expect_identical(out, list(answer = "42"))
  expect_null(chat$get_system_prompt())
  expect_identical(seen$system_prompt, "Async static prefix.")
  expect_identical(seen$user_prompt, "# Input: question\nquestion: meaning")
})

test_that("batch execution reuses separated system_prompt on every item", {
  seen_sys <- character()
  seen_usr <- character()

  make_chat <- function(sys = NULL) {
    ch <- new_test_chat(
      system_prompt = sys,
      chat_structured = function(prompt, ...) {
        seen_sys <<- c(seen_sys, ch$get_system_prompt() %||% "")
        seen_usr <<- c(seen_usr, prompt)
        "ok"
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_chat(sys = ch$get_system_prompt())
    })
    ch
  }

  chat <- make_chat()
  sig <- signature("question -> answer", instructions = "Batch prefix.")
  mod <- module(sig, config = list(prompt_cache = TRUE))

  out <- run(
    mod,
    question = c("q1", "q2"),
    .llm = chat,
    .cache = FALSE,
    .concurrency = concurrency_control(backend = "sequential")
  )
  expect_identical(out, list("ok", "ok"))
  expect_null(chat$get_system_prompt())
  expect_identical(seen_sys, c("Batch prefix.", "Batch prefix."))
  expect_identical(
    seen_usr,
    c("# Input: question\nquestion: q1", "# Input: question\nquestion: q2")
  )
})
