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

test_that("stream(), stream_async(), ReactModule, and mirai batch apply separated system_prompt", {
  sig <- signature(
    "question -> answer",
    instructions = "Shared static instructions."
  )
  demos <- list(list(
    inputs = list(question = "1+1"),
    output = list(answer = "2")
  ))
  mod <- module(
    sig,
    demos = demos,
    config = list(prompt_cache = TRUE)
  )

  set_method <- function(ch, name, fn) {
    if (exists(name, envir = ch, inherits = FALSE)) {
      override_test_chat_method(ch, name, fn)
    } else {
      ch[[name]] <- fn
    }
  }

  # Module$stream() and stream_async()
  seen_stream <- new.env(parent = emptyenv())
  make_stream_chat <- function(sys = NULL) {
    ch <- new_test_chat(system_prompt = sys)
    set_method(ch, "stream", function(prompt, ...) {
      seen_stream$sync_sys <- ch$get_system_prompt()
      seen_stream$sync_usr <- prompt
      list("chunk")
    })
    set_method(ch, "stream_async", function(prompt, ...) {
      seen_stream$async_sys <- ch$get_system_prompt()
      seen_stream$async_usr <- prompt
      list("async-chunk")
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_stream_chat(sys = ch$get_system_prompt())
    })
    ch
  }
  stream_chat <- make_stream_chat(sys = "Base.")
  expect_identical(
    mod$stream(question = "2+2", .llm = stream_chat),
    list("chunk")
  )
  expect_identical(
    stream_async(mod, question = "3+3", .llm = stream_chat),
    list("async-chunk")
  )
  expect_identical(stream_chat$get_system_prompt(), "Base.")
  expect_match(seen_stream$sync_sys, "Base\\.")
  expect_match(seen_stream$sync_sys, "Shared static instructions\\.")
  expect_match(seen_stream$sync_sys, "Example 1:")
  expect_identical(seen_stream$sync_usr, "# Input: question\nquestion: 2+2")
  expect_match(seen_stream$async_sys, "Shared static instructions\\.")
  expect_identical(seen_stream$async_usr, "# Input: question\nquestion: 3+3")

  # ReactModule sync forward()
  seen_react <- new.env(parent = emptyenv())
  make_react_chat <- function(sys = NULL) {
    ch <- new_test_chat(
      system_prompt = sys,
      chat = function(prompt, ...) {
        seen_react$sync_sys <- ch$get_system_prompt()
        seen_react$sync_usr <- prompt
        "thought"
      },
      chat_structured = function(prompt, ...) {
        list(answer = "4")
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_react_chat(sys = ch$get_system_prompt())
    })
    ch
  }
  react_mod <- react(
    sig,
    tools = list(),
    demos = demos,
    config = list(prompt_cache = TRUE)
  )
  react_chat <- make_react_chat()
  react_out <- run(react_mod, question = "2+2", .llm = react_chat)
  expect_identical(react_out, list(answer = "4"))
  expect_null(react_chat$get_system_prompt())
  expect_match(seen_react$sync_sys, "Shared static instructions\\.")
  expect_match(seen_react$sync_sys, "Example 1:")
  expect_identical(seen_react$sync_usr, "# Input: question\nquestion: 2+2")

  # ReactModule async run_async()
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  make_react_async_chat <- function(sys = NULL) {
    ch <- new_test_chat(system_prompt = sys)
    tools_state <- list()
    set_method(ch, "get_tools", function() tools_state)
    set_method(ch, "set_tools", function(tools) {
      tools_state <<- tools
      invisible(ch)
    })
    set_method(ch, "register_tool", function(tool) {
      tools_state <<- c(tools_state, list(tool))
      invisible(ch)
    })
    set_method(ch, "chat_async", function(prompt, ...) {
      seen_react$async_sys <- ch$get_system_prompt()
      seen_react$async_usr <- prompt
      promises::promise_resolve("thought")
    })
    set_method(
      ch,
      "chat_structured_async",
      function(prompt, ...) {
        promises::promise_resolve(list(answer = "4"))
      }
    )
    set_method(ch, "on_request_start", function(cb) {
      function() invisible(NULL)
    })
    set_method(ch, "on_request_end", function(cb) {
      function() invisible(NULL)
    })
    set_method(ch, "on_tool_request", function(cb) {
      function() invisible(NULL)
    })
    set_method(ch, "on_tool_result", function(cb) {
      function() invisible(NULL)
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_react_async_chat(sys = ch$get_system_prompt())
    })
    ch
  }
  react_async_chat <- make_react_async_chat()
  async_out <- NULL
  promises::then(
    run_async(react_mod, question = "2+2", .llm = react_async_chat),
    function(val) {
      async_out <<- val
    }
  )
  while (!later::loop_empty()) {
    later::run_now()
  }
  expect_identical(async_out, list(answer = "4"))
  expect_null(react_async_chat$get_system_prompt())
  expect_match(seen_react$async_sys, "Shared static instructions\\.")
  expect_identical(seen_react$async_usr, "# Input: question\nquestion: 2+2")

  # plan_mirai_batch() and mirai_batch_worker()
  seen_mirai <- new.env(parent = emptyenv())
  make_mirai_chat <- function(sys = NULL) {
    ch <- new_test_chat(
      system_prompt = sys,
      chat_structured = function(prompt, ...) {
        seen_mirai$sys <- ch$get_system_prompt()
        seen_mirai$usr <- prompt
        list(answer = "4")
      }
    )
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_mirai_chat(sys = ch$get_system_prompt())
    })
    ch
  }
  mirai_chat <- make_mirai_chat()
  mirai_runtime <- dsprrr:::normalize_concurrency_runtime(
    concurrency_control(backend = "mirai", max_active = 1L),
    .chat = mirai_chat
  )
  plan <- dsprrr:::plan_mirai_batch(
    module = mod,
    input_sets = list(list(question = "2+2")),
    n = 1L,
    .llm = mirai_chat,
    .concurrency = mirai_runtime
  )
  expect_null(mirai_chat$get_system_prompt())
  expect_match(
    plan$llm_template$get_system_prompt(),
    "Shared static instructions\\."
  )
  expect_match(plan$llm_template$get_system_prompt(), "Example 1:")

  # Direct mirai_batch_worker() call with unprepared chat still applies system_prompt
  unprepared <- new_test_chat()
  override_test_chat_method(
    unprepared,
    "chat_structured",
    function(prompt, ...) {
      list(sys = unprepared$get_system_prompt(), usr = prompt)
    }
  )
  req_direct <- dsprrr:::build_module_request(mod, list(question = "5+5"))
  rec <- dsprrr:::mirai_batch_worker(
    1L,
    list(req_direct),
    sig@output_type,
    unprepared
  )
  expect_true(isTRUE(rec$ok))
  expect_match(rec$response$sys, "Shared static instructions\\.")
  expect_identical(rec$response$usr, "# Input: question\nquestion: 5+5")
})

test_that("save_program() and load_program() preserve config$prompt_cache", {
  sig <- signature(
    "question -> answer",
    instructions = "Answer clearly."
  )
  ctrl <- prompt_cache_control(
    enabled = TRUE,
    prefix = "instructions",
    ttl = "1h",
    cache_key = "support-triage-v1",
    retention = "24h"
  )
  mod <- module(sig, config = list(prompt_cache = ctrl))

  path <- tempfile(fileext = ".rds")
  withr::defer(unlink(path))
  save_program(mod, path)
  restored <- load_program(path)

  expect_s3_class(restored$config$prompt_cache, "dsprrr_prompt_cache_control")
  expect_identical(restored$config$prompt_cache, ctrl)
  expect_identical(
    program_artifact_id(restored),
    program_artifact_id(program_artifact(mod))
  )

  # Explicit FALSE override survives round-trip and keeps shielding from scoped defaults
  opt_out <- module(sig, config = list(prompt_cache = FALSE))
  path_false <- tempfile(fileext = ".rds")
  withr::defer(unlink(path_false))
  save_program(opt_out, path_false)
  restored_false <- load_program(path_false)
  expect_identical(restored_false$config$prompt_cache, FALSE)

  with_prompt_caching(
    {
      req <- dsprrr:::build_module_request(
        restored_false,
        list(question = "hi")
      )
      expect_null(req$system_prompt)
      expect_false(isTRUE(req$prompt_cache$enabled))
    },
    control = prompt_cache_control(ttl = "5m")
  )

  # Malformed prompt_cache_control envelope is rejected on manifest validation
  bad_artifact <- program_artifact(mod)
  bad_artifact$graph$nodes[["$"]]$config$prompt_cache$.dsprrr$payload$ttl <-
    "99h"
  bad_artifact$integrity <- dsprrr:::artifact_integrity(bad_artifact)
  expect_error(
    restore_module_config(bad_artifact),
    class = "dsprrr_artifact_malformed"
  )
})

test_that("prepare_chat_for_request() does not duplicate module prefix when reusing a prepared Chat", {
  sig <- signature(
    "question -> answer",
    instructions = "Module static instructions."
  )
  mod <- module(sig, config = list(prompt_cache = TRUE))
  mod2 <- module(
    signature("question -> answer", instructions = "Second module prefix."),
    config = list(prompt_cache = TRUE)
  )

  seen_sys <- character()
  make_chat <- function(sys = NULL, turns = list()) {
    ch <- new_test_chat(system_prompt = sys, turns = turns)
    override_test_chat_method(ch, "chat_structured", function(prompt, ...) {
      seen_sys <<- c(seen_sys, ch$get_system_prompt())
      ch$turns <- c(
        ch$turns,
        list(
          ellmer::UserTurn(list(ellmer::ContentText(prompt))),
          ellmer::AssistantTurn(list(ellmer::ContentText("ok")))
        )
      )
      list(answer = "ok")
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_chat(sys = ch$get_system_prompt(), turns = ch$turns)
    })
    ch
  }

  base_chat <- make_chat(sys = "Base persona.")
  res1 <- mod$forward(
    list(question = "q1"),
    .llm = base_chat,
    .cache = FALSE
  )
  prepared1 <- res1$chat[[1L]]
  expected_sys <- "Base persona.\n\nModule static instructions."
  expect_identical(prepared1$get_system_prompt(), expected_sys)
  expect_identical(base_chat$get_system_prompt(), "Base persona.")

  # Reusing the returned prepared Chat must keep the exact same composed prefix
  res2 <- mod$forward(
    list(question = "q2"),
    .llm = prepared1,
    .cache = FALSE
  )
  prepared2 <- res2$chat[[1L]]
  expect_identical(prepared2$get_system_prompt(), expected_sys)
  expect_identical(seen_sys, c(expected_sys, expected_sys))

  # Passing the prepared Chat to a different module swaps the module prefix cleanly
  res_other <- mod2$forward(
    list(question = "q_other"),
    .llm = prepared1,
    .cache = FALSE
  )
  expect_identical(
    res_other$chat[[1L]]$get_system_prompt(),
    "Base persona.\n\nSecond module prefix."
  )

  # Reusing the prepared Chat with a module that disables prompt_cache or uses
  # prefix = "none" restores the original base prompt without mutating prepared1
  mod_nocache <- module(
    signature("question -> answer", instructions = "Uncached instructions."),
    config = list(prompt_cache = FALSE)
  )
  mod_none <- module(
    signature("question -> answer", instructions = "No-prefix instructions."),
    config = list(prompt_cache = prompt_cache_control(prefix = "none"))
  )
  res_nocache <- mod_nocache$forward(
    list(question = "q_nc"),
    .llm = prepared1,
    .cache = FALSE
  )
  expect_identical(res_nocache$chat[[1L]]$get_system_prompt(), "Base persona.")
  expect_identical(prepared1$get_system_prompt(), expected_sys)

  res_none <- mod_none$forward(
    list(question = "q_none"),
    .llm = prepared1,
    .cache = FALSE
  )
  expect_identical(res_none$chat[[1L]]$get_system_prompt(), "Base persona.")
  expect_identical(prepared1$get_system_prompt(), expected_sys)

  # Empty base system prompt restores cleanly to NULL
  empty_chat <- make_chat(sys = NULL)
  res_empty_cached <- mod$forward(
    list(question = "q_ec"),
    .llm = empty_chat,
    .cache = FALSE
  )
  res_empty_uncached <- mod_nocache$forward(
    list(question = "q_eu"),
    .llm = res_empty_cached$chat[[1L]],
    .cache = FALSE
  )
  expect_null(res_empty_uncached$chat[[1L]]$get_system_prompt())

  # Manually replacing the system prompt on the prepared Chat is respected as a new base
  prepared2$set_system_prompt("Updated persona.")
  res3 <- mod$forward(
    list(question = "q3"),
    .llm = prepared2,
    .cache = FALSE
  )
  expect_identical(
    res3$chat[[1L]]$get_system_prompt(),
    "Updated persona.\n\nModule static instructions."
  )
})
