test_that("ellmer adapter preserves runtime Chat settings on a clone", {
  chat <- expect_no_warning(expect_no_deprecation(ellmer::chat_openai(
    credentials = function() "dummy-key",
    model = "compatibility-model"
  )))
  turns <- list(ellmer::UserTurn("prior turn"))
  chat$set_turns(turns)

  original_fingerprint <- expect_no_warning(expect_no_deprecation(
    dsprrr:::cache_provider_fingerprint(chat)
  ))
  configured <- expect_no_warning(expect_no_deprecation(
    dsprrr:::apply_chat_params(
      chat,
      list(temperature = 0.2, custom_flag = TRUE)
    )
  ))
  configured_fingerprint <- expect_no_warning(expect_no_deprecation(
    dsprrr:::cache_provider_fingerprint(configured)
  ))
  model <- dsprrr:::ellmer_chat_model_values(configured, required = TRUE)

  expect_false(identical(configured, chat))
  expect_identical(configured$get_turns(), turns)
  expect_identical(model$name, "compatibility-model")
  expect_identical(model$params$temperature, 0.2)
  expect_identical(model$extra_args, list(custom_flag = TRUE))
  expect_null(chat$get_model_object()@params$temperature)
  expect_identical(original_fingerprint$model, "compatibility-model")
  expect_false(identical(
    original_fingerprint$config,
    configured_fingerprint$config
  ))
  expect_true(dsprrr:::ellmer_chat_cache_supported(chat))
})

local_openrouter_backend <- function(.env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  withr::local_options(
    httr2_mock = function(req) {
      # ellmer may also look up model prices, which is not a completion.
      if (grepl("/chat/completions$", req$url)) {
        calls$n <- calls$n + 1L
      }
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(as.character(jsonlite::toJSON(
          list(
            id = "gen-1",
            object = "chat.completion",
            created = 1L,
            model = "openrouter-model",
            choices = list(list(
              index = 0L,
              finish_reason = "stop",
              message = list(
                role = "assistant",
                content = "{\"answer\":\"ok\"}"
              )
            )),
            usage = list(
              prompt_tokens = 3L,
              completion_tokens = 2L,
              total_tokens = 5L
            )
          ),
          auto_unbox = TRUE
        )))
      )
    },
    .local_envir = .env
  )
  calls
}

openrouter_test_chat <- function(api_args = list(route = "fallback")) {
  ellmer::chat_openrouter(
    credentials = function() "openrouter-dummy-key",
    model = "openrouter-model",
    api_args = api_args
  )
}

test_that("expect_no_deprecation() catches repeated indirect reads", {
  provider <- openrouter_test_chat()$get_provider()
  read_model <- function() lapply("model", S7::prop, object = provider)

  expect_failure(expect_no_deprecation(read_model()))
  expect_failure(expect_no_deprecation(read_model()))
})

test_that("OpenRouter runs avoid deprecated Provider properties (#189)", {
  skip_if_not_installed("httr2")
  local_reset_cache()
  calls <- local_openrouter_backend()
  chat <- openrouter_test_chat()
  mod <- module(
    signature("question -> answer"),
    config = list(temperature = 0.2)
  )

  miss <- expect_no_deprecation(
    run(mod, question = "a", .llm = chat, .cache = TRUE)
  )
  expect_identical(calls$n, 1L)
  hit <- expect_no_deprecation(
    run(mod, question = "a", .llm = chat, .cache = TRUE)
  )
  expect_identical(calls$n, 1L)
  expect_identical(hit, miss)

  # Runtime params and extra args each remain part of cache identity.
  mod$config$params$temperature <- 0.8
  expect_no_deprecation(
    run(mod, question = "a", .llm = chat, .cache = TRUE)
  )
  expect_identical(calls$n, 2L)
  other_args <- openrouter_test_chat(api_args = list(route = "other"))
  expect_no_deprecation(
    run(mod, question = "a", .llm = other_args, .cache = TRUE)
  )
  expect_identical(calls$n, 3L)
})

test_that("OpenRouter batches avoid deprecated Provider properties (#189)", {
  skip_if_not_installed("httr2")
  local_reset_cache()
  calls <- local_openrouter_backend()
  mod <- module(signature("question -> answer"))

  result <- expect_no_deprecation(
    run(
      mod,
      question = c("a", "b"),
      .llm = openrouter_test_chat(),
      .cache = FALSE,
      .return_format = "structured",
      .concurrency = concurrency_control(backend = "ellmer", max_active = 2L)
    )
  )

  expect_identical(calls$n, 2L)
  expect_length(result, 2L)
  # This backend rebuilds each Chat from the caller's provider and model.
  for (row in result) {
    model <- dsprrr:::ellmer_chat_model_values(row$chat, required = TRUE)
    expect_identical(model$name, "openrouter-model")
    expect_identical(model$extra_args, list(route = "fallback"))
    expect_length(row$chat$get_turns(), 2L)
  }
})

test_that("OpenRouter identities avoid deprecated Provider properties (#189)", {
  local_openrouter_backend()
  mod <- module(signature("question -> answer"), chat = openrouter_test_chat())
  path <- withr::local_tempfile()

  expect_no_deprecation(save_program(mod, path))
  artifact <- expect_no_deprecation(program_artifact(mod))
  identity <- expect_no_deprecation(
    dsprrr:::optimizer_checkpoint_effective_runtime_identity(mod)
  )

  artifact_bytes <- serialize(artifact, NULL)
  expect_gt(length(grepRaw("openrouter-model", artifact_bytes)), 0L)
  expect_length(grepRaw("openrouter-dummy-key", artifact_bytes), 0L)
  expect_match(
    paste(unlist(identity), collapse = " "),
    dsprrr:::optimizer_checkpoint_hash("openrouter-model"),
    fixed = TRUE
  )
})

test_that("unsupported ellmer Chat layouts raise a typed compatibility error", {
  chat <- ellmer::chat_openai(
    credentials = function() "dummy-key",
    model = "compatibility-model"
  )
  chat$.__enclos_env__$private$model <- NULL

  error <- tryCatch(
    dsprrr:::apply_chat_params(chat, list(temperature = 0.2)),
    error = identity
  )

  expect_s3_class(error, "dsprrr_ellmer_compatibility_error")
  expect_s3_class(error, "dsprrr_chat_params_error")
  expect_match(
    conditionMessage(error),
    "Chat model binding is not a compatible"
  )
})

test_that("cache compatibility rejects overridden getters before calling them", {
  chat <- ellmer::chat_openai(
    credentials = function() "dummy-key",
    model = "compatibility-model"
  )
  provider_calls <- 0L
  override_test_chat_method(chat, "get_provider", function() {
    provider_calls <<- provider_calls + 1L
    stop("overridden provider getter must not run")
  })

  supported <- dsprrr:::ellmer_chat_cache_supported(chat)

  expect_identical(supported, FALSE)
  expect_identical(provider_calls, 0L)
})

test_that("cache compatibility rejects non-ellmer namespaces before getters", {
  chat <- new_test_chat()
  provider_calls <- 0L
  override_test_chat_method(chat, "get_provider", function() {
    provider_calls <<- provider_calls + 1L
    stop("custom provider getter must not run")
  })

  supported <- dsprrr:::ellmer_chat_cache_supported(chat)

  expect_identical(supported, FALSE)
  expect_identical(provider_calls, 0L)
})

test_that("ellmer JSON content reconstruction stays behind the adapter", {
  content <- dsprrr:::ellmer_content_json(data = list(answer = "ok"))

  expect_s3_class(content, "ellmer::ContentJson")
  expect_identical(content@data, list(answer = "ok"))
})

test_that("missing ellmer content constructors raise a compatibility error", {
  local_mocked_bindings(
    ellmer_internal_constructor = function(name) NULL,
    .package = "dsprrr"
  )

  error <- tryCatch(
    dsprrr:::ellmer_content_json(data = list(answer = "ok")),
    error = identity
  )

  expect_s3_class(error, "dsprrr_ellmer_compatibility_error")
  expect_match(conditionMessage(error), "does not provide the ContentJson")
})
