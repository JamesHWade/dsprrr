# Tests for default Chat management

# These tests compare Chat objects with identical(). expect_identical() also
# passes for two different Chats, because it compares R6 objects by content.

test_dsp_configure_env <- function(.env = parent.frame()) {
  withr::local_envvar(
    OPENAI_API_KEY = "",
    ANTHROPIC_API_KEY = "",
    GOOGLE_API_KEY = "",
    .local_envir = .env
  )
  withr::local_options(
    dsprrr.default_chat = NULL,
    dsprrr.quiet = TRUE,
    .local_envir = .env
  )
  clear_default_chat()
  withr::defer(clear_default_chat(), envir = .env)
  withr::defer(
    assign("config", NULL, envir = .dsprrr_env),
    envir = .env
  )
}

test_that("get_default_chat returns Chat from options", {
  mock_chat <- new_test_chat()
  old_opt <- options(dsprrr.default_chat = mock_chat)
  on.exit(options(old_opt))

  result <- get_default_chat()
  expect_true(identical(result, mock_chat))
})

test_that("get_default_chat validates options Chat", {
  old_opt <- options(dsprrr.default_chat = "not a Chat")
  on.exit(options(old_opt))

  expect_error(
    get_default_chat(),
    "must be an ellmer Chat R6 object",
    class = "dsprrr_chat_type_error"
  )
})

test_that("get_default_chat rejects a class-tagged list", {
  withr::local_options(
    dsprrr.default_chat = structure(list(), class = "Chat")
  )
  expect_error(
    get_default_chat(),
    class = "dsprrr_chat_type_error"
  )
})

test_that("get_default_chat returns NULL when create=FALSE and no default", {
  old_opt <- options(dsprrr.default_chat = NULL)
  on.exit(options(old_opt))
  clear_default_chat()

  old_env <- Sys.getenv(c(
    "OPENAI_API_KEY",
    "ANTHROPIC_API_KEY",
    "GOOGLE_API_KEY"
  ))
  on.exit(do.call(Sys.setenv, as.list(old_env)), add = TRUE)
  Sys.unsetenv(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY"))

  result <- get_default_chat(create = FALSE)
  expect_null(result)
})

test_that("get_default_chat errors when create=TRUE and no default", {
  old_opt <- options(dsprrr.default_chat = NULL)
  on.exit(options(old_opt))
  clear_default_chat()

  old_env <- Sys.getenv(c(
    "OPENAI_API_KEY",
    "ANTHROPIC_API_KEY",
    "GOOGLE_API_KEY"
  ))
  on.exit(do.call(Sys.setenv, as.list(old_env)), add = TRUE)
  Sys.unsetenv(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY"))

  expect_error(
    get_default_chat(create = TRUE),
    "No default Chat available"
  )
})

test_that("get_default_chat caches auto-detected Chat", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")

  chat1 <- get_default_chat()
  chat2 <- get_default_chat()

  # Should return the same cached object
  expect_true(identical(chat1, chat2))
})

test_that("set_default_chat sets Chat in options", {
  mock_chat <- new_test_chat()

  old <- set_default_chat(mock_chat)
  on.exit(set_default_chat(old))

  result <- getOption("dsprrr.default_chat")
  expect_true(identical(result, mock_chat))
})

test_that("set_default_chat validates Chat object", {
  expect_error(
    set_default_chat("not a Chat"),
    "must be an ellmer Chat R6 object",
    class = "dsprrr_chat_type_error"
  )
})

test_that("set_default_chat returns previous value", {
  mock_chat1 <- new_test_chat(model = "one")
  mock_chat2 <- new_test_chat(model = "two")

  old <- set_default_chat(mock_chat1)
  on.exit(set_default_chat(old))

  prev <- set_default_chat(mock_chat2)
  expect_true(identical(prev, mock_chat1))
})

test_that("set_default_chat overrides any cached value", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")

  # Get an auto-detected chat (will be cached)
  auto_chat <- get_default_chat()
  expect_true(identical(.dsprrr_env$default_chat, auto_chat))

  # Set a new default
  mock_chat <- new_test_chat(model = "mock")
  set_default_chat(mock_chat)

  # Should return the explicitly set chat, and forget the cached one
  expect_true(identical(get_default_chat(), mock_chat))
  expect_null(.dsprrr_env$default_chat)
})

test_that("set_default_chat(NULL) clears default", {
  mock_chat <- new_test_chat()
  old <- set_default_chat(mock_chat)
  on.exit(set_default_chat(old))

  set_default_chat(NULL)

  expect_null(getOption("dsprrr.default_chat"))
})

test_that("clear_default_chat allows re-detection", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")

  chat1 <- get_default_chat()
  clear_default_chat()
  chat2 <- get_default_chat()

  expect_s3_class(chat2, "Chat")
  expect_false(identical(chat1, chat2))
})

test_that("clear_default_chat returns NULL invisibly", {
  result <- clear_default_chat()
  expect_null(result)
})

# -- Auto-detection tests --

test_that("auto_detect_chat picks the provider whose API key is set", {
  providers <- c(
    OPENAI_API_KEY = "OpenAI",
    ANTHROPIC_API_KEY = "Anthropic",
    GOOGLE_API_KEY = "Google/Gemini"
  )
  for (key in names(providers)) {
    test_dsp_configure_env()
    withr::local_envvar(stats::setNames("test-key", key))

    chat <- dsprrr:::auto_detect_chat()

    expect_s3_class(chat, "Chat")
    expect_identical(chat$get_provider()@name, providers[[key]])
  }
})

test_that("auto_detect_chat returns NULL when no API keys", {
  old_env <- Sys.getenv(c(
    "OPENAI_API_KEY",
    "ANTHROPIC_API_KEY",
    "GOOGLE_API_KEY"
  ))
  on.exit(do.call(Sys.setenv, as.list(old_env)))
  Sys.unsetenv(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY"))

  result <- dsprrr:::auto_detect_chat()

  expect_null(result)
})

# -- Auto-detection messaging tests --

test_that("emit_auto_detection_message respects quiet option", {
  old_opt <- options(dsprrr.quiet = TRUE)
  on.exit(options(old_opt))

  mock_chat <- new_test_chat(model = "test-model")

  # Should not emit any message when quiet
  expect_silent(
    dsprrr:::emit_auto_detection_message("OpenAI", mock_chat)
  )
})

test_that("emit_auto_detection_message shows once per session", {
  old_opt <- options(dsprrr.quiet = FALSE)
  on.exit(options(old_opt))
  .dsprrr_env$auto_detect_message_shown <- FALSE

  mock_chat <- new_test_chat(model = "test-model")

  # First call should emit message
  expect_message(
    dsprrr:::emit_auto_detection_message("OpenAI", mock_chat),
    "Using OpenAI"
  )

  # Second call should be silent (already shown)
  expect_silent(
    dsprrr:::emit_auto_detection_message("OpenAI", mock_chat)
  )

  # Reset for other tests
  .dsprrr_env$auto_detect_message_shown <- FALSE
})

test_that("clear_default_chat resets auto_detect_message_shown", {
  .dsprrr_env$auto_detect_message_shown <- TRUE
  clear_default_chat()
  expect_false(isTRUE(.dsprrr_env$auto_detect_message_shown))
})

# -- dsp_configure tests --

test_that("dsp_configure validates provider", {
  expect_error(
    dsp_configure(provider = "invalid"),
    "Unknown provider"
  )
})

test_that("dsp_configure accepts valid providers", {
  test_dsp_configure_env()
  withr::local_envvar(
    OPENAI_API_KEY = "test-key",
    ANTHROPIC_API_KEY = "test-key",
    GOOGLE_API_KEY = "test-key"
  )
  providers <- c(
    openai = "OpenAI",
    anthropic = "Anthropic",
    google = "Google/Gemini"
  )

  for (provider in names(providers)) {
    chat <- dsp_configure(provider = provider)
    expect_s3_class(chat, "Chat")
    expect_identical(chat$get_provider()@name, providers[[provider]])
  }
})

test_that("dsp_configure stores configuration metadata", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")

  dsp_configure(provider = "openai", model = "gpt-4o-mini")

  config <- .dsprrr_env$config
  expect_equal(config$provider, "openai")
  expect_equal(config$model, "gpt-4o-mini")
  expect_s3_class(config$configured_at, "POSIXct")
})

test_that("dsp_configure errors without provider and no API keys", {
  old_env <- Sys.getenv(c(
    "OPENAI_API_KEY",
    "ANTHROPIC_API_KEY",
    "GOOGLE_API_KEY"
  ))
  on.exit(do.call(Sys.setenv, as.list(old_env)))
  Sys.unsetenv(c("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY"))

  old_opt <- options(dsprrr.default_chat = NULL, dsprrr.quiet = TRUE)
  on.exit(options(old_opt), add = TRUE)
  clear_default_chat()

  expect_error(
    dsp_configure(),
    "Could not auto-detect provider"
  )
})

test_that("dsp_configure shows confirmation message", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")
  withr::local_options(dsprrr.quiet = FALSE)

  expect_message(
    dsp_configure(provider = "openai", model = "gpt-4o-mini"),
    "Configured dsprrr with openai (gpt-4o-mini)",
    fixed = TRUE
  )
})

# -- detect_provider_name tests --

test_that("detect_provider_name identifies providers", {
  provider_chat <- function(name) {
    new_test_chat(
      provider = ellmer::Provider(name = name, base_url = "")
    )
  }
  openai_chat <- provider_chat("OpenAI")
  anthropic_chat <- provider_chat("Anthropic")
  google_chat <- provider_chat("Google")
  unknown_chat <- provider_chat("Unknown")

  expect_equal(dsprrr:::detect_provider_name(openai_chat), "OpenAI")
  expect_equal(dsprrr:::detect_provider_name(anthropic_chat), "Anthropic")
  expect_equal(dsprrr:::detect_provider_name(google_chat), "Google")
  expect_equal(dsprrr:::detect_provider_name(unknown_chat), "Unknown")
})

# -- dsprrr_sitrep tests --

test_that("dsprrr_sitrep reports an unconfigured session", {
  test_dsp_configure_env()
  clear_prompt_history()

  result <- expect_invisible(dsprrr_sitrep())

  expect_type(result, "list")
  expect_false(result$has_default_chat)
  expect_identical(result$n_calls, 0L)
})

test_that("dsprrr_sitrep shows configured provider", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")
  dsp_configure(provider = "openai")

  result <- dsprrr_sitrep()

  expect_true(result$has_default_chat)
  expect_equal(result$provider, "OpenAI")
})

test_that("dsprrr_sitrep shows API key status", {
  keys <- c("OPENAI_API_KEY", "ANTHROPIC_API_KEY", "GOOGLE_API_KEY")
  for (key in keys) {
    test_dsp_configure_env()
    withr::local_envvar(stats::setNames("test-key", key))

    result <- dsprrr_sitrep()

    expect_identical(
      result$api_keys,
      as.list(stats::setNames(keys == key, keys))
    )
  }
})

test_that("dsprrr_sitrep reports unknown session usage without guessing", {
  clear_prompt_history()
  on.exit(clear_prompt_history())
  .dsprrr_env <- dsprrr:::.dsprrr_env
  .dsprrr_env$prompt_history <- list(list(
    model = "unknown",
    tokens_in = NA_integer_,
    tokens_out = NA_integer_,
    cost = NA_real_
  ))

  result <- NULL
  output <- capture.output(
    {
      result <- dsprrr_sitrep()
    },
    type = "message"
  )

  expect_true(is.na(result$total_tokens_in))
  expect_true(is.na(result$total_tokens_out))
  expect_true(is.na(result$total_cost))
  expect_true(any(grepl("Tokens: unknown", output, fixed = TRUE)))
  expect_true(any(grepl("Est. cost: unknown", output, fixed = TRUE)))
})

# -- session_cost tests --

test_that("session_cost returns empty summary when no calls made", {
  clear_prompt_history()
  on.exit(clear_prompt_history())

  result <- session_cost()

  expect_s3_class(result, "dsprrr_session_cost")
  expect_equal(result$n_calls, 0L)
  expect_equal(result$tokens_in, 0L)
  expect_equal(result$tokens_out, 0L)
  expect_equal(result$total_tokens, 0L)
  expect_equal(result$cost, 0)
  expect_s3_class(result$by_model, "tbl_df")
  expect_equal(nrow(result$by_model), 0)
})

test_that("session_cost aggregates from prompt history", {
  clear_prompt_history()
  on.exit(clear_prompt_history())

  # Simulate some prompt history entries
  .dsprrr_env <- dsprrr:::.dsprrr_env
  .dsprrr_env$prompt_history <- list(
    list(
      model = "gpt-4o-mini",
      tokens_in = 100L,
      tokens_out = 50L,
      cost = 0.001
    ),
    list(
      model = "gpt-4o-mini",
      tokens_in = 200L,
      tokens_out = 100L,
      cost = 0.002
    ),
    list(
      model = "claude-3-haiku",
      tokens_in = 150L,
      tokens_out = 75L,
      cost = 0.0015
    )
  )

  result <- session_cost()

  expect_equal(result$n_calls, 3)
  expect_equal(result$tokens_in, 450L)
  expect_equal(result$tokens_out, 225L)
  expect_equal(result$total_tokens, 675L)
  expect_equal(result$cost, 0.0045)

  # Check by_model breakdown
  expect_equal(nrow(result$by_model), 2)
  expect_true("gpt-4o-mini" %in% result$by_model$model)
  expect_true("claude-3-haiku" %in% result$by_model$model)
})

test_that("session_cost print method works", {
  clear_prompt_history()
  on.exit(clear_prompt_history())

  # Empty case - capture cli messages
  result <- session_cost()
  output <- capture.output(print(result), type = "message")
  expect_true(any(grepl("No LLM calls recorded", output, fixed = TRUE)))

  # With data
  .dsprrr_env <- dsprrr:::.dsprrr_env
  .dsprrr_env$prompt_history <- list(
    list(model = "gpt-4o", tokens_in = 100L, tokens_out = 50L, cost = 0.01)
  )

  result <- session_cost()
  output <- capture.output(print(result), type = "message")
  expect_true(any(grepl("LLM calls", output, fixed = TRUE)))
  expect_true(any(grepl("Tokens", output, fixed = TRUE)))
})

test_that("ellmer compatibility matches DESCRIPTION", {
  expect_identical(dsprrr:::check_ellmer_version("0.4.1"), FALSE)
  expect_identical(dsprrr:::check_ellmer_version("0.5.0"), TRUE)
  expect_identical(dsprrr:::check_ellmer_version("1.0.0"), TRUE)
  expect_silent(
    expect_identical(dsprrr:::check_ellmer_version("not-a-version"), FALSE)
  )
})

test_that("dsp_configure applies model and temperature to the chat", {
  test_dsp_configure_env()
  withr::local_envvar(OPENAI_API_KEY = "test-key")

  chat <- dsp_configure(
    provider = "openai",
    model = "gpt-4.1-mini",
    temperature = 0.2
  )

  expect_equal(chat$get_model(), "gpt-4.1-mini")
  expect_equal(ellmer_chat_model(chat)@params$temperature, 0.2)
  expect_true(identical(get_default_chat(), chat))
})

test_that("dsp_configure applies arguments when detecting the provider", {
  test_dsp_configure_env()
  withr::local_envvar(ANTHROPIC_API_KEY = "test-key")

  chat <- dsp_configure(model = "claude-haiku-4-5", temperature = 0)

  expect_equal(chat$get_model(), "claude-haiku-4-5")
  expect_equal(ellmer_chat_model(chat)@params$temperature, 0)
  expect_equal(.dsprrr_env$config$provider, "anthropic")
})

test_that("session_cost print handles an unknown cost", {
  x <- structure(
    list(
      n_calls = 2L,
      tokens_in = 10,
      tokens_out = 5,
      total_tokens = 15,
      cost = NA_real_,
      by_model = data.frame(model = "m", n_calls = 2L, cost = NA_real_)
    ),
    class = "dsprrr_session_cost"
  )
  output <- capture.output(print(x), type = "message")
  expect_match(output, "Tokens: 10 in / 5 out", fixed = TRUE, all = FALSE)
  expect_match(output, "Est. cost: unknown", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("NA", output, fixed = TRUE)))
})

test_that("session_cost print says which model's cost is unknown", {
  x <- structure(
    list(
      n_calls = 3L,
      tokens_in = 30L,
      tokens_out = 15L,
      total_tokens = 45L,
      cost = NA_real_,
      by_model = tibble::tibble(
        model = c("priced", "unpriced"),
        n_calls = c(1L, 2L),
        tokens_in = c(10L, 20L),
        tokens_out = c(5L, 10L),
        cost = c(0.05, NA)
      )
    ),
    class = "dsprrr_session_cost"
  )
  output <- capture.output(print(x), type = "message")
  expect_match(
    output,
    "priced: 1 call, 15 tokens, $0.05",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    output,
    "unpriced: 2 calls, 30 tokens, cost unknown",
    fixed = TRUE,
    all = FALSE
  )
  expect_false(any(grepl("$NA", output, fixed = TRUE)))
})
