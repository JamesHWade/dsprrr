# Cache test helpers

#' Reset cache state for tests
#'
#' Helper function to reset cache state between tests. Automatically restores
#' cache configuration when the test completes.
#'
#' @param .env Environment for deferred cleanup (default: parent.frame())
#' @noRd
local_reset_cache <- function(.env = parent.frame()) {
  withr::defer(
    {
      # Restore the memory-only configuration from setup.R
      dsprrr:::configure_cache(enable_disk = FALSE)
      dsprrr:::clear_cache()
      dsprrr::clear_prompt_history()
    },
    envir = .env
  )
  dsprrr:::clear_cache()
  dsprrr::clear_prompt_history()
}

local_cache_openai_backend <- function(
  calls,
  response = list(answer = "ok"),
  .env = parent.frame()
) {
  testthat::local_mocked_bindings(
    req_perform = function(req) {
      calls$n <- calls$n + 1L
      value <- if (is.function(response)) response(calls$n) else response
      body <- list(
        id = paste0("resp_", calls$n),
        object = "response",
        created_at = 1L,
        status = "completed",
        model = "model-a",
        output = list(list(
          id = paste0("msg_", calls$n),
          type = "message",
          status = "completed",
          role = "assistant",
          content = list(list(
            type = "output_text",
            annotations = list(),
            logprobs = list(),
            text = as.character(jsonlite::toJSON(
              value,
              auto_unbox = TRUE,
              null = "null"
            ))
          ))
        )),
        usage = list(
          input_tokens = 8L,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = 2L,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = 10L
        ),
        service_tier = "default",
        metadata = list()
      )
      getFromNamespace("response", "httr2")(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(
          body,
          auto_unbox = TRUE,
          null = "null"
        ))
      )
    },
    .package = "ellmer",
    .env = .env
  )
  invisible(calls)
}

cache_real_chat <- function(initial_turns = list(), system_prompt = NULL) {
  chat <- suppressWarnings(ellmer::chat_openai(
    api_key = "dummy-key",
    model = "model-a",
    system_prompt = system_prompt
  ))
  chat$set_turns(initial_turns)
  chat
}
