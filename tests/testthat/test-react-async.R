react_async_test_function_call <- function(name, arguments, id) {
  if (!is.character(arguments) || length(arguments) != 1L) {
    arguments <- as.character(jsonlite::toJSON(
      arguments,
      auto_unbox = TRUE,
      null = "null"
    ))
  }
  list(
    id = paste0("fc_", id),
    type = "function_call",
    status = "completed",
    call_id = paste0("call_", id),
    name = name,
    arguments = arguments
  )
}

react_async_test_message <- function(text) {
  list(
    id = "msg_1",
    type = "message",
    status = "completed",
    role = "assistant",
    content = list(list(
      type = "output_text",
      annotations = list(),
      logprobs = list(),
      text = text
    ))
  )
}

local_react_async_backend <- function(responses, state, control = NULL) {
  state$count <- 0L
  state$bodies <- list()
  withr::local_options(
    httr2_mock = function(req) {
      state$count <- state$count + 1L
      state$bodies[[state$count]] <- req$body$data
      if (!is.null(control) && identical(state$cancel_on_transport, TRUE)) {
        control$cancel("cancelled while provider request was pending")
      }
      body <- list(
        id = paste0("resp_", state$count),
        object = "response",
        created_at = 1L,
        status = "completed",
        model = "react-async-model",
        output = responses[[state$count]],
        usage = list(
          input_tokens = 5L,
          input_tokens_details = list(cached_tokens = 0L),
          output_tokens = 2L,
          output_tokens_details = list(reasoning_tokens = 0L),
          total_tokens = 7L
        ),
        service_tier = "default",
        metadata = list()
      )
      httr2::response(
        headers = list(`content-type` = "application/json"),
        body = charToRaw(jsonlite::toJSON(
          body,
          auto_unbox = TRUE,
          null = "null"
        ))
      )
    },
    .local_envir = parent.frame()
  )
  invisible(state)
}

react_async_test_chat <- function() {
  suppressWarnings(ellmer::chat_openai(
    api_key = "mock-react-async-key",
    base_url = "http://127.0.0.1:9/v1",
    model = "react-async-model"
  ))
}

react_async_test_run <- function(
  module,
  inputs,
  chat,
  return_format = "structured",
  control = NULL
) {
  args <- c(
    list(module),
    inputs,
    list(.llm = chat, .return_format = return_format, .control = control)
  )
  do.call(run_async, args)
}

test_that("ReAct async uses normalized media and awaits structured followup", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_message("I reviewed the image.")),
      list(react_async_test_message('{"description":"an image"}'))
    ),
    state
  )
  chat <- react_async_test_chat()
  image <- ellmer::ContentImageRemote("https://example.com/image.png")
  module <- react(
    signature(
      inputs = list(input("image")),
      output_type = ellmer::type_object(
        description = ellmer::type_string()
      )
    )
  )

  promise <- react_async_test_run(
    module,
    list(image = image),
    chat
  )
  outcome <- settle_promise(promise)

  expect_null(outcome$error)
  expect_s3_class(outcome$value, "dsprrr_result")
  expect_identical(outcome$value$output, list(description = "an image"))
  expect_identical(outcome$value$metadata$backend, "async")
  expect_identical(outcome$value$metadata$cache, "bypass")
  expect_identical(outcome$value$metadata$finalization, "structured-followup")
  expect_identical(outcome$value$metadata$termination_reason, "structured")
  expect_identical(state$count, 2L)
  expect_identical(
    tail(.dsprrr_env$prompt_history, 1L)[[1L]]$source,
    "ReactModule"
  )
  first_input <- state$bodies[[1L]]$input
  expect_length(first_input, 2L)
  expect_identical(first_input[[1L]]$content[[1L]]$type, "input_text")
  expect_identical(first_input[[2L]]$content[[1L]]$type, "input_image")
  expect_identical(
    first_input[[2L]]$content[[1L]]$image_url,
    "https://example.com/image.png"
  )
  expect_false(any(vapply(
    first_input,
    function(item) {
      any(vapply(
        item$content,
        function(content) identical(content$text, "echo"),
        logical(1)
      ))
    },
    logical(1)
  )))
  expect_no_error(assert_async_chat_available(chat))
})

test_that("ReAct async lifecycle events keep invocation contexts", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  outer_context <- list(scope = "outer")
  previous <- dsprrr:::trace_context_enter(outer_context)
  on.exit(dsprrr:::trace_context_restore(previous), add = TRUE)

  events <- list()
  listener <- lifecycle_listener(
    function(event) {
      events[[length(events) + 1L]] <<- event
    },
    components = "module"
  )

  backend_state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_message("I have an answer.")),
      list(react_async_test_message('{"answer":"done"}'))
    ),
    backend_state
  )
  chat <- react_async_test_chat()
  success_context <- list(scope = "react")
  failure_context <- list(scope = "react-failure")
  failure_chat <- react_async_test_chat()
  override_test_chat_method(
    failure_chat,
    "chat_async",
    function(...) {
      stop("mock ReAct launch failure", call. = FALSE)
    }
  )
  agent <- react("question -> answer")

  with_lifecycle_listener(listener, {
    promise <- run_async(
      agent,
      question = "Answer this",
      .llm = chat,
      .return_format = "structured",
      .trace_context = success_context
    )
    expect_identical(dsprrr:::current_trace_context(), outer_context)
    success_outcome <- settle_promise(promise)

    failure <- run_async(
      agent,
      question = "fail",
      .llm = failure_chat,
      .trace_context = failure_context
    )
    failure_outcome <- settle_promise(failure)
    expect_s3_class(failure_outcome$error, "error")
  })

  expect_null(success_outcome$error)
  expect_identical(
    vapply(events, `[[`, character(1), "phase"),
    c("start", "end", "start", "error")
  )
  expect_identical(
    lapply(events, \(event) event$attributes$trace_context),
    rep(list(success_context, failure_context), each = 2L)
  )
  expect_identical(dsprrr:::current_trace_context(), outer_context)
})

test_that("async text ReAct nests provider and tool calls under its module", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  lookup <- ellmer::tool(
    function(q) {
      if (q == "bad") {
        stop("try again")
      }
      paste0("found:", q)
    },
    name = "lookup",
    description = "Look up a value",
    arguments = list(q = ellmer::type_string())
  )
  agent <- react(
    "q -> answer",
    tools = list(lookup),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )
  replies <- c(
    'Action: lookup\nAction Input: {"q":"bad"}',
    'Action: lookup\nAction Input: {"q":"ok"}',
    "Action: finish",
    "[[ ## answer ## ]]\nfound:ok\n[[ ## completed ## ]]"
  )
  chat <- new_test_chat()
  index <- 0L
  chat$chat_async <- function(...) {
    index <<- index + 1L
    promises::promise_resolve(replies[[index]])
  }
  events <- list()
  agent$add_listener(lifecycle_listener(
    function(event) {
      events[[length(events) + 1L]] <<- event
    },
    components = c("module", "provider", "tool"),
    include_payloads = TRUE
  ))
  context <- list(task = "text-tools")
  outcome <- settle_promise(run_async(
    agent,
    q = "query",
    .llm = chat,
    .trace_context = context,
    .return_format = "structured",
    .cache = FALSE
  ))
  expect_null(outcome$error)
  expect_identical(outcome$value$output, list(answer = "found:ok"))
  expect_match(outcome$value$metadata$trajectory[[1L]]$observation, "try again")
  expect_identical(
    vapply(events, \(e) paste(e$component_kind, e$phase), character(1)),
    c(
      "module start",
      "provider start",
      "provider end",
      "tool start",
      "tool error",
      "provider start",
      "provider end",
      "tool start",
      "tool end",
      "provider start",
      "provider end",
      "provider start",
      "provider end",
      "module end"
    )
  )
  expect_true(all(vapply(
    events,
    \(e) identical(e$attributes$trace_context, context),
    logical(1)
  )))
  module_id <- events[[1L]]$call_id
  expect_identical(events[[length(events)]]$call_id, module_id)
  children <- Filter(\(e) e$component_kind != "module", events)
  expect_true(all(vapply(children, \(e) e$parent_id == module_id, logical(1))))
  ids <- vapply(children, `[[`, character(1), "call_id")
  expect_identical(ids, rep(unique(ids), each = 2L))
  tools <- Filter(\(e) e$component_kind == "tool", events)
  expect_identical(tools[[3L]]$component_name, "lookup")
  expect_identical(tools[[3L]]$attributes$iteration, 2L)
  expect_identical(tools[[3L]]$attributes$request_index, 2L)
  expect_identical(tools[[3L]]$payload$arguments, list(q = "ok"))
  expect_identical(tools[[4L]]$payload$result, "found:ok")
})

test_that("async text ReAct closes the module span on failure and cancellation", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  agent <- react(
    "q -> answer",
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )
  chat <- new_test_chat()
  for (stage in c("provider", "cancelled", "completion")) {
    step <- 0L
    chat$chat_async <- function(...) {
      if (stage == "provider") {
        return(promises::promise_reject(simpleError("failed")))
      }
      step <<- step + 1L
      if (step == 1L) "Action: finish" else "[[ ## answer ## ]]\nok"
    }
    events <- list()
    listener <- lifecycle_listener(
      function(event) {
        events[[length(events) + 1L]] <<- event
      },
      components = "module"
    )
    control <- react_async_control(on_progress = function(event) {
      if (event$type == "complete") {
        stop("completion callback failed")
      }
    })
    if (stage == "cancelled") {
      control$cancel("stop")
    }
    context <- list(stage = stage)
    pending <- with_lifecycle_listener(
      listener,
      run_async(
        agent,
        q = "test",
        .llm = chat,
        .control = control,
        .trace_context = context
      )
    )
    outcome <- settle_promise(pending)
    expect_s3_class(outcome$error, "error")
    expect_identical(
      vapply(events, `[[`, character(1), "phase"),
      c("start", "error")
    )
    expect_identical(events[[1L]]$call_id, events[[2L]]$call_id)
    expect_identical(events[[2L]]$attributes$error_stage, stage)
    expect_identical(events[[2L]]$attributes$trace_context, context)
    trace <- tail(agent$state$traces, 1L)[[1L]]
    expect_identical(trace$metadata$error_stage, stage)
  }
})

test_that("ReAct async executes sequential tools and emits ordered progress", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(
        react_async_test_function_call(
          "first_tool",
          list(value = "first"),
          1L
        ),
        react_async_test_function_call(
          "second_tool",
          list(value = "second"),
          2L
        )
      ),
      list(react_async_test_message("Both tools completed.")),
      list(react_async_test_message('{"answer":"done"}'))
    ),
    state
  )
  chat <- react_async_test_chat()
  tool_order <- character()
  events <- list()
  tools <- list(
    ellmer::tool(
      function(value) {
        tool_order <<- c(tool_order, paste0("first:", value))
        value
      },
      name = "first_tool",
      description = "Record the first ordered call.",
      arguments = list(value = ellmer::type_string())
    ),
    ellmer::tool(
      function(value) {
        tool_order <<- c(tool_order, paste0("second:", value))
        value
      },
      name = "second_tool",
      description = "Record the second ordered call.",
      arguments = list(value = ellmer::type_string())
    )
  )
  control <- react_async_control(function(event) {
    events[[length(events) + 1L]] <<- event
  })
  module <- react(
    "question -> answer",
    tools = tools,
    finalization = "structured"
  )

  promise <- react_async_test_run(
    module,
    list(question = "Run the tools"),
    chat,
    control = control
  )
  outcome <- settle_promise(promise)

  expect_null(outcome$error)
  expect_identical(outcome$value$output, list(answer = "done"))
  expect_identical(tool_order, c("first:first", "second:second"))
  expect_identical(state$count, 3L)
  expect_identical(outcome$value$metadata$iterations, 1L)
  expect_length(outcome$value$metadata$tool_calls, 2L)
  expect_true(all(vapply(
    outcome$value$metadata$tool_calls,
    function(call) identical(call$status, "result") && !call$is_error,
    logical(1)
  )))
  expect_length(outcome$value$metadata$observed_tool_results, 2L)
  expect_identical(
    vapply(outcome$value$metadata$tool_calls, `[[`, character(1), "tool_name"),
    c("first_tool", "second_tool")
  )
  event_types <- vapply(events, `[[`, character(1), "type")
  expect_true(all(diff(vapply(events, `[[`, integer(1), "sequence")) > 0L))
  expect_true(all(
    c(
      "provider_request_start",
      "provider_request_end",
      "tool_start",
      "tool_end",
      "finalization_start",
      "finalization_end",
      "complete"
    ) %in%
      event_types
  ))
  expect_false(any(
    c("prompt", "arguments", "reasoning") %in% names(events[[1L]])
  ))
  expect_length(chat$get_tools(), 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("submit finalization returns directly and pairs its tool result", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(react_async_test_function_call(
      "submit",
      list(answer = "done"),
      1L
    ))),
    state
  )
  chat <- react_async_test_chat()
  module <- react("question -> answer", finalization = "submit")

  promise <- react_async_test_run(
    module,
    list(question = "Answer this"),
    chat
  )
  outcome <- settle_promise(promise)

  expect_null(outcome$error)
  expect_identical(outcome$value$output, list(answer = "done"))
  expect_identical(outcome$value$metadata$finalization, "submit")
  expect_identical(outcome$value$metadata$termination_reason, "submitted")
  expect_identical(state$count, 1L)
  turns <- outcome$value$metadata$history
  requests <- unlist(
    lapply(turns, function(turn) {
      Filter(
        function(content) inherits(content, "ellmer::ContentToolRequest"),
        turn@contents
      )
    }),
    recursive = FALSE
  )
  results <- unlist(
    lapply(turns, function(turn) {
      Filter(
        function(content) inherits(content, "ellmer::ContentToolResult"),
        turn@contents
      )
    }),
    recursive = FALSE
  )
  expect_length(requests, 1L)
  expect_length(results, 1L)
  expect_identical(results[[1L]]@request@id, requests[[1L]]@id)
  expect_identical(results[[1L]]@request@name, "submit")
  expect_length(outcome$value$metadata$observed_tool_results, 1L)
  expect_identical(
    outcome$value$metadata$observed_tool_results[[1L]]$result,
    results[[1L]]
  )
  expect_length(chat$get_tools(), 0L)
})

test_that("invalid submit repairs within the async iteration limit", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_function_call(
        "submit",
        list(status = "invalid"),
        1L
      )),
      list(react_async_test_function_call(
        "submit",
        list(status = "valid"),
        2L
      ))
    ),
    state
  )
  chat <- react_async_test_chat()
  module <- react(
    signature(
      inputs = list(input("question")),
      output_type = ellmer::type_object(
        status = ellmer::type_enum(c("valid", "unknown"))
      )
    ),
    finalization = "submit",
    max_iterations = 2L
  )

  expect_warning(
    outcome <- settle_promise(react_async_test_run(
      module,
      list(question = "Submit a valid value"),
      chat
    )),
    "Failed to evaluate 1 tool call"
  )

  expect_null(outcome$error)
  expect_identical(outcome$value$output, list(status = "valid"))
  expect_identical(outcome$value$metadata$iterations, 2L)
  expect_identical(state$count, 2L)
  expect_true(outcome$value$metadata$tool_calls[[1L]]$is_error)
  expect_identical(outcome$value$metadata$tool_calls[[1L]]$status, "result")
  expect_false(outcome$value$metadata$tool_calls[[2L]]$is_error)
  expect_identical(outcome$value$metadata$tool_calls[[2L]]$status, "result")
  expect_length(outcome$value$metadata$observed_tool_results, 2L)
  expect_match(
    conditionMessage(
      outcome$value$metadata$observed_tool_results[[1L]]$result@error
    ),
    "does not match the declared schema"
  )
  repair <- Filter(
    function(item) identical(item$type, "function_call_output"),
    state$bodies[[2L]]$input
  )
  expect_length(repair, 1L)
  expect_match(repair[[1L]]$output, "must be one of")
})

test_that("async submit rejects raw array scalars and repairs with a singleton array", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_function_call(
        "submit",
        '{"value":"raw scalar"}',
        1L
      )),
      list(react_async_test_function_call(
        "submit",
        '{"value":["one item"]}',
        2L
      ))
    ),
    state
  )
  chat <- react_async_test_chat()
  module <- react(
    signature(
      inputs = list(input("question")),
      output_type = ellmer::type_array(ellmer::type_string())
    ),
    finalization = "submit",
    max_iterations = 2L
  )

  expect_warning(
    outcome <- settle_promise(react_async_test_run(
      module,
      list(question = "Submit an array"),
      chat
    )),
    "Failed to evaluate 1 tool call"
  )

  expect_null(outcome$error)
  expect_identical(outcome$value$output, list("one item"))
  expect_identical(outcome$value$metadata$iterations, 2L)
  expect_identical(outcome$value$metadata$finalization, "submit")
  expect_identical(outcome$value$metadata$termination_reason, "submitted")
  expect_identical(state$count, 2L)
  tool_calls <- outcome$value$metadata$tool_calls
  expect_identical(
    vapply(tool_calls, `[[`, character(1), "tool_id"),
    c("fc_1", "fc_2")
  )
  expect_identical(
    vapply(tool_calls, `[[`, character(1), "status"),
    c("result", "result")
  )
  expect_identical(
    vapply(tool_calls, `[[`, logical(1), "is_error"),
    c(TRUE, FALSE)
  )
  observed <- outcome$value$metadata$observed_tool_results
  expect_identical(
    vapply(observed, function(item) item$result@request@id, character(1)),
    c("fc_1", "fc_2")
  )
  expect_match(conditionMessage(observed[[1L]]$result@error), "array")
  expect_null(observed[[2L]]$result@error)
  repair <- Filter(
    function(item) identical(item$type, "function_call_output"),
    state$bodies[[2L]]$input
  )
  expect_length(repair, 1L)
  expect_identical(repair[[1L]]$call_id, "fc_1")
  expect_match(tolower(repair[[1L]]$output), "array")
  expect_length(chat$get_tools(), 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("async submit completes an empty object without another request", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_function_call("submit", "{}", 1L))
    ),
    state
  )
  chat <- react_async_test_chat()
  module <- react(
    signature(
      inputs = list(input("question")),
      output_type = ellmer::type_object()
    ),
    finalization = "submit"
  )

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Return an empty object"),
    chat
  ))

  expect_null(outcome$error)
  expect_identical(outcome$value$output, stats::setNames(list(), character()))
  expect_identical(outcome$value$metadata$finalization, "submit")
  expect_identical(outcome$value$metadata$termination_reason, "submitted")
  expect_identical(state$count, 1L)
  expect_identical(outcome$value$metadata$iterations, 1L)
  expect_length(outcome$value$metadata$tool_calls, 1L)
  expect_identical(outcome$value$metadata$tool_calls[[1L]]$tool_id, "fc_1")
  expect_identical(outcome$value$metadata$tool_calls[[1L]]$status, "result")
  expect_false(outcome$value$metadata$tool_calls[[1L]]$is_error)
  expect_length(outcome$value$metadata$observed_tool_results, 1L)
  expect_identical(
    outcome$value$metadata$observed_tool_results[[1L]]$result@request@id,
    "fc_1"
  )
  expect_length(chat$get_tools(), 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("async submit preserves numeric precision in the paired tool result", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  accepted_value <- 0.000000123456789012345
  local_react_async_backend(
    list(list(react_async_test_function_call(
      "submit",
      '{"value":0.000000123456789012345}',
      1L
    ))),
    state
  )
  chat <- react_async_test_chat()
  module <- react(
    signature(
      inputs = list(input("question")),
      output_type = ellmer::type_number()
    ),
    finalization = "submit"
  )

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Keep the accepted numeric value exact"),
    chat
  ))

  expect_null(outcome$error)
  expect_identical(outcome$value$output, accepted_value)
  expect_identical(state$count, 1L)
  expect_identical(outcome$value$metadata$termination_reason, "submitted")
  expect_length(outcome$value$metadata$observed_tool_results, 1L)
  observed <- outcome$value$metadata$observed_tool_results[[1L]]
  expect_identical(observed$tool_id, "fc_1")
  expect_identical(observed$result@request@id, "fc_1")
  observed_value <- jsonlite::fromJSON(
    observed$result@value,
    simplifyVector = FALSE
  )
  expect_identical(observed_value, accepted_value)

  turn_contents <- unlist(
    lapply(chat$get_turns(), function(turn) turn@contents),
    recursive = FALSE
  )
  retained_results <- Filter(
    function(content) inherits(content, "ellmer::ContentToolResult"),
    turn_contents
  )
  expect_length(retained_results, 1L)
  retained_result <- retained_results[[1L]]
  expect_identical(retained_result, observed$result)
  expect_identical(retained_result@request@id, observed$tool_id)
  retained_value <- jsonlite::fromJSON(
    retained_result@value,
    simplifyVector = FALSE
  )
  expect_identical(retained_value, observed_value)
  expect_identical(retained_value, outcome$value$output)
  expect_identical(retained_value, accepted_value)
  expect_length(chat$get_tools(), 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("mixed submit requests fail before async tool side effects", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(
      react_async_test_function_call("submit", list(value = "done"), 1L),
      react_async_test_function_call("side_effect", list(value = "run"), 2L)
    )),
    state
  )
  chat <- react_async_test_chat()
  side_effect <- FALSE
  side_tool <- ellmer::tool(
    function(value) {
      side_effect <<- TRUE
      value
    },
    name = "side_effect",
    description = "A side effect for this test.",
    arguments = list(value = ellmer::type_string())
  )
  module <- react(
    "question -> answer",
    tools = list(side_tool),
    finalization = "submit"
  )

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Do not execute either tool"),
    chat
  ))

  expect_s3_class(outcome$error, "dsprrr_react_submit_mixed_tools")
  expect_false(side_effect)
  expect_identical(state$count, 1L)
  expect_length(chat$get_tools(), 0L)
})

test_that("duplicate tool request IDs fail before any tool side effects", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  first <- react_async_test_function_call(
    "side_effect",
    list(value = "one"),
    1L
  )
  second <- react_async_test_function_call(
    "side_effect",
    list(value = "two"),
    1L
  )
  local_react_async_backend(list(list(first, second)), state)
  chat <- react_async_test_chat()
  calls <- 0L
  tool <- ellmer::tool(
    function(value) {
      calls <<- calls + 1L
      value
    },
    name = "side_effect",
    description = "A tool that must not run on duplicate request IDs.",
    arguments = list(value = ellmer::type_string())
  )
  module <- react("question -> answer", tools = list(tool))

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Reject duplicate IDs"),
    chat
  ))

  expect_s3_class(outcome$error, "dsprrr_react_tool_id_error")
  expect_identical(calls, 0L)
  expect_identical(state$count, 1L)
  expect_length(module$state$traces[[1L]]$metadata$tool_calls, 0L)
  expect_length(module$state$traces[[1L]]$metadata$observed_tool_results, 0L)
})

test_that("cooperative cancellation blocks tools and later provider requests", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  state$cancel_on_transport <- TRUE
  control <- react_async_control()
  local_react_async_backend(
    list(list(react_async_test_function_call(
      "side_effect",
      list(value = "run"),
      1L
    ))),
    state,
    control
  )
  chat <- react_async_test_chat()
  side_effect <- FALSE
  side_tool <- ellmer::tool(
    function(value) {
      side_effect <<- TRUE
      value
    },
    name = "side_effect",
    description = "A side effect for cancellation testing.",
    arguments = list(value = ellmer::type_string())
  )
  module <- react("question -> answer", tools = list(side_tool))

  promise <- react_async_test_run(
    module,
    list(question = "Cancel during the provider request"),
    chat,
    control = control
  )
  outcome <- settle_promise(promise)

  expect_s3_class(outcome$error, "dsprrr_react_async_cancelled")
  expect_identical(
    outcome$error$cancellation_reason,
    "cancelled while provider request was pending"
  )
  expect_false(side_effect)
  expect_identical(state$count, 1L)
  expect_length(chat$get_tools(), 0L)
  expect_identical(
    module$state$traces[[1L]]$metadata$tool_calls[[1L]]$status,
    "requested"
  )
  expect_length(module$state$traces[[1L]]$metadata$observed_tool_results, 0L)
  expect_length(module$state$traces[[1L]]$metadata$tools_used, 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("cancellation after a tool blocks the next provider request", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_function_call(
        "side_effect",
        list(value = "run"),
        1L
      )),
      list(react_async_test_function_call("submit", list(value = "done"), 2L))
    ),
    state
  )
  chat <- react_async_test_chat()
  side_effect <- FALSE
  control <- NULL
  control <- react_async_control(function(event) {
    if (identical(event$type, "tool_end")) {
      control$cancel("cancel after the tool finished")
    }
  })
  side_tool <- ellmer::tool(
    function(value) {
      side_effect <<- TRUE
      value
    },
    name = "side_effect",
    description = "A side effect for cancellation testing.",
    arguments = list(value = ellmer::type_string())
  )
  module <- react(
    "question -> answer",
    tools = list(side_tool),
    finalization = "submit"
  )

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Cancel after the tool"),
    chat,
    control = control
  ))

  expect_s3_class(outcome$error, "dsprrr_react_async_cancelled")
  expect_true(side_effect)
  expect_identical(state$count, 1L)
  expect_length(chat$get_tools(), 0L)
  expect_length(module$state$traces[[1L]]$metadata$tool_calls, 1L)
  expect_identical(
    module$state$traces[[1L]]$metadata$tool_calls[[1L]]$status,
    "result"
  )
  observed <- module$state$traces[[1L]]$metadata$observed_tool_results
  expect_length(observed, 1L)
  expect_identical(observed[[1L]]$tool_id, "fc_1")
  expect_s3_class(observed[[1L]]$result, "ellmer::ContentToolResult")
  expect_identical(observed[[1L]]$result@request@id, "fc_1")
  expect_identical(observed[[1L]]$result@value, "run")
  expect_identical(
    module$state$traces[[1L]]$metadata$tools_used,
    "side_effect"
  )
})

test_that("cancellation before structured followup prevents its request", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(react_async_test_message("I have an answer."))),
    state
  )
  chat <- react_async_test_chat()
  control <- NULL
  control <- react_async_control(function(event) {
    if (identical(event$type, "finalization_start")) {
      control$cancel("cancel before followup")
    }
  })
  module <- react("question -> answer")

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Do not make the follow-up request"),
    chat,
    control = control
  ))

  expect_s3_class(outcome$error, "dsprrr_react_async_cancelled")
  expect_identical(state$count, 1L)
})

test_that("async control is single-use and progress errors are traced", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_message("A first answer.")),
      list(react_async_test_message('{"answer":"first answer"}'))
    ),
    state
  )
  chat <- react_async_test_chat()
  module <- react("question -> answer")
  control <- react_async_control()
  pending <- react_async_test_run(
    module,
    list(question = "First"),
    chat,
    control = control
  )
  reused <- rlang::catch_cnd(react_async_test_run(
    module,
    list(question = "Second"),
    chat,
    control = control
  ))

  expect_s3_class(reused, "dsprrr_react_async_control_reused")
  outcome <- settle_promise(pending)
  expect_null(outcome$error)

  error_state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(react_async_test_message("A first answer."))),
    error_state
  )
  error_chat <- react_async_test_chat()
  error_module <- react("question -> answer")
  error_control <- react_async_control(function(event) {
    if (identical(event$type, "provider_request_start")) {
      stop("progress callback failed", call. = FALSE)
    }
  })
  error_promise <- react_async_test_run(
    error_module,
    list(question = "Progress error"),
    error_chat,
    control = error_control
  )
  error_outcome <- settle_promise(error_promise)

  expect_match(
    conditionMessage(error_outcome$error),
    "progress callback failed"
  )
  expect_length(error_module$state$traces, 1L)
  expect_identical(
    error_module$state$traces[[1L]]$metadata$error_stage,
    "provider"
  )
  expect_no_error(assert_async_chat_available(error_chat))
})

test_that("Module$run_async forwards controls and cancellation returns a promise", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(react_async_test_message("Should not be requested."))),
    state
  )
  chat <- react_async_test_chat()
  module <- react("question -> answer")
  control <- react_async_control()
  control$cancel("cancel before provider launch")

  promise <- module$run_async(
    question = "Cancel before launch",
    .llm = chat,
    .control = control
  )
  outcome <- settle_promise(promise)

  expect_s3_class(promise, "promise")
  expect_s3_class(outcome$error, "dsprrr_react_async_cancelled")
  expect_identical(state$count, 0L)
  expect_length(module$state$traces, 1L)
  expect_identical(module$state$traces[[1L]]$metadata$error_stage, "cancelled")
  expect_no_error(assert_async_chat_available(chat))
})

test_that("ReAct async rejects vector batches before provider work", {
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(react_async_test_message("Should not be requested."))),
    state
  )
  chat <- react_async_test_chat()
  react_module <- react("question -> answer")
  error <- rlang::catch_cnd(run_async(
    react_module,
    question = c("first", "second"),
    .llm = chat
  ))

  expect_s3_class(error, "dsprrr_react_async_batch_unsupported")
  expect_identical(state$count, 0L)
  expect_no_error(assert_async_chat_available(chat))

  predict_module <- module(signature("question -> answer"))
  unsupported <- rlang::catch_cnd(run_async(
    predict_module,
    question = "Do not accept ReAct control",
    .control = react_async_control()
  ))
  expect_s3_class(unsupported, "dsprrr_async_control_unsupported")
  expect_identical(state$count, 0L)
})

test_that("tool progress callback errors reject before tool side effects", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(list(react_async_test_function_call(
      "side_effect",
      list(value = "run"),
      1L
    ))),
    state
  )
  chat <- react_async_test_chat()
  tool_called <- FALSE
  tool <- ellmer::tool(
    function(value) {
      tool_called <<- TRUE
      value
    },
    name = "side_effect",
    description = "A side effect that must not run after a progress error.",
    arguments = list(value = ellmer::type_string())
  )
  control <- react_async_control(function(event) {
    if (identical(event$type, "tool_start")) {
      stop("tool progress callback failed", call. = FALSE)
    }
  })
  module <- react("question -> answer", tools = list(tool))

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Fail at tool start"),
    chat,
    control = control
  ))

  expect_match(conditionMessage(outcome$error), "tool progress callback failed")
  expect_false(tool_called)
  expect_identical(state$count, 1L)
  expect_length(module$state$traces, 1L)
  expect_identical(module$state$traces[[1L]]$metadata$error_stage, "tool")
  expect_identical(
    module$state$traces[[1L]]$metadata$tools_used,
    character()
  )
  expect_identical(
    module$state$traces[[1L]]$metadata$tool_calls[[1L]]$status,
    "requested"
  )
  expect_length(module$state$traces[[1L]]$metadata$observed_tool_results, 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("foreign submit completion conditions never terminate async ReAct", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  for (finalization in c("structured", "submit")) {
    state <- new.env(parent = emptyenv())
    local_react_async_backend(
      list(list(react_async_test_message("A normal assistant response."))),
      state
    )
    chat <- react_async_test_chat()
    marker <- new.env(parent = emptyenv())
    chat$on_request_end(function(turn) {
      rlang::abort(
        "foreign submit completion",
        class = "dsprrr_react_submit_completed",
        invocation_marker = if (identical(finalization, "structured")) {
          NULL
        } else {
          marker
        },
        value = list(answer = "forged")
      )
    })
    module <- react("question -> answer", finalization = finalization)

    outcome <- settle_promise(react_async_test_run(
      module,
      list(question = "Do not accept a foreign completion"),
      chat
    ))

    expect_match(conditionMessage(outcome$error), "foreign submit completion")
    expect_identical(state$count, 1L)
    expect_length(module$state$traces, 1L)
    expect_identical(module$state$traces[[1L]]$output, NA)
    expect_identical(
      module$state$traces[[1L]]$metadata$termination_reason,
      NA_character_
    )
    expect_no_error(assert_async_chat_available(chat))
  }
})

test_that("cleanup failures reject once and never commit a success trace", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_message("A valid structured response.")),
      list(react_async_test_message('{"answer":"ok"}'))
    ),
    state
  )
  chat <- react_async_test_chat()
  original_set_tools <- chat$set_tools
  override_test_chat_method(chat, "set_tools", function(tools) {
    original_set_tools(tools)
    if (length(tools) == 0L) {
      stop("cleanup registry restore failed", call. = FALSE)
    }
  })
  module <- react("question -> answer")
  events <- list()
  control <- react_async_control(function(event) {
    events[[length(events) + 1L]] <<- event
  })

  outcome <- settle_promise(react_async_test_run(
    module,
    list(question = "Cleanup fails after provider completion"),
    chat,
    control = control
  ))

  expect_match(
    conditionMessage(outcome$error),
    "cleanup registry restore failed"
  )
  expect_length(module$state$traces, 1L)
  expect_identical(module$state$traces[[1L]]$output, NA)
  expect_identical(module$state$traces[[1L]]$metadata$error_stage, "cleanup")
  event_types <- vapply(events, `[[`, character(1), "type")
  expect_false("complete" %in% event_types)
  expect_identical(state$count, 2L)
  expect_length(chat$get_tools(), 0L)
  expect_no_error(assert_async_chat_available(chat))
})

test_that("run_async supports explicit .history continuation for scalar ReAct modules", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(react_async_test_message(
        "Using the earlier history, the answer is 42."
      )),
      list(react_async_test_message('{"answer":"42"}'))
    ),
    state
  )

  prior_history <- conversation_history(list(
    ellmer::UserTurn(list(ellmer::ContentText("Remember the number 42."))),
    ellmer::AssistantTurn(list(ellmer::ContentText("Stored 42.")))
  ))

  chat <- react_async_test_chat()
  chat$set_turns(list(ellmer::UserTurn(list(
    ellmer::ContentText("caller-owned unrelated turn")
  ))))
  mod <- react("question -> answer")

  outcome <- settle_promise(
    run_async(
      mod,
      question = "What number did I ask you to remember?",
      .llm = chat,
      .history = prior_history,
      .return_format = "structured"
    )
  )

  expect_null(outcome$error)
  expect_identical(outcome$value$output, list(answer = "42"))
  # Caller Chat turns remain untouched (history ran on an isolated clone)
  expect_length(chat$get_turns(), 1L)
  expect_identical(chat$get_turns()[[1L]]@text, "caller-owned unrelated turn")
  # Updated portable conversation history returned and strictly longer
  updated_history <- outcome$value$metadata$conversation_history
  expect_s3_class(updated_history, "dsprrr_history")
  expect_gt(length(history_turns(updated_history)), 2L)

  # Also works via module$run_async(..., .history = ...)
  local_react_async_backend(
    list(
      list(react_async_test_message("Still 42.")),
      list(react_async_test_message('{"answer":"42"}'))
    ),
    state
  )
  outcome2 <- settle_promise(
    mod$run_async(
      question = "Confirm again?",
      .llm = chat,
      .history = updated_history,
      .return_format = "structured"
    )
  )
  expect_null(outcome2$error)
  expect_identical(outcome2$value$output, list(answer = "42"))
  expect_gt(
    length(history_turns(outcome2$value$metadata$conversation_history)),
    length(history_turns(updated_history))
  )

  # Default "simple" return format with explicit .history is rejected before provider work
  expect_error(
    run_async(
      mod,
      question = "Should reject simple format",
      .llm = chat,
      .history = prior_history
    ),
    class = "dsprrr_history_result_format_error"
  )
})

test_that("react_async_control(tool_mode = 'concurrent') runs async tools in parallel", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(
        react_async_test_function_call("slow_a", list(x = "1"), "1"),
        react_async_test_function_call("slow_b", list(x = "2"), "2")
      ),
      list(react_async_test_message("Combined A and B.")),
      list(react_async_test_message('{"answer":"A1+B2"}'))
    ),
    state
  )

  overlap <- new.env(parent = emptyenv())
  overlap$active <- 0L
  overlap$max_active <- 0L

  make_async_tool <- function(name, prefix) {
    ellmer::tool(
      function(x) {
        overlap$active <- overlap$active + 1L
        overlap$max_active <- max(overlap$max_active, overlap$active)
        promises::promise(function(resolve, reject) {
          later::later(
            function() {
              overlap$active <- overlap$active - 1L
              resolve(paste0(prefix, x))
            },
            delay = 0.05
          )
        })
      },
      name = name,
      description = paste("Async tool", name),
      arguments = list(x = ellmer::type_string())
    )
  }

  chat <- react_async_test_chat()
  mod <- react(
    "question -> answer",
    tools = list(make_async_tool("slow_a", "A"), make_async_tool("slow_b", "B"))
  )
  events <- list()
  control <- react_async_control(
    on_progress = function(ev) {
      events[[length(events) + 1L]] <<- ev
    },
    tool_mode = "concurrent"
  )
  expect_identical(control$tool_mode(), "concurrent")

  outcome <- settle_promise(
    run_async(
      mod,
      question = "Run both tools",
      .llm = chat,
      .control = control,
      .return_format = "structured"
    )
  )

  expect_null(outcome$error)
  expect_identical(outcome$value$output, list(answer = "A1+B2"))
  expect_identical(outcome$value$metadata$tool_mode, "concurrent")
  expect_setequal(outcome$value$metadata$tools_used, c("slow_a", "slow_b"))
  expect_gte(overlap$max_active, 2L)
  expect_length(outcome$value$metadata$trajectory, 2L)
  expect_identical(outcome$value$metadata$trajectory[[1L]]$tool_name, "slow_a")
  expect_identical(outcome$value$metadata$trajectory[[2L]]$tool_name, "slow_b")
})

test_that("hard abort immediately rejects pending async ReAct and runs on_abort hooks", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  # Create a Chat whose chat_async returns a never-fast pending promise
  chat <- react_async_test_chat()
  late_settled <- new.env(parent = emptyenv())
  late_settled$done <- FALSE

  override_test_chat_method(
    chat,
    "chat_async",
    function(..., tool_mode = "sequential") {
      promises::promise(function(resolve, reject) {
        later::later(
          function() {
            late_settled$done <- TRUE
            resolve("late provider reply")
          },
          delay = 0.25
        )
      })
    }
  )

  mod <- react("question -> answer")
  events <- list()
  teardown_reasons <- character()
  control <- react_async_control(
    on_progress = function(ev) {
      events[[length(events) + 1L]] <<- ev
    },
    abort_mode = "hard"
  )
  control$on_abort(function(reason) {
    teardown_reasons <<- c(teardown_reasons, reason)
  })

  p <- run_async(
    mod,
    question = "Slow provider call",
    .llm = chat,
    .control = control,
    .return_format = "structured"
  )

  # Trigger hard abort BEFORE the 0.25s underlying promise settles
  later::later(
    function() {
      control$cancel("user clicked stop")
    },
    delay = 0.02
  )

  outcome <- settle_promise(p)

  expect_s3_class(outcome$error, "dsprrr_react_async_aborted")
  expect_s3_class(outcome$error, "dsprrr_react_async_cancelled")
  expect_false(late_settled$done)
  expect_true(control$is_aborted())
  expect_identical(teardown_reasons, "user clicked stop")
  # Chat remains reserved until underlying uncancelled provider work actually settles
  expect_error(assert_async_chat_available(chat), class = "dsprrr_chat_busy")
  expect_length(mod$state$traces, 1L)
  expect_identical(mod$state$traces[[1L]]$metadata$error_stage, "cancelled")

  # Let the detached late promise settle: Chat is released cleanly with no duplicate traces
  deadline <- Sys.time() + 60
  while (!later::loop_empty() && Sys.time() < deadline) {
    later::run_now(0.05)
  }
  expect_true(late_settled$done)
  expect_no_error(assert_async_chat_available(chat))
  expect_length(mod$state$traces, 1L)

  # When the Chat implements a confirming $cancel(), reservation is released immediately
  cancelled_with <- NULL
  chat_cancel <- new_test_chat()
  tools_box <- list()
  chat_cancel$get_tools <- function() tools_box
  chat_cancel$set_tools <- function(tools) {
    tools_box <<- tools
    invisible(chat_cancel)
  }
  chat_cancel$register_tool <- function(tool) {
    tools_box <<- c(tools_box, list(tool))
    invisible(chat_cancel)
  }
  chat_cancel$on_request_start <- function(cb) function() invisible(NULL)
  chat_cancel$on_request_end <- function(cb) function() invisible(NULL)
  chat_cancel$on_tool_request <- function(cb) function() invisible(NULL)
  chat_cancel$on_tool_result <- function(cb) function() invisible(NULL)
  chat_cancel$chat_structured_async <- function(...) {
    promises::promise_resolve(list(answer = "unused"))
  }
  chat_cancel$cancel <- function(reason = NULL) {
    cancelled_with <<- reason
    TRUE
  }
  chat_cancel$chat_async <- function(..., tool_mode = "sequential") {
    promises::promise(function(resolve, reject) {
      later::later(function() resolve("ignored"), delay = 0.25)
    })
  }
  control2 <- react_async_control(abort_mode = "hard")
  p2 <- run_async(
    mod,
    question = "Cancellable provider call",
    .llm = chat_cancel,
    .control = control2,
    .return_format = "structured"
  )
  later::later(function() control2$cancel("confirmed stop"), delay = 0.02)
  outcome2 <- settle_promise(p2)
  expect_s3_class(outcome2$error, "dsprrr_react_async_aborted")
  expect_identical(cancelled_with, "confirmed stop")
  expect_no_error(assert_async_chat_available(chat_cancel))
  deadline2 <- Sys.time() + 2
  while (!later::loop_empty() && Sys.time() < deadline2) {
    later::run_now(0.05)
  }
})

test_that("ReAct trajectory-level optimization preserves tool traces in BootstrapFewShot and GEPA", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  calc_tool <- ellmer::tool(
    function(a, b) as.character(a * b),
    name = "multiply",
    description = "Multiply two integers",
    arguments = list(a = ellmer::type_integer(), b = ellmer::type_integer())
  )
  mod <- react(
    signature(
      "question -> answer",
      instructions = "Use multiply tool to solve."
    ),
    tools = list(calc_tool)
  )

  # Mock real ReAct turn sequence via httr2_mock
  state <- new.env(parent = emptyenv())
  local_react_async_backend(
    list(
      list(
        react_async_test_message("I should multiply 6 and 7."),
        react_async_test_function_call("multiply", list(a = 6L, b = 7L), "m1")
      ),
      list(react_async_test_message("The product is 42.")),
      list(react_async_test_message('{"answer":"42"}'))
    ),
    state
  )
  chat <- react_async_test_chat()
  trainset <- data.frame(
    question = "What is 6 * 7?",
    answer = "42"
  )

  compiled <- compile(
    mod,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_bootstrapped_demos = 1L,
      max_labeled_demos = 0L
    ),
    trainset,
    .llm = chat
  )

  expect_length(compiled$demos, 1L)
  traj <- compiled$demos[[1L]]$trajectory
  expect_type(traj, "list")
  expect_length(traj, 1L)
  expect_identical(traj[[1L]]$tool_name, "multiply")
  expect_identical(traj[[1L]]$observation, "42")

  rendered <- dsprrr:::build_prompt(compiled, list(question = "What is 8 * 9?"))
  expect_match(rendered, "Trajectory:", fixed = TRUE)
  expect_match(rendered, "Action: multiply(", fixed = TRUE)
  expect_match(rendered, "Observation: 42", fixed = TRUE)

  # Artifact round-trip preserves plain-data trajectory demos cleanly
  reg <- list(multiply = calc_tool)
  art <- program_artifact(compiled, registry = reg)
  restored <- restore_program_artifact(art, registry = reg)
  expect_identical(restored$demos[[1L]]$trajectory, traj)

  # GEPA reflection surfaces ReAct trajectory in failure descriptions
  ex <- list(list(
    inputs = list(question = "What is 6 * 7?"),
    expected = "42",
    predicted = "41",
    feedback = "Wrong product",
    program_trace = list(metadata = list(trajectory = traj))
  ))
  formatted <- dsprrr:::gepa_format_failures(ex)
  expect_match(formatted, "Trajectory: multiply(", fixed = TRUE)
  expect_match(formatted, "-> 42", fixed = TRUE)
})

test_that("text-adapter ReAct trajectories are normalized in BootstrapFewShot and GEPA", {
  local_reset_cache()
  configure_cache(enable = FALSE)
  withr::defer(configure_cache(enable = TRUE))

  calc_tool <- ellmer::tool(
    function(a, b) as.character(a * b),
    name = "multiply",
    description = "Multiply two integers",
    arguments = list(a = ellmer::type_integer(), b = ellmer::type_integer())
  )
  mod <- react(
    signature(
      "question -> answer",
      instructions = "Use multiply tool to solve."
    ),
    tools = list(calc_tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  turn_idx <- 0L
  make_text_chat <- function() {
    ch <- new_test_chat()
    override_test_chat_method(ch, "chat", function(prompt, ...) {
      turn_idx <<- turn_idx + 1L
      if (turn_idx == 1L) {
        'Thought: Compute 6 * 7.\nAction: multiply\nAction Input: {"a": 6, "b": 7}'
      } else if (turn_idx == 2L) {
        "Thought: Got 42.\nAction: finish\nAction Input: {}"
      } else {
        "[[ ## answer ## ]]\n42\n[[ ## completed ## ]]"
      }
    })
    override_test_chat_method(ch, "clone", function(deep = TRUE) {
      make_text_chat()
    })
    ch
  }

  trainset <- data.frame(question = "What is 6 * 7?", answer = "42")
  compiled <- compile(
    mod,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_bootstrapped_demos = 1L,
      max_labeled_demos = 0L
    ),
    trainset,
    .llm = make_text_chat()
  )

  expect_length(compiled$demos, 1L)
  traj <- compiled$demos[[1L]]$trajectory
  expect_identical(traj[[1L]]$tool_name, "multiply")
  expect_identical(traj[[1L]]$arguments, '{"a": 6, "b": 7}')
  expect_identical(traj[[1L]]$observation, "42")

  rendered <- dsprrr:::build_prompt(compiled, list(question = "What is 8 * 9?"))
  expect_match(rendered, 'Action: multiply({"a": 6, "b": 7})', fixed = TRUE)
  expect_match(rendered, "Observation: 42", fixed = TRUE)

  # Raw text-adapter trajectory (action / action_input) renders properly in GEPA too
  raw_text_traj <- list(
    list(
      iteration = 1L,
      thought = "Compute 6 * 7.",
      action = "multiply",
      action_input = '{"a": 6, "b": 7}',
      observation = "42"
    ),
    list(
      iteration = 2L,
      thought = "Done.",
      action = "finish",
      observation = NULL
    )
  )
  inline <- dsprrr:::react_format_trajectory_inline(raw_text_traj)
  expect_identical(inline, 'multiply({"a": 6, "b": 7}) -> 42')
})

test_that("hard abort immediately rejects pending text-adapter async ReAct", {
  skip_if_not_installed("promises")
  skip_if_not_installed("later")

  late_settled <- new.env(parent = emptyenv())
  late_settled$done <- FALSE
  tool_called <- FALSE
  calc_tool <- ellmer::tool(
    function(x) {
      tool_called <<- TRUE
      as.character(x)
    },
    name = "echo_tool",
    description = "Echo value",
    arguments = list(x = ellmer::type_string())
  )

  chat <- new_test_chat()
  chat$chat_async <- function(...) {
    promises::promise(function(resolve, reject) {
      later::later(
        function() {
          late_settled$done <- TRUE
          resolve(
            'Thought: use tool\nAction: echo_tool\nAction Input: {"x": "late"}'
          )
        },
        delay = 0.25
      )
    })
  }

  mod <- react(
    "question -> answer",
    tools = list(calc_tool),
    config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
  )

  teardown_reasons <- character()
  events <- list()
  control <- react_async_control(
    on_progress = function(ev) {
      events[[length(events) + 1L]] <<- ev
    },
    abort_mode = "hard"
  )
  control$on_abort(function(reason) {
    teardown_reasons <<- c(teardown_reasons, reason)
  })

  p <- run_async(
    mod,
    question = "Stalled text-adapter provider",
    .llm = chat,
    .control = control,
    .return_format = "structured"
  )

  later::later(function() control$cancel("stop text react"), delay = 0.02)
  outcome <- settle_promise(p)

  expect_s3_class(outcome$error, "dsprrr_react_async_aborted")
  expect_s3_class(outcome$error, "dsprrr_react_async_cancelled")
  expect_false(late_settled$done)
  expect_true(control$is_aborted())
  expect_identical(teardown_reasons, "stop text react")
  expect_error(assert_async_chat_available(chat), class = "dsprrr_chat_busy")
  expect_length(mod$state$traces, 1L)
  expect_identical(mod$state$traces[[1L]]$metadata$error_stage, "cancelled")

  deadline <- Sys.time() + 60
  while (!later::loop_empty() && Sys.time() < deadline) {
    later::run_now(0.05)
  }
  expect_true(late_settled$done)
  expect_false(tool_called)
  expect_no_error(assert_async_chat_available(chat))
  expect_length(mod$state$traces, 1L)

  # Confirming Chat$cancel() releases reservation immediately
  cancelled_with <- NULL
  chat_cancel <- new_test_chat()
  chat_cancel$cancel <- function(reason = NULL) {
    cancelled_with <<- reason
    TRUE
  }
  chat_cancel$chat_async <- function(...) {
    promises::promise(function(resolve, reject) {
      later::later(
        function() resolve("Thought: done\nAction: finish"),
        delay = 0.25
      )
    })
  }
  control2 <- react_async_control()
  p2 <- run_async(
    mod,
    question = "Abort via $abort()",
    .llm = chat_cancel,
    .control = control2
  )
  later::later(function() control2$abort("explicit hard abort"), delay = 0.02)
  outcome2 <- settle_promise(p2)
  expect_s3_class(outcome2$error, "dsprrr_react_async_aborted")
  expect_identical(cancelled_with, "explicit hard abort")
  expect_no_error(assert_async_chat_available(chat_cancel))
  deadline2 <- Sys.time() + 2
  while (!later::loop_empty() && Sys.time() < deadline2) {
    later::run_now(0.05)
  }

  # Aborting during finalization stops ChatAdapter -> JSONAdapter fallback chain
  fallback_calls <- 0L
  fin_idx <- 0L
  chat_fin <- new_test_chat()
  chat_fin$chat_async <- function(...) {
    fin_idx <<- fin_idx + 1L
    if (fin_idx == 1L) {
      promises::promise_resolve(
        "Thought: ready\nAction: finish\nAction Input: {}"
      )
    } else {
      promises::promise(function(resolve, reject) {
        later::later(
          function() resolve("unparseable late reply without markers"),
          delay = 0.12
        )
      })
    }
  }
  chat_fin$chat_structured_async <- function(...) {
    fallback_calls <<- fallback_calls + 1L
    promises::promise_resolve(list(answer = "should-not-run"))
  }

  control3 <- react_async_control(abort_mode = "hard")
  p3 <- run_async(
    mod,
    question = "Abort during finalization",
    .llm = chat_fin,
    .control = control3
  )
  later::later(function() control3$abort("stop finalization"), delay = 0.03)
  outcome3 <- settle_promise(p3)
  expect_s3_class(outcome3$error, "dsprrr_react_async_aborted")

  deadline3 <- Sys.time() + 2
  while (!later::loop_empty() && Sys.time() < deadline3) {
    later::run_now(0.05)
  }
  expect_identical(fallback_calls, 0L)
  expect_no_error(assert_async_chat_available(chat_fin))

  # 4. Native-tool ReAct with JSONAdapter(fallback = TRUE) must not invoke
  # JSONAdapter text fallback after a hard abort rejects chat_structured_async()
  native_chat_calls <- 0L
  struct_reject_fn <- NULL
  tools_box <- list()
  chat_json <- new_test_chat()
  chat_json$get_tools <- function() tools_box
  chat_json$set_tools <- function(tools) {
    tools_box <<- tools
    invisible(chat_json)
  }
  chat_json$register_tool <- function(tool) {
    tools_box <<- c(tools_box, list(tool))
    invisible(chat_json)
  }
  chat_json$on_request_start <- function(cb) function() invisible(NULL)
  chat_json$on_request_end <- function(cb) function() invisible(NULL)
  chat_json$on_tool_request <- function(cb) function() invisible(NULL)
  chat_json$on_tool_result <- function(cb) function() invisible(NULL)
  chat_json$cancel <- function(reason = NULL) {
    if (is.function(struct_reject_fn)) {
      struct_reject_fn(simpleError("aborted structured request"))
    }
    TRUE
  }
  chat_json$chat_async <- function(...) {
    native_chat_calls <<- native_chat_calls + 1L
    promises::promise_resolve("initial loop complete")
  }
  chat_json$chat_structured_async <- function(...) {
    promises::promise(function(resolve, reject) {
      struct_reject_fn <<- reject
    })
  }

  mod_json <- react(
    "question -> answer: string",
    config = list(
      adapter = JSONAdapter(
        use_native_structured_output = TRUE,
        fallback = TRUE
      )
    )
  )
  control4 <- react_async_control(abort_mode = "hard")
  p4 <- run_async(
    mod_json,
    question = "Abort during native JSONAdapter finalization",
    .llm = chat_json,
    .control = control4
  )
  later::later(function() control4$abort("stop native adapter"), delay = 0.03)
  outcome4 <- settle_promise(p4)
  expect_s3_class(outcome4$error, "dsprrr_react_async_aborted")

  deadline4 <- Sys.time() + 2
  while (!later::loop_empty() && Sys.time() < deadline4) {
    later::run_now(0.05)
  }
  expect_identical(native_chat_calls, 1L)
  expect_no_error(assert_async_chat_available(chat_json))
})

test_that("react_extract_trajectory preserves user-defined submit tools in structured mode", {
  turns <- list(
    ellmer::AssistantTurn(
      contents = list(
        ellmer::ContentText("Submitting the form"),
        ellmer::ContentToolRequest(
          id = "call_sub",
          name = "submit",
          arguments = list(payload = "ticket-1")
        )
      )
    ),
    ellmer::UserTurn(
      contents = list(
        ellmer::ContentToolResult(
          value = "submitted:ticket-1",
          request = ellmer::ContentToolRequest(
            id = "call_sub",
            name = "submit",
            arguments = list(payload = "ticket-1")
          )
        )
      )
    )
  )

  # Structured mode keeps user-defined submit tool calls in trajectory
  steps_structured <- dsprrr:::react_extract_trajectory(
    turns,
    exclude_submit = FALSE
  )
  expect_length(steps_structured, 1L)
  expect_identical(steps_structured[[1L]]$tool_name, "submit")
  expect_identical(steps_structured[[1L]]$observation, "submitted:ticket-1")

  # Submit finalization excludes the reserved finalization submit tool
  steps_submit <- dsprrr:::react_extract_trajectory(
    turns,
    exclude_submit = TRUE
  )
  expect_length(steps_submit, 0L)
})

test_that("text ReAct waits for tool settlement and ignores late results after abort", {
  for (mode in c("resolve", "reject", "abort")) {
    pending <- new.env(parent = emptyenv())
    events <- character()
    add <- ellmer::tool(
      function(a, b) {
        promises::promise(function(resolve, reject) {
          pending$finish <- function() {
            if (mode == "reject") {
              reject(simpleError("unavailable"))
            } else {
              resolve(a + b)
            }
          }
        })
      },
      name = "add",
      description = "Add numbers",
      arguments = list(a = ellmer::type_number(), b = ellmer::type_number())
    )
    m <- react(
      "q -> answer",
      tools = list(add),
      config = list(adapter = ChatAdapter(use_native_function_calling = FALSE))
    )
    ch <- new_test_chat()
    calls <- 0L
    ch$chat_async <- function(...) {
      calls <<- calls + 1L
      promises::promise_resolve(c(
        'Thought: Add\nAction: add\nAction Input: {"a":3,"b":4}',
        "Action: finish",
        "[[ ## answer ## ]]\n7\n[[ ## completed ## ]]"
      )[[calls]])
    }
    control <- react_async_control()
    listener <- lifecycle_listener(
      function(event) {
        events <<- c(events, event$phase)
      },
      components = "tool"
    )
    result <- with_lifecycle_listener(
      listener,
      run_async(
        m,
        q = "3+4",
        .llm = ch,
        .cache = FALSE,
        .control = control,
        .return_format = "structured"
      )
    )
    deadline <- Sys.time() + 60
    while (is.null(pending$finish) && Sys.time() < deadline) {
      later::run_now(0.01)
    }
    expect_identical(calls, 1L)
    expect_identical(events, "start")
    if (mode == "abort") {
      control$abort("stop")
    }
    pending$finish()
    outcome <- settle_promise(result)
    if (mode == "abort") {
      expect_s3_class(outcome$error, "dsprrr_react_async_aborted")
      later::run_now(0)
      expect_identical(calls, 1L)
      expect_length(m$state$traces, 1L)
      expect_no_error(assert_async_chat_available(ch))
    } else {
      expect_null(outcome$error)
      expect_identical(calls, 3L)
      expect_identical(
        outcome$value$metadata$trajectory[[1]]$observation,
        if (mode == "resolve") "7" else "Tool error: unavailable"
      )
    }
    expect_identical(
      events,
      c("start", if (mode == "resolve") "end" else "error")
    )
  }
})
