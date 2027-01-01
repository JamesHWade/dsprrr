gepa_resume_test_chat <- function(model, system_prompt = NULL, params = NULL) {
  suppressWarnings(ellmer::chat_openai(
    model = model,
    api_key = "checkpoint-test-key",
    system_prompt = system_prompt,
    params = params
  ))
}

gepa_resume_test_program <- function(instructions = "Baseline") {
  module(signature(
    "question -> answer",
    instructions = instructions
  ))
}

gepa_resume_test_metrics <- function() {
  list(quality = function(prediction, expected) {
    as.numeric(identical(prediction, expected$answer))
  })
}

gepa_resume_test_eval_result <- function(program, dataset) {
  instructions <- program$signature@instructions
  prediction <- if (grepl("Mutated", instructions, fixed = TRUE)) {
    as.character(dataset$answer[[1L]])
  } else {
    "incorrect"
  }
  score <- as.numeric(identical(prediction, as.character(dataset$answer[[1L]])))
  EvalResult(
    examples = data.frame(
      score = score,
      error = NA_character_,
      predicted = prediction,
      feedback = NA_character_
    ),
    mean_score = score,
    n_evaluated = 1L,
    n_errors = 0L,
    provider_calls = 0L,
    metric_calls = 1L,
    provider_usage_unknown = FALSE,
    token_usage_unknown = FALSE
  )
}

gepa_resume_test_mocks <- function() {
  eval_calls <- new.env(parent = emptyenv())
  eval_calls$n <- 0L
  proposal_calls <- new.env(parent = emptyenv())
  proposal_calls$n <- 0L
  list(
    eval_calls = eval_calls,
    proposal_calls = proposal_calls,
    eval_program = function(program, dataset, metric, .llm = NULL, ...) {
      eval_calls$n <- eval_calls$n + 1L
      if (!is.null(.llm)) {
        turns <- .llm$get_turns()
        .llm$set_turns(c(
          turns,
          list(ellmer::UserTurn("evaluation"))
        ))
      }
      gepa_resume_test_eval_result(program, dataset)
    },
    propose = function(
      instruction,
      failed_examples,
      .llm,
      verbose,
      budget,
      unit_id
    ) {
      proposal_chat <- gepa_clone_reflection_chat(.llm)
      request <- optimizer_budgeted_provider_call(
        budget = budget,
        model = proposal_chat,
        stage = "gepa_reflection",
        unit_id = unit_id,
        call = function() {
          proposal_calls$n <- proposal_calls$n + 1L
          turns <- proposal_chat$get_turns()
          proposal_chat$set_turns(c(
            turns,
            list(ellmer::UserTurn("proposal"))
          ))
          "Mutated instructions"
        },
        success = function(value, condition) {
          is.null(condition) && is.character(value)
        }
      )
      if (isTRUE(request$started)) request$value else instruction
    }
  )
}

gepa_resume_test_compile <- function(
  path,
  control_args = list(),
  program = gepa_resume_test_program(),
  trainset = data.frame(
    question = c("q1", "q2"),
    answer = c("a1", "a2")
  ),
  valset = NULL,
  teleprompter = GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 1L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "current_best",
    seed = 21L,
    verbose = FALSE
  ),
  resume = FALSE,
  task_model = "gepa-task-resume",
  reflection_model = "gepa-reflection-resume",
  reflection_system_prompt = NULL,
  task_chat = NULL,
  reflection_chat = NULL
) {
  control <- do.call(
    optimizer_control,
    c(
      list(
        checkpoint_path = path,
        resume = resume,
        progress = FALSE
      ),
      control_args
    )
  )
  compile(
    program,
    teleprompter,
    trainset,
    valset = valset,
    .llm = task_chat %||% gepa_resume_test_chat(task_model),
    .reflection_llm = reflection_chat %||%
      gepa_resume_test_chat(
        reflection_model,
        system_prompt = reflection_system_prompt
      ),
    control = control
  )
}

gepa_resume_test_http_response <- function(req, output_field = "answer") {
  body <- list(
    id = "resp-test",
    object = "response",
    created_at = 1L,
    status = "completed",
    output = list(list(
      id = "msg-test",
      type = "message",
      status = "completed",
      role = "assistant",
      content = list(list(
        type = "output_text",
        annotations = list(),
        logprobs = list(),
        text = jsonlite::toJSON(
          stats::setNames(list("a1"), output_field),
          auto_unbox = TRUE
        )
      ))
    )),
    usage = list(input_tokens = 10L, output_tokens = 3L, total_tokens = 13L)
  )
  httr2::response(
    status_code = 200L,
    url = req$url,
    method = "POST",
    headers = list("content-type" = "application/json"),
    body = charToRaw(jsonlite::toJSON(
      body,
      auto_unbox = TRUE,
      null = "null"
    ))
  )
}

gepa_resume_test_disable_cache <- function() {
  previous <- get_cache_config()
  withr::defer(
    {
      do.call(configure_cache, previous)
      clear_cache()
    },
    envir = parent.frame()
  )
  configure_cache(enable = FALSE)
  clear_cache()
  invisible(NULL)
}

gepa_resume_test_two_generations <- function() {
  GEPA(
    metrics = gepa_resume_test_metrics(),
    population_size = 2L,
    generations = 2L,
    mutation_rate = 1,
    crossover_rate = 0,
    selection = "current_best",
    seed = 86L,
    verbose = FALSE,
    track_stats = TRUE
  )
}

# The uninterrupted two-generation search that resumed searches must match.
# Built on first use, then shared by the tests that compare against it.
gepa_resume_test_full_run <- local({
  cached <- NULL
  function() {
    if (is.null(cached)) {
      mocks <- gepa_resume_test_mocks()
      testthat::local_mocked_bindings(
        eval_program = mocks$eval_program,
        gepa_propose_component_instructions = mocks$propose,
        .package = "dsprrr"
      )
      path <- withr::local_tempfile(fileext = ".rds")
      compiled <- gepa_resume_test_compile(
        path,
        teleprompter = gepa_resume_test_two_generations()
      )
      cached <<- list(
        compiled = compiled,
        checkpoint = optimizer_checkpoint_read(path),
        calls = c(mocks$eval_calls$n, mocks$proposal_calls$n)
      )
    }
    cached
  }
})
