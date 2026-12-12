test_that("rag_module() runs through run() with a custom retriever", {
  local_reset_cache()
  prompts <- character()
  llm <- new_test_chat(
    chat_structured = function(prompt, ...) {
      prompts <<- c(prompts, prompt)
      list(answer = "Paris")
    }
  )
  retriever <- function(query, k) {
    c("Paris is the capital of France.", "Lyon is in France.")
  }
  rag <- rag_module(
    "question, relevant_context -> answer",
    retriever = retriever,
    k = 2L
  )

  result <- run(rag, question = "What is the capital of France?", .llm = llm)

  expect_equal(result$answer, "Paris")
  expect_match(
    prompts[[1]],
    "# Retrieved context\nrelevant_context:",
    fixed = TRUE
  )
  expect_equal(rag$supplied_inputs(), "relevant_context")

  custom_rag <- rag_module(
    "question -> answer",
    context_format = "evidence",
    retriever = retriever,
    k = 2L
  )
  custom_result <- run(
    custom_rag,
    question = "What is the capital of France?",
    .llm = llm,
    .cache = FALSE
  )
  expect_equal(custom_result$answer, "Paris")
  expect_match(prompts[[2]], "# Retrieved context\nevidence:", fixed = TRUE)

  passage <- "[1] Paris is the capital of France."
  matches <- gregexpr(passage, prompts, fixed = TRUE)
  expect_equal(lengths(regmatches(prompts, matches)), c(1L, 1L))
})

test_that("wrappers inherit the inputs a RAG module supplies", {
  local_reset_cache()
  llm <- new_test_chat(chat_structured = function(...) list(answer = "Paris"))
  rag <- rag_module(
    "question, relevant_context -> answer",
    retriever = function(query, k) "Paris is the capital of France."
  )
  wrapped <- best_of_n(rag, N = 2L)

  result <- run(wrapped, question = "Capital of France?", .llm = llm)

  expect_equal(result$answer, "Paris")
  expect_equal(wrapped$supplied_inputs(), "relevant_context")
})

test_that("run() on a Predict subclass skips inputs the module supplies", {
  local_reset_cache()
  prompts <- character()
  llm <- new_test_chat(
    chat_structured = function(prompt, ...) {
      prompts <<- c(prompts, prompt)
      list(answer = "Paris")
    }
  )
  SupplyingPredict <- R6::R6Class(
    "SupplyingPredict",
    inherit = dsprrr:::PredictModule,
    public = list(
      supplied_inputs = function() "relevant_context",
      forward = function(batch, ...) {
        batch$relevant_context <- "Paris is the capital of France."
        super$forward(batch, ...)
      }
    )
  )
  mod <- SupplyingPredict$new(
    signature = signature("question, relevant_context -> answer")
  )

  result <- run(mod, question = "Capital of France?", .llm = llm)

  expect_equal(result$answer, "Paris")
  expect_match(prompts[[1]], "Paris is the capital of France.", fixed = TRUE)
})

test_that("run_dataset() and evaluate() need no column for supplied inputs", {
  local_reset_cache()
  llm <- new_test_chat(chat_structured = function(...) list(answer = "Paris"))
  rag <- rag_module(
    "question, relevant_context -> answer",
    retriever = function(query, k) "Paris is the capital of France."
  )
  data <- tibble::tibble(question = "Capital of France?", answer = "Paris")

  results <- run_dataset(rag, data, .llm = llm)
  expect_equal(results$result[[1]]$answer, "Paris")

  scores <- evaluate(
    rag,
    data,
    metric = metric_exact_match(field = "answer"),
    .llm = llm
  )
  expect_equal(scores$mean_score, 1)
})

test_that("assertion and ensemble wrappers inherit supplied inputs", {
  local_reset_cache()
  llm <- new_test_chat(chat_structured = function(...) list(answer = "Paris"))
  make_rag <- function() {
    rag_module(
      "question, relevant_context -> answer",
      retriever = function(query, k) "Paris is the capital of France."
    )
  }

  checked <- with_assertions(
    make_rag(),
    assertions = list(assert_not_empty("answer"))
  )
  expect_equal(checked$supplied_inputs(), "relevant_context")
  expect_equal(
    run(checked, question = "Capital?", .llm = llm, .cache = FALSE)$answer,
    "Paris"
  )

  voters <- ensemble(list(make_rag(), make_rag()), reduce_fn = reduce_first())
  expect_equal(voters$supplied_inputs(), "relevant_context")
  expect_equal(
    run(voters, question = "Capital?", .llm = llm, .cache = FALSE)$answer,
    "Paris"
  )
})

test_that("pipelines, tools, workflows and vitals tasks leave supplied inputs to the module", {
  local_reset_cache()
  llm <- new_test_chat(chat_structured = function(...) list(answer = "Paris"))
  rag <- rag_module(
    "question, relevant_context -> answer",
    retriever = function(query, k) "Paris is the capital of France."
  )

  shout <- module_fn("answer -> shouted", function(answer) toupper(answer))
  flow <- pipeline(rag, shout)
  input_names <- vapply(flow$signature@inputs, function(x) x$name, "")
  expect_equal(input_names, "question")
  expect_equal(
    run(flow, question = "Capital?", .llm = llm, .cache = FALSE)$shouted,
    "PARIS"
  )

  tool <- as_ellmer_tool(rag, .llm = llm)
  expect_named(tool@arguments@properties, "question")

  data <- tibble::tibble(question = "Capital?", target = "Paris")
  workflow <- validate_workflow(rag, data = data)
  expect_true(workflow$checks$data$passed)

  skip_if_not_installed("vitals")
  expect_no_error(
    as_vitals_task(rag, data, scorer = vitals::detect_includes(), .llm = llm)
  )
})

test_that("RAGModule uses shared caching, rollout_id, multimodal payloads, and truthful NA tokens", {
  local_reset_cache()
  configure_cache(enable = TRUE, enable_memory = TRUE, enable_disk = FALSE)
  clear_cache()

  calls <- 0L
  received_prompts <- list()
  testthat::local_mocked_bindings(
    chat_structured_parts = function(llm, prompt, output_type) {
      calls <<- calls + 1L
      received_prompts[[calls]] <<- prompt
      list(answer = paste0("Paris-", calls))
    },
    .package = "dsprrr"
  )
  llm <- suppressWarnings(ellmer::chat_openai(
    api_key = "dummy-key",
    model = "gpt-4o-mini"
  ))
  rag <- rag_module(
    "question, image -> answer",
    retriever = function(query, k) "Paris is the capital of France."
  )

  # Cache miss then hit on repeat call
  r1 <- rag$forward(list(question = "Capital?"), .llm = llm, trace = FALSE)
  expect_identical(calls, 1L)
  expect_identical(r1$metadata[[1]]$cache, "miss")
  expect_identical(r1$metadata[[1]]$provider_calls, 1L)

  r2 <- rag$forward(list(question = "Capital?"), .llm = llm, trace = FALSE)
  expect_identical(calls, 1L)
  expect_identical(r2$metadata[[1]]$cache, "hit")
  expect_identical(r2$metadata[[1]]$provider_calls, 0L)

  # Different rollout_id bypasses prior cached response
  rag$forward(
    list(question = "Capital?"),
    .llm = llm,
    trace = FALSE,
    rollout_id = "rollout-2"
  )
  expect_identical(calls, 2L)

  # Multimodal Content input is forwarded as a Content list payload
  img <- ellmer::ContentImageRemote(url = "https://example.com/paris.png")
  rag$forward(
    list(question = "What city is this?", image = img),
    .llm = llm,
    trace = FALSE,
    .cache = FALSE
  )
  expect_identical(calls, 3L)
  expect_true(is.list(received_prompts[[3]]))
  expect_true(inherits(received_prompts[[3]][[1]], "ellmer::ContentText"))
  expect_true(inherits(
    received_prompts[[3]][[2]],
    "ellmer::ContentImageRemote"
  ))

  # Truthful NA tokens when assistant turn has unknown token counts
  na_turn <- ellmer::AssistantTurn(
    contents = list(ellmer::ContentText("Paris")),
    tokens = c(NA_integer_, NA_integer_, NA_integer_),
    cost = NA_real_,
    duration = 0.01
  )
  na_llm <- new_test_chat(
    chat_structured = function(...) list(answer = "Paris"),
    turns = list(na_turn),
    model = "mock-rag-model"
  )
  r_na <- rag$forward(
    list(question = "Capital?"),
    .llm = na_llm,
    trace = FALSE,
    .cache = FALSE
  )
  expect_true(is.na(r_na$metadata[[1]]$total_tokens))
})
