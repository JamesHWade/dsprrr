# Test helpers for KNNFewShot

# Deterministic vectorizer that creates embeddings based on text content
# Similar texts will have similar embeddings
fake_vectorizer <- function(texts) {
  # Create deterministic embeddings based on character codes
  embeddings <- t(vapply(
    texts,
    function(text) {
      chars <- utf8ToInt(text)
      # Create a 10-dimensional embedding based on character frequencies
      embedding <- numeric(10)
      for (char in chars) {
        idx <- (char %% 10) + 1
        embedding[idx] <- embedding[idx] + 1
      }
      # Normalize
      norm <- sqrt(sum(embedding^2))
      if (norm > 0) {
        embedding <- embedding / norm
      }
      embedding
    },
    numeric(10)
  ))
  embeddings
}

# Mock LLM for testing
mock_llm <- new_test_chat(
  chat_structured = function(prompt, type, ...) {
    list(answer = "mocked response")
  }
)

test_that("KNNFewShot can be created and validated", {
  tp <- KNNFewShot(k = 3L, vectorizer = fake_vectorizer)
  expect_s3_class(tp, "dsprrr::KNNFewShot")
  expect_s3_class(tp, "dsprrr::Teleprompter")
  expect_equal(tp@k, 3L)
  expect_identical(tp@vectorizer, fake_vectorizer)
  expect_null(tp@input_text)
  expect_true(tp@cache_embeddings)
  expect_false(tp@merge_demos)

  # Custom parameters
  input_fn <- function(x) x$question
  tp_custom <- KNNFewShot(
    k = 5L,
    vectorizer = fake_vectorizer,
    input_text = input_fn,
    cache_embeddings = FALSE,
    merge_demos = TRUE
  )
  expect_equal(tp_custom@k, 5L)
  expect_identical(tp_custom@input_text, input_fn)
  expect_false(tp_custom@cache_embeddings)
  expect_true(tp_custom@merge_demos)
})

test_that("KNNFewShot validates properties", {
  # k must be at least 1
  expect_error(
    KNNFewShot(k = 0L, vectorizer = fake_vectorizer),
    "k must be at least 1"
  )
  expect_error(
    KNNFewShot(k = -1L, vectorizer = fake_vectorizer),
    "k must be at least 1"
  )

  # vectorizer must be a function
  expect_error(
    KNNFewShot(k = 3L, vectorizer = "not a function"),
    "function"
  )

  # input_text must be function or NULL
  expect_error(
    KNNFewShot(k = 3L, vectorizer = fake_vectorizer, input_text = "not a fn"),
    "input_text must be a function"
  )
})

test_that("KNNFewShot compile creates KNNFewShotModule", {
  # Create a simple module
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer the question"
  )
  mod <- module(signature = sig)

  # Create training data
  trainset <- data.frame(
    question = c(
      "What is 2+2?",
      "What is 3+3?",
      "What is 4+4?",
      "What is 5+5?"
    ),
    answer = c("4", "6", "8", "10"),
    stringsAsFactors = FALSE
  )

  # Compile with KNNFewShot
  tp <- KNNFewShot(k = 2L, vectorizer = fake_vectorizer)
  optimized <- compile(mod, tp, trainset)

  expect_s3_class(optimized, "KNNFewShotModule")
  expect_true(inherits(optimized, "Module"))
  expect_true(optimized$config$compiled)
  expect_equal(optimized$config$teleprompter, "KNNFewShot")
  expect_equal(optimized$config$compilation_k, 2L)
  expect_equal(optimized$config$n_train_examples, 4L)
})

test_that("KNNFewShot compile validates inputs", {
  tp <- KNNFewShot(k = 2L, vectorizer = fake_vectorizer)

  # Must be a Module
  expect_error(
    compile("not a module", tp, data.frame(x = 1)),
    "only supports Module objects"
  )

  # Must be a data frame
  sig <- Signature(
    inputs = list(input(name = "x")),
    output_type = ellmer::type_string()
  )
  mod <- module(signature = sig)
  expect_error(
    compile(mod, tp, list(x = 1)),
    "trainset must be a data frame"
  )

  # Empty trainset returns unmodified
  empty_trainset <- data.frame(x = character(), answer = character())
  expect_warning(
    result <- compile(mod, tp, empty_trainset),
    "Empty trainset"
  )
  expect_identical(result, mod)
})

test_that("KNNFewShot selects demos dynamically at runtime", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer"
  )
  mod <- module(signature = sig)

  # Training data with varied questions
  trainset <- data.frame(
    question = c(
      "What is 2+2?",
      "What is 3+3?",
      "What is the capital of France?",
      "What is the capital of Germany?"
    ),
    answer = c("4", "6", "Paris", "Berlin"),
    stringsAsFactors = FALSE
  )

  tp <- KNNFewShot(k = 2L, vectorizer = fake_vectorizer)
  compiled <- compile(mod, tp, trainset)

  # Run with a math question - should get math demos
  result1 <- compiled$forward(
    list(question = "What is 1+1?"),
    .llm = mock_llm
  )

  selection1 <- compiled$last_selection()
  expect_equal(selection1$n_demos, 2)
  expect_setequal(selection1$indices, c(1, 2))
  expect_length(selection1$scores, 2)
  expect_true(all(is.finite(selection1$scores)))

  # Run with a geography question - should get different demos
  result2 <- compiled$forward(
    list(question = "What is the capital of Spain?"),
    .llm = mock_llm
  )

  selection2 <- compiled$last_selection()
  expect_equal(selection2$n_demos, 2)
  expect_setequal(selection2$indices, c(3, 4))
  expect_length(selection2$scores, 2)

  # The wrapped module runs with the selected rows
  demo_answers <- vapply(compiled$module$demos, \(x) x$output, character(1))
  expect_setequal(demo_answers, c("Paris", "Berlin"))

  expect_s3_class(result1, "tbl_df")
  expect_s3_class(result2, "tbl_df")
  expect_equal(length(result1$metadata[[1]]$knn_scores), 2)
})

test_that("KNNFewShot exposes one fresh trace event per evaluation", {
  local_reset_cache()
  mod <- module(signature("question -> answer"))
  llm <- new_test_chat(
    chat_structured = function(...) list(answer = "yes")
  )
  trainset <- data.frame(
    question = c("q1", "q2"),
    answer = c("yes", "yes")
  )
  compiled <- compile(
    mod,
    KNNFewShot(k = 1L, vectorizer = fake_vectorizer),
    trainset
  )
  observed <- list()
  metric <- metric_with_trace(function(prediction, expected, program_trace) {
    observed[[length(observed) + 1L]] <<- program_trace
    as.numeric(identical(prediction$answer, expected$answer))
  })
  data <- data.frame(question = "q1", answer = "yes")

  first <- evaluate(
    compiled,
    data,
    metric,
    .llm = llm,
    .progress = FALSE,
    .cache = FALSE
  )
  second <- evaluate(
    compiled,
    data,
    metric,
    .llm = llm,
    .progress = FALSE,
    .cache = FALSE
  )

  expect_equal(first$mean_score, 1)
  expect_equal(second$mean_score, 1)
  expect_length(observed, 2L)
  expect_identical(
    vapply(observed, function(x) length(x$events), integer(1)),
    c(1L, 1L)
  )
  expect_identical(
    vapply(
      observed,
      function(x) x$events[[1L]]$metadata$batch_index,
      integer(1)
    ),
    c(1L, 1L)
  )
  expect_length(compiled$state$traces, 2L)
})

test_that("KNNFewShot works with batch inputs", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c("Q1", "Q2", "Q3"),
    answer = c("A1", "A2", "A3"),
    stringsAsFactors = FALSE
  )

  tp <- KNNFewShot(k = 2L, vectorizer = fake_vectorizer)
  compiled <- compile(mod, tp, trainset)

  # Batch input as data frame
  batch <- data.frame(
    question = c("Test Q1", "Test Q2"),
    stringsAsFactors = FALSE
  )

  result <- compiled$forward(batch, .llm = mock_llm)

  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 2)

  # Each row should have gotten its own demo selection
  expect_equal(length(compiled$state$demo_selections), 2)
})

test_that("KNNFewShot with custom input_text function", {
  sig <- Signature(
    inputs = list(
      input(name = "context", type = "string"),
      input(name = "question", type = "string")
    ),
    output_type = ellmer::type_string(),
    instructions = "Answer based on context"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    context = c("The sky is blue.", "Grass is green."),
    question = c("What color is sky?", "What color is grass?"),
    answer = c("blue", "green"),
    stringsAsFactors = FALSE
  )

  # Custom input_text that uses both context and question
  custom_input_text <- function(example) {
    paste(example$context, example$question, sep = " | ")
  }

  tp <- KNNFewShot(
    k = 1L,
    vectorizer = fake_vectorizer,
    input_text = custom_input_text
  )
  compiled <- compile(mod, tp, trainset)

  result <- compiled$forward(
    list(context = "The sun is yellow.", question = "What color is sun?"),
    .llm = mock_llm
  )

  expect_s3_class(result, "tbl_df")
  selection <- compiled$last_selection()
  expect_equal(
    selection$query_text,
    "The sun is yellow. | What color is sun?"
  )
})

test_that("KNNFewShot keeps structured inputs in one row", {
  sig <- signature(
    inputs = list(input("tags", "array"), input("record", "object")),
    output_type = ellmer::type_object(answer = ellmer::type_string())
  )
  train <- tibble::tibble(
    tags = list(c("one", "two"), "three"),
    record = list(list(source = "a", id = 1), list(source = "b", id = 2)),
    answer = c("first", "second")
  )
  seen <- list()
  input_text <- function(example) {
    seen[[length(seen) + 1L]] <<- example
    paste(c(example$tags[[1]], example$record[[1]]$source), collapse = " ")
  }
  compiled <- compile(
    module(sig),
    KNNFewShot(k = 1L, vectorizer = fake_vectorizer, input_text = input_text),
    train
  )
  seen <- list()
  query <- list(tags = c("x", "y"), record = list(source = "query", id = 3))
  result <- compiled$forward(query, .llm = mock_llm, .cache = FALSE)
  expect_s3_class(result, "tbl_df")
  expect_length(seen, 1L)
  expect_equal(nrow(seen[[1]]), 1L)
  expect_identical(lapply(seen[[1]], `[[`, 1L), query)
  expect_identical(compiled$last_selection()$query_text, "x y query")

  batch <- train[c("tags", "record")]
  compiled$forward(batch, .llm = mock_llm, .cache = FALSE)
  expect_identical(seen[[2]], batch[1, ])
  expect_identical(seen[[3]], batch[2, ])

  seen <- list()
  single <- run(
    compiled,
    tags = query$tags,
    record = query$record,
    .llm = mock_llm,
    .cache = FALSE
  )
  expect_identical(single, result$output[[1L]])
  expect_identical(lapply(seen[[1]], `[[`, 1L), query)

  results <- run_dataset(
    compiled,
    batch,
    .llm = mock_llm,
    .cache = FALSE,
    .return_format = "structured"
  )
  expect_true(all(is.na(results$.error)))
  expect_identical(seen[[2]], batch[1, ])
  expect_identical(seen[[3]], batch[2, ])

  run(
    compiled,
    tags = character(),
    record = query$record,
    .llm = mock_llm,
    .cache = FALSE
  )
  expect_identical(seen[[4]]$tags[[1]], character())
})

test_that("KNNFewShot rejects expanded scalar inputs before embedding", {
  calls <- 0L
  vectorizer <- function(texts) {
    calls <<- calls + 1L
    fake_vectorizer(texts)
  }
  compiled <- compile(
    module(signature("question -> answer")),
    KNNFewShot(k = 1L, vectorizer = vectorizer),
    data.frame(question = c("Q1", "Q2"), answer = c("A1", "A2"))
  )
  calls <- 0L
  for (value in list(c("Q1", "Q2"), list(question = "Q1"))) {
    expect_error(
      compiled$forward(list(question = value), .llm = mock_llm),
      class = "dsprrr_knn_input_shape_error"
    )
  }
  expect_identical(calls, 0L)
  expect_identical(compiled$state$knn_queries, 0L)
  expect_null(compiled$last_selection())
})

test_that("KNNFewShot merge_demos preserves original demos", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer"
  )
  mod <- module(signature = sig)

  # Add initial demos to module
  mod$demos <- list(
    list(
      inputs = list(question = "Original Q1"),
      output = "Original A1"
    )
  )

  trainset <- data.frame(
    question = c("Train Q1", "Train Q2"),
    answer = c("Train A1", "Train A2"),
    stringsAsFactors = FALSE
  )

  # With merge_demos = TRUE
  tp <- KNNFewShot(k = 1L, vectorizer = fake_vectorizer, merge_demos = TRUE)
  compiled <- compile(mod, tp, trainset)

  result <- compiled$forward(
    list(question = "Test Q"),
    .llm = mock_llm
  )

  selection <- compiled$last_selection()
  # Should have original demo + 1 KNN demo = 2 total
  expect_equal(selection$n_demos, 2)
  demo_outputs <- vapply(compiled$module$demos, \(x) x$output, character(1))
  expect_equal(
    demo_outputs,
    c("Original A1", trainset$answer[selection$indices])
  )
})

test_that("KNNFewShotModule can be deep copied", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c("Q1", "Q2"),
    answer = c("A1", "A2"),
    stringsAsFactors = FALSE
  )

  tp <- KNNFewShot(k = 1L, vectorizer = fake_vectorizer)
  compiled <- compile(mod, tp, trainset)

  # Run once to populate state
  compiled$forward(list(question = "Test"), .llm = mock_llm)

  # Deep copy
  copied <- compiled$deepcopy()

  expect_s3_class(copied, "KNNFewShotModule")
  expect_equal(copied$k, compiled$k)
  expect_equal(copied$config$compiled, TRUE)

  # Modifying copy should not affect original
  copied$state$knn_queries <- 999L
  expect_equal(compiled$state$knn_queries, 1L)
})

test_that("KNNFewShotModule reset clears selection history", {
  sig <- Signature(
    inputs = list(input(name = "question", type = "string")),
    output_type = ellmer::type_string(),
    instructions = "Answer"
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c("Q1", "Q2"),
    answer = c("A1", "A2"),
    stringsAsFactors = FALSE
  )

  tp <- KNNFewShot(k = 1L, vectorizer = fake_vectorizer)
  compiled <- compile(mod, tp, trainset)

  # Run a few times
  compiled$forward(list(question = "Test1"), .llm = mock_llm)
  compiled$forward(list(question = "Test2"), .llm = mock_llm)
  expect_equal(compiled$state$knn_queries, 2L)
  expect_length(compiled$state$demo_selections, 2)

  # Reset
  compiled$reset()
  expect_equal(compiled$state$knn_queries, 0L)
  expect_length(compiled$state$demo_selections, 0)
})

test_that("cosine_similarity computes correctly", {
  # Test vectors
  x <- c(1, 0, 0)
  y <- matrix(
    c(
      1,
      0,
      0, # Same as x, similarity = 1
      0,
      1,
      0, # Orthogonal, similarity = 0
      -1,
      0,
      0 # Opposite, similarity = -1
    ),
    nrow = 3,
    byrow = TRUE
  )

  similarities <- cosine_similarity(x, y)
  expect_equal(similarities[1], 1, tolerance = 1e-10)
  expect_equal(similarities[2], 0, tolerance = 1e-10)
  expect_equal(similarities[3], -1, tolerance = 1e-10)
})

test_that("find_knn_with_scores returns indices in decreasing similarity order", {
  query <- c(1, 0, 0)
  train_embeddings <- matrix(
    c(
      0.9,
      0.1,
      0, # Most similar
      0.5,
      0.5,
      0, # Less similar
      0,
      0,
      1, # Orthogonal
      0.8,
      0.2,
      0 # Second most similar
    ),
    nrow = 4,
    byrow = TRUE
  )

  # Find top 2
  indices <- find_knn_with_scores(query, train_embeddings, 2)$indices
  expect_equal(indices[1], 1) # Most similar
  expect_equal(indices[2], 4) # Second most similar
})

test_that("KNNFewShot handles vectorizer dimension mismatches", {
  bad_vectorizer <- function(texts) {
    # Returns wrong number of rows
    matrix(runif(5 * 10), nrow = 5)
  }

  sig <- Signature(
    inputs = list(input(name = "question")),
    output_type = ellmer::type_string()
  )
  mod <- module(signature = sig)

  trainset <- data.frame(
    question = c("Q1", "Q2", "Q3"),
    answer = c("A1", "A2", "A3"),
    stringsAsFactors = FALSE
  )

  tp <- KNNFewShot(k = 2L, vectorizer = bad_vectorizer)

  expect_error(
    compile(mod, tp, trainset),
    "wrong number of rows",
    class = "dsprrr_embedder_output_error"
  )
})

test_that("KNN validates callback and Embedder rows before caching or ranking", {
  m <- module(signature("q -> answer"))
  data <- data.frame(q = c("a", "b"), answer = c("yes", "no"))
  fit <- function(x) compile(m, KNNFewShot(k = 1L, vectorizer = x), data)
  for (wrap in list(identity, function(f) embedder(f, caching = TRUE))) {
    for (value in list("oops", NaN, Inf)) {
      bad <- wrap(function(x) matrix(value, length(x), 2L))
      expect_error(fit(bad), class = "dsprrr_embedder_output_error")
    }
    wrong <- TRUE
    x <- wrap(function(texts) {
      width <- if (length(texts) == 1L && wrong) 3L else 2L
      matrix(0, length(texts), width)
    })
    model <- fit(x)
    ch <- new_test_chat(chat_structured = function(...) list(answer = "ok"))
    expect_error(
      run(model, q = "new", .llm = ch, .cache = FALSE),
      class = "dsprrr_embedder_output_error"
    )
    wrong <- FALSE
    expect_identical(
      run(model, q = "new", .llm = ch, .cache = FALSE)$answer,
      "ok"
    )
  }
  expect_equal(
    fit(function(x) seq_along(x))$train_embeddings,
    matrix(1:2, ncol = 1)
  )
})
