test_that("embedder() builds custom and provider-spec Embedders and validates inputs", {
  toy_fn <- function(texts) {
    cbind(len = nchar(texts), words = lengths(strsplit(texts, "\\s+")))
  }

  emb <- embedder(toy_fn, batch_size = 2L, normalize = TRUE, dimensions = 2L)
  expect_true(S7::S7_inherits(emb, Embedder))
  expect_identical(emb@provider, "custom")
  expect_identical(emb@model, "custom")
  expect_identical(emb@batch_size, 2L)
  expect_true(emb@caching)
  expect_true(emb@normalize)
  expect_identical(emb@dimensions, 2L)
  expect_invisible(print(emb))

  oai <- embedder("openai/text-embedding-3-small", batch_size = 50L)
  expect_identical(oai@provider, "openai")
  expect_identical(oai@model, "text-embedding-3-small")

  oll <- embedder("ollama:nomic-embed-text")
  expect_identical(oll@provider, "ollama")
  expect_identical(oll@model, "nomic-embed-text")

  bare <- embedder("google_gemini")
  expect_identical(bare@provider, "google_gemini")
  expect_identical(bare@model, "google_gemini")

  expect_error(
    embedder("not_a_provider/model"),
    class = "dsprrr_embedder_config_error"
  )
  expect_error(embedder(""), class = "dsprrr_embedder_config_error")
  expect_error(embedder(123), class = "dsprrr_embedder_config_error")
  expect_error(
    embedder(toy_fn, batch_size = 0L),
    class = "dsprrr_embedder_config_error"
  )
  expect_error(
    embedder(toy_fn, dimensions = -1L),
    class = "dsprrr_embedder_config_error"
  )
  expect_error(
    embedder(toy_fn, "unnamed"),
    class = "dsprrr_embedder_config_error"
  )
})

test_that("embed() handles batching, deduplication, caching, normalization, and empty input", {
  batches_seen <- list()
  backend <- function(texts) {
    batches_seen <<- append(batches_seen, list(texts))
    cbind(a = nchar(texts), b = rep(3, length(texts)))
  }

  emb <- embedder(backend, batch_size = 2L, caching = TRUE, normalize = TRUE)

  # Empty vector returns 0-row numeric matrix without calling backend
  empty_mat <- embed(emb, character(0))
  expect_true(is.matrix(empty_mat))
  expect_identical(nrow(empty_mat), 0L)
  expect_length(batches_seen, 0L)

  # 5 inputs with 3 unique texts -> 2 batches of sizes 2 and 1
  res1 <- embed(emb, c("cat", "horse", "cat", "dog", "horse"))
  expect_true(is.matrix(res1))
  expect_identical(dim(res1), c(5L, 2L))
  expect_length(batches_seen, 2L)
  expect_identical(batches_seen[[1L]], c("cat", "horse"))
  expect_identical(batches_seen[[2L]], "dog")

  # Duplicate rows match identically and all rows are unit L2-normalized
  expect_identical(res1[1L, ], res1[3L, ])
  expect_identical(res1[2L, ], res1[5L, ])
  expect_equal(sqrt(rowSums(res1^2)), rep(1, 5L), tolerance = 1e-12)

  # Second call on already-cached texts makes zero backend calls
  res2 <- embed(emb, c("dog", "cat"))
  expect_length(batches_seen, 2L)
  expect_identical(res2[1L, ], res1[4L, ])
  expect_identical(res2[2L, ], res1[1L, ])

  # Caching disabled re-invokes backend every call
  emb_nocache <- embedder(backend, batch_size = 10L, caching = FALSE)
  embed(emb_nocache, c("alpha", "beta"))
  embed(emb_nocache, c("alpha", "beta"))
  expect_length(batches_seen, 4L)
})

test_that("embed() validates inputs, backend shape, and dimensions", {
  bad_rows <- embedder(function(texts) matrix(1, nrow = 1L, ncol = 2L))
  expect_error(
    embed(bad_rows, c("a", "b")),
    class = "dsprrr_embedder_output_error"
  )

  wrong_dim <- embedder(
    function(texts) matrix(1, nrow = length(texts), ncol = 3L),
    dimensions = 4L
  )
  expect_error(
    embed(wrong_dim, c("a")),
    class = "dsprrr_embedder_output_error"
  )

  expect_error(
    embed(bad_rows, 1:3),
    class = "dsprrr_embedder_input_error"
  )
  expect_error(
    embed(bad_rows, c("a", NA_character_)),
    class = "dsprrr_embedder_input_error"
  )
})

test_that("Embedder integrates with as_vectorizer(), KNNFewShot(), and lifecycle listeners", {
  letter_counts <- function(texts) {
    t(vapply(
      tolower(texts),
      function(x) tabulate(utf8ToInt(x) - 96L, nbins = 26L),
      integer(26)
    ))
  }
  emb <- embedder(letter_counts, batch_size = 2L, normalize = TRUE)

  vec_fn <- as_vectorizer(emb)
  expect_true(is.function(vec_fn))
  expect_identical(dim(vec_fn(c("abc", "xyz"))), c(2L, 26L))

  # Lifecycle events fire on uncached embed calls
  events <- list()
  listener <- lifecycle_listener(function(ev) {
    events <<- append(events, list(ev))
  })
  with_lifecycle_listener(listener, {
    embed(emb, c("fresh text"))
  })
  phases <- vapply(
    events,
    function(e) paste0(e$component_name, ":", e$phase),
    character(1)
  )
  expect_true("embedder:start" %in% phases)
  expect_true("embedder:end" %in% phases)

  # Direct use in KNNFewShot()
  qa <- module(signature("question -> answer"))
  trainset <- data.frame(
    question = c(
      "What is 2 + 2?",
      "Capital of France?",
      "What is 10 / 5?",
      "Capital of Peru?"
    ),
    answer = c("4", "Paris", "2", "Lima"),
    stringsAsFactors = FALSE
  )
  tp <- KNNFewShot(k = 2L, vectorizer = emb)
  compiled <- compile(qa, tp, trainset)
  expect_s3_class(compiled, "KNNFewShotModule")

  chat <- new_test_chat(chat_structured = function(...) list(answer = "Lima"))
  out <- run(
    compiled,
    question = "Capital of Chile?",
    .llm = chat,
    .cache = FALSE
  )
  expect_identical(out, list(answer = "Lima"))
  expect_length(compiled$state$demo_selections, 1L)
})
