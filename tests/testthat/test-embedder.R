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
    embedder(toy_fn, dimensions = .Machine$integer.max + 1),
    class = "dsprrr_embedder_config_error"
  )
  expect_error(
    embedder(toy_fn, caching = "yes"),
    class = "dsprrr_embedder_config_error"
  )
  expect_error(
    embedder(toy_fn, normalize = NA),
    class = "dsprrr_embedder_config_error"
  )
  large_batch <- embedder(toy_fn, batch_size = .Machine$integer.max)
  expect_identical(dim(embed(large_batch, "a")), c(1L, 2L))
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
  empty_rows <- embedder(function(texts) {
    matrix(numeric(), nrow = length(texts), ncol = 0L)
  })
  expect_error(
    embed(empty_rows, "a"),
    class = "dsprrr_embedder_output_error"
  )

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

test_that("wrapping an existing Embedder rebuilds its callable with updated args and dimensions", {
  scaled_fn <- function(texts, scale = 1) {
    cbind(a = nchar(texts) * scale, b = rep(scale, length(texts)))
  }

  base_emb <- embedder(scaled_fn, scale = 2)
  wrapped <- embedder(base_emb, scale = 5)
  expect_identical(
    embed(base_emb, c("ab")),
    matrix(c(4, 2), nrow = 1L, dimnames = list(NULL, c("a", "b")))
  )
  expect_identical(
    embed(wrapped, c("ab")),
    matrix(c(10, 5), nrow = 1L, dimnames = list(NULL, c("a", "b")))
  )

  # Provider Embedder wrapper rebuilds its closure with updated dimensions and args
  oai_base <- embedder("openai/text-embedding-3-small", dimensions = 256L)
  oai_wrapped <- embedder(oai_base, dimensions = 512L, api_key = "k2")
  expect_identical(oai_wrapped@dimensions, 512L)
  expect_identical(
    environment(oai_wrapped@fn)$dimensions,
    512L
  )
  expect_identical(
    environment(oai_wrapped@fn)$args$api_key,
    "k2"
  )
})

test_that("embed() rejects mismatched widths without caching rejected rows", {
  call_n <- 0L
  drifting_backend <- function(texts) {
    call_n <<- call_n + 1L
    if (call_n != 2L) {
      matrix(1, nrow = length(texts), ncol = 2L)
    } else {
      matrix(2, nrow = length(texts), ncol = 4L)
    }
  }

  emb <- embedder(drifting_backend, caching = TRUE)
  first <- embed(emb, "cached_text")
  expect_identical(dim(first), c(1L, 2L))

  expect_error(
    embed(emb, c("cached_text", "fresh_text")),
    class = "dsprrr_embedder_output_error"
  )
  result <- embed(emb, c("cached_text", "fresh_text"))
  expect_identical(result, matrix(1, nrow = 2L, ncol = 2L))
  expect_identical(call_n, 3L)
})

test_that("embed() rejects list batches with unequal vector widths before binding", {
  ragged_backend <- function(texts) {
    list(c(1, 2), c(3, 4, 5, 6))
  }

  emb <- embedder(ragged_backend, dimensions = 4L, caching = FALSE)
  expect_error(
    embed(emb, c("first", "second")),
    class = "dsprrr_embedder_output_error"
  )
})
