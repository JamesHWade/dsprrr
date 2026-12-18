# Regression tests for module-graph optimizer migration (#196)

make_graph_chat <- function(fn) {
  new_test_chat(
    model = "graph-opt-model",
    chat_structured = fn
  )
}

CustomComposite <- R6::R6Class(
  "CustomComposite",
  inherit = dsprrr:::Module,
  public = list(
    extract = NULL,
    answer = NULL,
    initialize = function(extract, answer) {
      super$initialize(
        signature = Signature(
          inputs = extract$signature@inputs,
          output_type = answer$signature@output_type,
          instructions = "Custom two-stage composite"
        )
      )
      self$extract <- extract
      self$answer <- answer
    },
    forward = function(batch, .llm = NULL, trace = TRUE, .cache = NULL, ...) {
      inputs <- if (is.data.frame(batch)) {
        as.list(batch[1L, , drop = FALSE])
      } else {
        batch
      }
      r1 <- self$extract$forward(
        inputs,
        .llm = .llm,
        trace = FALSE,
        .cache = .cache,
        ...
      )
      r2 <- self$answer$forward(
        r1$output[[1L]],
        .llm = .llm,
        trace = FALSE,
        .cache = .cache,
        ...
      )
      tibble::tibble(
        output = r2$output,
        chat = r2$chat,
        metadata = r2$metadata
      )
    },
    graph_children = function() {
      list(extract = self$extract, answer = self$answer)
    },
    set_graph_children = function(children) {
      self$extract <- children$extract
      self$answer <- children$answer
      invisible(self)
    }
  )
)

test_that("FnModule is excluded from named_parameters()", {
  fn_mod <- module_fn("text -> upper", function(text) {
    list(upper = toupper(text))
  })
  pred_mod <- module(signature("text -> sentiment"))
  par_mod <- parallel(helper = fn_mod, model = pred_mod)

  expect_identical(names(named_parameters(par_mod)), "$/modules/model")
})

test_that("BootstrapFewShot jointly compiles ParallelModule, fan-out/fan-in pipelines, wrappers, and custom graph_children()", {
  local_reset_cache()

  # 1. ParallelModule with two PredictModule branches + one FnModule branch
  m_sent <- module(signature("text -> sentiment"))
  m_topic <- module(signature("text -> topic"))
  m_len <- module_fn("text -> n: integer", function(text) {
    list(n = nchar(text))
  })
  par_mod <- parallel(sentiment = m_sent, topic = m_topic, len = m_len)

  par_chat <- make_graph_chat(function(prompt, type, ...) {
    props <- names(type@properties)
    if ("sentiment" %in% props) {
      list(sentiment = "positive")
    } else {
      list(topic = "R")
    }
  })

  train_par <- data.frame(
    text = c("Great R pkg", "Love R tools", "Nice R code"),
    expected = c("positive", "positive", "positive"),
    stringsAsFactors = FALSE
  )
  par_metric <- function(pred, expected) {
    as.numeric(identical(pred$sentiment$sentiment, expected$expected))
  }
  attr(par_metric, "field") <- "expected"

  compiled_par <- compile(
    par_mod,
    BootstrapFewShot(
      metric = par_metric,
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train_par,
    .llm = par_chat
  )

  expect_s3_class(compiled_par, "ParallelModule")
  expect_length(compiled_par$modules$sentiment$demos, 2L)
  expect_length(compiled_par$modules$topic$demos, 2L)
  expect_identical(
    compiled_par$modules$sentiment$demos[[1L]]$output,
    list(sentiment = "positive")
  )
  expect_identical(
    compiled_par$modules$topic$demos[[1L]]$output,
    list(topic = "R")
  )
  # Original untouched
  expect_length(par_mod$modules$sentiment$demos, 0L)
  expect_length(par_mod$modules$topic$demos, 0L)

  # 2. Fan-out/fan-in pipeline: parallel(a, b) %>>% synth
  synth <- module(signature("sentiment, topic -> summary"))
  fan_pipe <- parallel(sentiment = m_sent, topic = m_topic) %>>% synth
  fan_chat <- make_graph_chat(function(prompt, type, ...) {
    props <- names(type@properties)
    if ("sentiment" %in% props) {
      list(sentiment = "positive")
    } else if ("topic" %in% props) {
      list(topic = "R")
    } else {
      list(summary = "positive:R")
    }
  })
  train_fan <- data.frame(
    text = c("a", "b", "c"),
    summary = c("positive:R", "positive:R", "positive:R"),
    stringsAsFactors = FALSE
  )

  compiled_fan <- compile(
    fan_pipe,
    BootstrapFewShot(
      metric = metric_exact_match(field = "summary"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train_fan,
    .llm = fan_chat
  )

  expect_length(compiled_fan$steps[[1L]]@module$modules$sentiment$demos, 2L)
  expect_length(compiled_fan$steps[[1L]]@module$modules$topic$demos, 2L)
  expect_length(compiled_fan$steps[[2L]]@module$demos, 2L)

  # 3. Custom graph_children() composite module
  custom_prog <- CustomComposite$new(
    extract = module(signature("question -> fact")),
    answer = module(signature("fact -> answer"))
  )
  custom_chat <- make_graph_chat(function(prompt, type, ...) {
    props <- names(type@properties)
    if ("fact" %in% props) {
      list(fact = "2+2=4")
    } else {
      list(answer = "4")
    }
  })
  train_custom <- data.frame(
    question = c("q1", "q2", "q3"),
    answer = c("4", "4", "4"),
    stringsAsFactors = FALSE
  )

  compiled_custom <- compile(
    custom_prog,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train_custom,
    .llm = custom_chat
  )
  expect_length(compiled_custom$extract$demos, 2L)
  expect_length(compiled_custom$answer$demos, 2L)
  expect_length(custom_prog$extract$demos, 0L)

  # 4. BestOfNModule wrapper
  wrapped <- best_of_n(
    module(signature("question -> answer")),
    N = 2L,
    reward_fn = function(pred, inputs) as.numeric(identical(pred$answer, "4"))
  )
  compiled_wrapped <- compile(
    wrapped,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train_custom,
    .llm = custom_chat
  )
  expect_length(compiled_wrapped$module$demos, 2L)
  expect_length(wrapped$module$demos, 0L)
})

test_that("BootstrapFewShot respects freeze_modules() on pipelines and single modules", {
  local_reset_cache()

  s1 <- module(signature("question -> draft"))
  s2 <- module(signature("draft -> answer"))
  pipe <- s1 %>>% s2
  freeze_modules(pipe, "$/steps/1")

  chat <- make_graph_chat(function(prompt, type, ...) {
    if ("draft" %in% names(type@properties)) {
      list(draft = "4")
    } else {
      list(answer = "4")
    }
  })
  train <- data.frame(
    question = c("q1", "q2"),
    answer = c("4", "4"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    pipe,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train,
    .llm = chat
  )
  expect_length(compiled$steps[[1L]]@module$demos, 0L)
  expect_length(compiled$steps[[2L]]@module$demos, 2L)

  # Single frozen module does not call teacher
  single <- module(signature("question -> answer"))
  freeze_modules(single, "$")
  calls <- 0L
  fail_chat <- make_graph_chat(function(...) {
    calls <<- calls + 1L
    stop("frozen module must not call teacher")
  })
  compiled_frozen <- NULL
  expect_warning(
    {
      compiled_frozen <- compile(
        single,
        BootstrapFewShot(
          metric = metric_exact_match(field = "answer"),
          max_labeled_demos = 1L,
          max_bootstrapped_demos = 1L
        ),
        train,
        .llm = fail_chat
      )
    },
    "No mutable module"
  )
  expect_identical(calls, 0L)
  expect_s3_class(compiled_frozen, "PredictModule")
  expect_length(compiled_frozen$demos, 0L)
})

test_that("COPRO coordinate-ascends composite graphs and respects freeze_modules()", {
  local_reset_cache()

  s1 <- module(signature("question -> draft", instructions = "initial-1"))
  s2 <- module(signature("draft -> answer", instructions = "initial-2"))
  pipe <- s1 %>>% s2
  freeze_modules(pipe, "$/steps/1")

  task_chat <- make_graph_chat(function(prompt, type, ...) {
    if ("draft" %in% names(type@properties)) {
      list(draft = "intermediate")
    } else if (grepl("BETTER_STEP2", prompt, fixed = TRUE)) {
      list(answer = "4")
    } else {
      list(answer = "wrong")
    }
  })
  prompt_chat <- new_test_chat(
    chat = function(...) "BETTER_STEP2: output the exact answer"
  )
  train <- data.frame(
    question = c("2+2?", "3+1?"),
    answer = c("4", "4"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    pipe,
    COPRO(
      metric = metric_exact_match(field = "answer"),
      breadth = 1L,
      depth = 1L,
      prompt_model = prompt_chat,
      seed = 1L
    ),
    train,
    .llm = task_chat
  )

  expect_identical(
    compiled$steps[[1L]]@module$signature@instructions,
    "initial-1"
  )
  expect_match(
    compiled$steps[[2L]]@module$signature@instructions,
    "BETTER_STEP2",
    fixed = TRUE
  )
  expect_equal(optimization_result(compiled)$best_score, 1)
  expect_identical(
    optimization_result(compiled)$extensions$copro$target_paths,
    "$/steps/2"
  )
  # Original untouched
  expect_identical(pipe$steps[[2L]]@module$signature@instructions, "initial-2")

  # Fully frozen graph skips all provider calls
  freeze_modules(pipe, "$/steps/2")
  provider_calls <- 0L
  guard_chat <- make_graph_chat(function(...) {
    provider_calls <<- provider_calls + 1L
    stop("should not be called")
  })
  frozen_res <- NULL
  expect_warning(
    {
      frozen_res <- compile(
        pipe,
        COPRO(
          metric = metric_exact_match(field = "answer"),
          breadth = 1L,
          depth = 1L,
          prompt_model = prompt_chat
        ),
        train,
        .llm = guard_chat
      )
    },
    "frozen or protected"
  )
  expect_identical(provider_calls, 0L)
  expect_s3_class(frozen_res, "PipelineModule")
  expect_identical(
    optimization_result(frozen_res)$stop_reason,
    "no_mutable_parameters"
  )
})

test_that("SIMBA optimizes composite graphs, propagates variability temperature, and respects freeze_modules()", {
  local_reset_cache()

  b1 <- module(signature("text -> sentiment", instructions = "init-sent"))
  b2 <- module(signature("text -> summary", instructions = "init-sum"))
  par_mod <- parallel(sentiment = b1, summary = b2)
  freeze_modules(par_mod, "$/modules/summary")

  task_chat <- make_graph_chat(function(prompt, type, ...) {
    if ("sentiment" %in% names(type@properties)) {
      if (grepl("RULE_POS", prompt, fixed = TRUE)) {
        list(sentiment = "positive")
      } else {
        list(sentiment = "negative")
      }
    } else {
      list(summary = "ok")
    }
  })
  prompt_chat <- new_test_chat(
    chat = function(...) "RULE_POS: classify positive texts accurately"
  )
  train <- data.frame(
    text = c("great", "awesome"),
    sentiment = c("positive", "positive"),
    summary = c("ok", "ok"),
    stringsAsFactors = FALSE
  )
  par_metric <- function(pred, expected) {
    as.numeric(identical(pred$sentiment$sentiment, expected$sentiment))
  }
  attr(par_metric, "field") <- "sentiment"

  compiled <- compile(
    par_mod,
    SIMBA(
      metric = par_metric,
      bsize = 2L,
      num_candidates = 1L,
      max_steps = 1L,
      max_demos = 1L,
      prompt_model = prompt_chat,
      variability_temperature = 0.7,
      seed = 42L
    ),
    train,
    .llm = task_chat
  )

  expect_match(
    compiled$modules$sentiment$signature@instructions,
    "RULE_POS",
    fixed = TRUE
  )
  expect_length(compiled$modules$sentiment$demos, 1L)
  # Frozen branch untouched
  expect_identical(compiled$modules$summary$signature@instructions, "init-sum")
  expect_length(compiled$modules$summary$demos, 0L)
  expect_equal(optimization_result(compiled)$best_score, 1)
  expect_identical(
    optimization_result(compiled)$extensions$simba$target_paths,
    "$/modules/sentiment"
  )
})

test_that("LabeledFewShot labels compatible composites, respects freeze_modules(), and rejects mismatched graphs", {
  local_reset_cache()

  # 1. Wrapper BestOfNModule
  m <- module(signature("text -> sentiment"))
  wrapped <- best_of_n(m, N = 2L)
  train <- data.frame(
    text = c("good", "bad", "great"),
    sentiment = c("pos", "neg", "pos"),
    stringsAsFactors = FALSE
  )

  compiled_wrap <- compile(
    wrapped,
    LabeledFewShot(k = 2L, sample = FALSE),
    train
  )
  expect_length(compiled_wrap$module$demos, 2L)
  expect_length(wrapped$module$demos, 0L)

  # 2. Ensemble with one frozen member
  e1 <- module(signature("text -> sentiment"))
  e2 <- module(signature("text -> sentiment"))
  ens <- ensemble(list(e1, e2))
  freeze_modules(ens, "$/modules/1")

  compiled_ens <- compile(ens, LabeledFewShot(k = 2L, sample = FALSE), train)
  expect_length(compiled_ens$modules[[1L]]$demos, 0L)
  expect_length(compiled_ens$modules[[2L]]$demos, 2L)

  # 3. Compatible ParallelModule with columns matching both branches
  p_sent <- module(signature("text -> sentiment"))
  p_sum <- module(signature("text -> summary"))
  par_mod <- parallel(sent = p_sent, sum = p_sum)
  train_par <- data.frame(
    text = c("good", "bad"),
    sentiment = c("pos", "neg"),
    summary = c("short-g", "short-b"),
    stringsAsFactors = FALSE
  )
  compiled_par <- compile(
    par_mod,
    LabeledFewShot(k = 2L, sample = FALSE),
    train_par
  )
  expect_length(compiled_par$modules$sent$demos, 2L)
  expect_length(compiled_par$modules$sum$demos, 2L)
  expect_identical(
    compiled_par$modules$sent$demos[[1L]]$output,
    "pos"
  )
  expect_identical(
    compiled_par$modules$sum$demos[[1L]]$output,
    "short-g"
  )

  # 4. Multi-step pipeline with intermediate fields is rejected cleanly
  pipe <- module(signature("question -> draft")) %>>%
    module(signature("draft -> answer"))
  expect_error(
    compile(
      pipe,
      LabeledFewShot(k = 1L),
      data.frame(question = "q", answer = "a")
    ),
    class = "dsprrr_labeled_graph_unsupported"
  )
})

test_that("GridSearchTeleprompter and optimize_grid() operate cleanly on composites without mutating originals", {
  local_reset_cache()

  m <- module(signature("text -> sentiment", instructions = "base"))
  wrapped <- best_of_n(m, N = 2L)

  chat <- make_graph_chat(function(prompt, type, ...) {
    if (grepl("SHARP", prompt, fixed = TRUE)) {
      list(sentiment = "pos")
    } else {
      list(sentiment = "neg")
    }
  })

  train <- data.frame(
    text = c("a", "b", "c", "d"),
    sentiment = c("pos", "pos", "pos", "pos"),
    stringsAsFactors = FALSE
  )
  variants <- data.frame(
    id = c("v1", "v2"),
    instructions = c("dull", "SHARP"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    wrapped,
    GridSearchTeleprompter(
      metric = metric_exact_match(field = "sentiment"),
      variants = variants,
      k = 1L,
      verbose = FALSE,
      seed = 1L
    ),
    train,
    .llm = chat
  )

  expect_s3_class(compiled, "BestOfNModule")
  expect_identical(compiled$module$signature@instructions, "SHARP")
  expect_length(compiled$module$demos, 1L)
  # Original module and wrapper untouched
  expect_identical(wrapped$module$signature@instructions, "base")
  expect_length(wrapped$module$demos, 0L)
  expect_equal(optimization_result(compiled)$best_score, 1)
})

test_that("grid search tunes wrapper settings while protecting the inner predictor", {
  local_reset_cache()
  data <- data.frame(question = "2+2?", answer = "4")
  chat <- make_graph_chat(function(prompt, type, ...) {
    if ("reasoning" %in% names(type@properties)) {
      list(reasoning = "step", answer = "4")
    } else {
      list(answer = "4")
    }
  })
  search <- function(program, variants) {
    compile(
      program,
      GridSearchTeleprompter(
        metric = metric_exact_match(field = "answer"),
        variants = variants,
        k = 0L,
        verbose = FALSE
      ),
      data,
      valset = data,
      .llm = chat
    )
  }

  frozen <- multi_chain_comparison("question -> answer", M = 2L)
  freeze_modules(frozen, "$/inner_module")
  grid <- data.frame(id = "three", M = 3L)
  result <- search(frozen, grid)
  expect_identical(result$M, 3L)
  expect_identical(frozen$M, 2L)
  expect_identical(optimization_result(result)$stop_reason, "completed")

  compiled <- multi_chain_comparison("question -> answer", M = 2L)
  compiled$inner_module$config$compiled <- TRUE
  runtime <- search(compiled, data.frame(id = "short", max_tokens = 64L))
  expect_identical(runtime$config$params$max_tokens, 64L)
  expect_null(runtime$inner_module$config$params$max_tokens)
  expect_null(compiled$config$params$max_tokens)

  expect_warning(
    search(frozen, data.frame(id = "leaf", instructions = "protected")),
    "frozen or protected"
  )
  freeze_modules(frozen, "$")
  expect_warning(unchanged <- search(frozen, grid), "frozen or protected")
  expect_identical(
    optimization_result(unchanged)$stop_reason,
    "no_mutable_parameters"
  )
})

test_that("GridSearchTeleprompter preserves per-target instructions in composites", {
  local_reset_cache()

  make_pipeline <- function() {
    module(signature("question -> draft", instructions = "first")) %>>%
      module(signature("draft -> answer", instructions = "second"))
  }
  train <- data.frame(question = "q", answer = "answer")
  chat <- make_graph_chat(function(prompt, type, ...) {
    if ("draft" %in% names(type@properties)) {
      list(draft = "draft")
    } else {
      list(answer = "answer")
    }
  })
  compile_grid <- function(variants, program = make_pipeline()) {
    compile(
      program,
      GridSearchTeleprompter(
        metric = metric_exact_match(field = "answer"),
        variants = variants,
        k = 0L,
        verbose = FALSE
      ),
      train,
      valset = train,
      .llm = chat
    )
  }
  instructions <- function(program) {
    vapply(
      program$steps,
      \(step) step@module$signature@instructions,
      character(1),
      USE.NAMES = FALSE
    )
  }

  sampling <- compile_grid(data.frame(
    id = c("cool", "warm"),
    temperature = c(0.1, 0.9)
  ))
  expect_identical(instructions(sampling), c("first", "second"))
  expect_named(sampling$config$all_scores, c("cool", "warm"))
  expect_identical(nrow(sampling$state$trials), 2L)
  kept <- compile_grid(data.frame(id = "keep", instructions = NA_character_))
  expect_identical(instructions(kept), c("first", "second"))
  explicit <- compile_grid(data.frame(id = "replace", instructions = "new"))
  expect_identical(instructions(explicit), c("new", "new"))

  suffix <- data.frame(id = "suffix", instructions_suffix = "briefly")
  expect_identical(
    instructions(compile_grid(suffix)),
    c("first briefly", "second briefly")
  )
  frozen <- make_pipeline()
  freeze_modules(frozen, "$/steps/1")
  compiled <- make_pipeline()
  compiled$steps[[1L]]@module$config$compiled <- TRUE
  for (protected in list(frozen, compiled)) {
    expect_identical(
      instructions(compile_grid(suffix, protected)),
      c("first", "second briefly")
    )
  }

  single <- compile_grid(
    data.frame(id = "keep", instructions_suffix = NA_character_),
    module(signature("question -> answer", instructions = "single"))
  )
  expect_identical(single$signature@instructions, "single")
})

test_that("KNNFewShot dynamically labels compatible composites, respects freeze_modules(), and rejects mismatched pipelines", {
  local_reset_cache()

  toy_vec <- function(texts) {
    cbind(
      as.numeric(grepl("cat", texts, fixed = TRUE)),
      as.numeric(grepl("dog", texts, fixed = TRUE))
    )
  }

  # 1. Compatible wrapper BestOfNModule
  m <- module(signature("text -> animal"))
  wrapped <- best_of_n(m, N = 1L)
  train <- data.frame(
    text = c("a cat purrs", "a dog barks"),
    animal = c("cat", "dog"),
    stringsAsFactors = FALSE
  )
  knn_wrap <- compile(wrapped, KNNFewShot(k = 1L, vectorizer = toy_vec), train)

  seen_prompt <- NULL
  chat <- make_graph_chat(function(prompt, type, ...) {
    seen_prompt <<- prompt
    list(animal = "cat")
  })
  res <- run(knn_wrap, text = "my cat sleeps", .llm = chat, .cache = FALSE)
  expect_identical(res$animal, "cat")
  expect_length(knn_wrap$module$module$demos, 1L)
  expect_identical(
    knn_wrap$module$module$demos[[1L]]$inputs$text,
    "a cat purrs"
  )
  expect_match(seen_prompt, "a cat purrs", fixed = TRUE)

  # 2. Ensemble with frozen first member only updates unfrozen second member
  e1 <- module(signature("text -> animal"))
  e2 <- module(signature("text -> animal"))
  ens <- ensemble(list(e1, e2))
  freeze_modules(ens, "$/modules/1")

  knn_ens <- compile(ens, KNNFewShot(k = 1L, vectorizer = toy_vec), train)
  run(knn_ens, text = "my dog runs", .llm = chat, .cache = FALSE)
  expect_length(knn_ens$module$modules[[1L]]$demos, 0L)
  expect_length(knn_ens$module$modules[[2L]]$demos, 1L)
  expect_identical(
    knn_ens$module$modules[[2L]]$demos[[1L]]$inputs$text,
    "a dog barks"
  )

  # 3. Incompatible multi-step pipeline is rejected before vectorization
  vec_calls <- 0L
  pipe <- module(signature("question -> draft")) %>>%
    module(signature("draft -> answer"))
  expect_error(
    compile(
      pipe,
      KNNFewShot(
        k = 1L,
        vectorizer = function(x) {
          vec_calls <<- vec_calls + 1L
          toy_vec(x)
        }
      ),
      data.frame(question = "q", answer = "a")
    ),
    class = "dsprrr_knn_graph_unsupported"
  )
  expect_identical(vec_calls, 0L)
})

test_that("recompiling a compiled composite preserves independently compiled child boundaries", {
  local_reset_cache()

  s1 <- module(signature("question -> draft", instructions = "locked-step1"))
  s1_compiled <- compile(
    s1,
    LabeledFewShot(k = 1L, sample = FALSE),
    data.frame(question = "q0", draft = "d0", stringsAsFactors = FALSE)
  )
  s2 <- module(signature("draft -> answer", instructions = "init-step2"))
  pipe <- s1_compiled %>>% s2

  # Mark the composite root itself as compiled (as after a prior compile stage)
  pipe$config$compiled <- TRUE

  task_chat <- make_graph_chat(function(prompt, type, ...) {
    if ("draft" %in% names(type@properties)) {
      list(draft = "d0")
    } else if (grepl("IMPROVED_S2", prompt, fixed = TRUE)) {
      list(answer = "4")
    } else {
      list(answer = "wrong")
    }
  })
  prompt_chat <- new_test_chat(
    chat = function(...) "IMPROVED_S2: output exact answer"
  )
  train <- data.frame(
    question = c("2+2?", "3+1?"),
    answer = c("4", "4"),
    stringsAsFactors = FALSE
  )

  recompiled <- suppressWarnings(compile(
    pipe,
    COPRO(
      metric = metric_exact_match(field = "answer"),
      breadth = 1L,
      depth = 1L,
      prompt_model = prompt_chat,
      seed = 1L
    ),
    train,
    .llm = task_chat
  ))

  # Independently compiled child s1 stays protected; unfrozen/uncompiled s2 improves
  expect_identical(
    recompiled$steps[[1L]]@module$signature@instructions,
    "locked-step1"
  )
  expect_match(
    recompiled$steps[[2L]]@module$signature@instructions,
    "IMPROVED_S2",
    fixed = TRUE
  )
  expect_identical(
    optimization_result(recompiled)$extensions$copro$target_paths,
    "$/steps/2"
  )
})

test_that("BootstrapFewShot captures predictor traces across attempt_temperature wrapper copies", {
  local_reset_cache()

  m <- module(signature("question -> answer"))
  wrapped <- best_of_n(
    m,
    N = 2L,
    reward_fn = function(pred, inputs) as.numeric(identical(pred$answer, "4")),
    attempt_temperature = c(0.1, 0.7)
  )
  chat <- make_graph_chat(function(prompt, type, ...) list(answer = "4"))
  train <- data.frame(
    question = c("2+2?", "3+1?", "4+0?"),
    answer = c("4", "4", "4"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    wrapped,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train,
    .llm = chat
  )

  expect_length(compiled$module$demos, 2L)
  expect_identical(compiled$module$demos[[1L]]$output, list(answer = "4"))
  expect_null(compiled$module$config$.bootstrap_trace_tag)
  expect_null(wrapped$module$config$.bootstrap_trace_tag)
})

test_that("BootstrapFewShot harvests traces from the winning attempt of nested BestOfN wrappers", {
  local_reset_cache()

  # Nested BestOfN wrapping a two-stage pipeline, inside an outer pipeline:
  # attempt 1 scores 0.9 (< threshold 1.0, so attempt 2 also runs!) and wins;
  # attempt 2 scores 0.1 with wrong intermediate draft & output.
  inner_pipe <- module(signature("question -> draft")) %>>%
    module(signature("draft -> mid"))
  wrapped_inner <- best_of_n(
    inner_pipe,
    N = 2L,
    threshold = 1.0,
    reward_fn = function(pred, inputs) {
      if (identical(pred$mid, "WIN_MID")) 0.9 else 0.1
    }
  )
  outer_pipe <- wrapped_inner %>>% module(signature("mid -> answer"))

  attempt_calls <- 0L
  chat <- make_graph_chat(function(prompt, type, ...) {
    props <- names(type@properties)
    if ("draft" %in% props) {
      attempt_calls <<- attempt_calls + 1L
      if (attempt_calls %% 2L == 1L) {
        list(draft = "WIN_DRAFT")
      } else {
        list(draft = "LOSE_DRAFT")
      }
    } else if ("mid" %in% props) {
      if (grepl("WIN_DRAFT", prompt, fixed = TRUE)) {
        list(mid = "WIN_MID")
      } else {
        list(mid = "LOSE_MID")
      }
    } else {
      if (grepl("WIN_MID", prompt, fixed = TRUE)) {
        list(answer = "4")
      } else {
        list(answer = "wrong")
      }
    }
  })

  train <- data.frame(
    question = c("2+2?", "3+1?"),
    answer = c("4", "4"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    outer_pipe,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 1L,
      seed = 42L
    ),
    train,
    .llm = chat
  )

  inner_compiled <- compiled$steps[[1L]]@module$module
  expect_length(inner_compiled$steps[[1L]]@module$demos, 1L)
  expect_length(inner_compiled$steps[[2L]]@module$demos, 1L)
  expect_length(compiled$steps[[2L]]@module$demos, 1L)
  expect_identical(
    inner_compiled$steps[[1L]]@module$demos[[1L]]$output,
    list(draft = "WIN_DRAFT")
  )
  expect_identical(
    inner_compiled$steps[[2L]]@module$demos[[1L]]$inputs$draft,
    "WIN_DRAFT"
  )
  expect_identical(
    inner_compiled$steps[[2L]]@module$demos[[1L]]$output,
    list(mid = "WIN_MID")
  )
  expect_identical(
    compiled$steps[[2L]]@module$demos[[1L]]$inputs$mid,
    "WIN_MID"
  )
})

test_that("BootstrapFewShot keeps bootstrap rows available for targets without labeled demos", {
  local_reset_cache()

  m_sent <- module(signature("text -> sentiment"))
  m_topic <- module(signature("text -> topic"))
  par_mod <- parallel(sentiment = m_sent, topic = m_topic)

  chat <- make_graph_chat(function(prompt, type, ...) {
    if ("sentiment" %in% names(type@properties)) {
      list(sentiment = "positive")
    } else {
      list(topic = "R")
    }
  })

  # Only sentiment matches trainset columns; topic cannot be directly labeled.
  # Even though max_labeled_demos >= nrow(train), topic must still bootstrap!
  train <- data.frame(
    text = c("Great R pkg", "Love R tools", "Nice R code"),
    sentiment = c("positive", "positive", "positive"),
    stringsAsFactors = FALSE
  )
  par_metric <- function(pred, expected) {
    as.numeric(identical(pred$sentiment$sentiment, expected$sentiment))
  }
  attr(par_metric, "field") <- "sentiment"

  compiled <- compile(
    par_mod,
    BootstrapFewShot(
      metric = par_metric,
      max_labeled_demos = 16L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train,
    .llm = chat
  )

  # Sentiment got its 3 labeled demos without duplicating those rows as bootstrapped
  expect_length(compiled$modules$sentiment$demos, 3L)
  expect_true(all(vapply(
    compiled$modules$sentiment$demos,
    function(d) identical(d$source, "labeled"),
    logical(1)
  )))
  # Topic had 0 labeled demos and still received 2 bootstrapped demos!
  expect_length(compiled$modules$topic$demos, 2L)
  expect_true(all(vapply(
    compiled$modules$topic$demos,
    function(d) identical(d$source, "bootstrapped"),
    logical(1)
  )))
})

test_that("optimize_grid applies wrapper params to nested wrappers and keeps MultiChain temperature on wrapper", {
  local_reset_cache()

  # 1. Nested BestOfN wrappers inside an EnsembleModule
  m1 <- module(signature("text -> label"))
  m2 <- module(signature("text -> label"))
  w1 <- best_of_n(m1, N = 1L, threshold = 0.5)
  w2 <- best_of_n(m2, N = 1L, threshold = 0.5)
  ens <- ensemble(list(w1, w2))
  freeze_modules(ens, "$/modules/1")

  chat <- make_graph_chat(function(prompt, type, ...) list(label = "ok"))
  df <- data.frame(text = "hi", label = "ok", stringsAsFactors = FALSE)

  optimize_grid(
    ens,
    data = df,
    metric = metric_exact_match(field = "label"),
    grid = data.frame(
      N = c(2L, 3L),
      threshold = c(0.6, 0.9),
      instructions = c("a", "b"),
      stringsAsFactors = FALSE
    ),
    .llm = chat,
    control = list(progress = FALSE, evaluation_progress = FALSE)
  )

  # Frozen nested wrapper w1 stays unchanged; unfrozen nested wrapper w2 updates
  expect_identical(ens$modules[[1L]]$N, 1L)
  expect_identical(ens$modules[[2L]]$N, 2L)
  expect_identical(ens$modules[[2L]]$threshold, 0.6)
  expect_identical(ens$modules[[2L]]$module$signature@instructions, "a")

  # 2. MultiChainComparisonModule keeps temperature on wrapper
  mc <- multi_chain_comparison("question -> answer", M = 2L, temperature = 0.7)
  mc_chat <- make_graph_chat(function(prompt, type, ...) {
    if ("reasoning" %in% names(type@properties)) {
      list(reasoning = "step", answer = "4")
    } else {
      list(answer = "4")
    }
  })
  mc_df <- data.frame(question = "2+2?", answer = "4", stringsAsFactors = FALSE)
  optimize_grid(
    mc,
    data = mc_df,
    metric = metric_exact_match(field = "answer"),
    grid = data.frame(
      M = c(2L, 3L),
      temperature = c(0.2, 0.8),
      stringsAsFactors = FALSE
    ),
    .llm = mc_chat,
    control = list(progress = FALSE, evaluation_progress = FALSE)
  )
  expect_identical(mc$M, 2L)
  expect_identical(mc$temperature, 0.2)
  expect_identical(mc$config$params$temperature, 0.2)
  expect_null(mc$inner_module$config$params$temperature)

  # 3. MultiChainComparisonModule applies non-temperature runtime params to
  #    wrapper config (used by run_comparison()) without bypassing frozen inner
  mc_runtime <- multi_chain_comparison("question -> answer", M = 2L)
  optimize_grid(
    mc_runtime,
    data = mc_df,
    metric = metric_exact_match(field = "answer"),
    grid = data.frame(
      max_tokens = c(64L, 128L),
      top_p = c(0.8, 0.95)
    ),
    .llm = mc_chat,
    control = list(progress = FALSE, evaluation_progress = FALSE)
  )
  expect_identical(mc_runtime$config$params$max_tokens, 64L)
  expect_identical(mc_runtime$config$max_tokens, 64L)
  expect_identical(mc_runtime$config$params$top_p, 0.8)
  expect_identical(mc_runtime$inner_module$config$params$max_tokens, 64L)
  expect_identical(mc_runtime$inner_module$config$params$top_p, 0.8)

  mc_frozen <- multi_chain_comparison("question -> answer", M = 2L)
  freeze_modules(mc_frozen, "$/inner_module")
  optimize_grid(
    mc_frozen,
    data = mc_df,
    metric = metric_exact_match(field = "answer"),
    grid = data.frame(
      max_tokens = c(64L, 128L)
    ),
    .llm = mc_chat,
    control = list(progress = FALSE, evaluation_progress = FALSE)
  )
  expect_identical(mc_frozen$config$params$max_tokens, 64L)
  expect_null(mc_frozen$inner_module$config$params$max_tokens)
})

test_that("BootstrapFewShot captures ReactModule traces inside mixed nested pipelines", {
  local_reset_cache()

  # Direct ReactModule step followed by a wrapped PredictModule step
  react_step <- react("question -> draft", tools = list())
  wrapped_step <- best_of_n(
    module(signature("draft -> answer")),
    N = 1L
  )
  mixed_pipe <- react_step %>>% wrapped_step

  chat <- new_test_chat(
    model = "react-mix",
    chat = function(prompt, ...) {
      '{"draft":"4"}'
    },
    chat_structured = function(prompt, type, ...) {
      if ("draft" %in% names(type@properties)) {
        list(draft = "4")
      } else {
        list(answer = "4")
      }
    }
  )
  train <- data.frame(
    question = c("2+2?", "3+1?"),
    answer = c("4", "4"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    mixed_pipe,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 2L,
      seed = 42L
    ),
    train,
    .llm = chat
  )

  expect_length(compiled$steps[[1L]]@module$demos, 2L)
  expect_length(compiled$steps[[2L]]@module$module$demos, 2L)
  expect_identical(
    compiled$steps[[1L]]@module$demos[[1L]]$output,
    list(draft = "4")
  )
  expect_identical(
    compiled$steps[[2L]]@module$module$demos[[1L]]$output,
    list(answer = "4")
  )
})

test_that("BootstrapFewShot harvests the selected AssertModule attempt on warn fallback", {
  local_reset_cache()

  # Attempt 1 fails 1 hard assertion ("must contain EX"), attempt 2 fails BOTH
  # hard assertions. AssertModule(on_failure = "warn") selects attempt 1 ("4"),
  # so BootstrapFewShot must harvest attempt 1 rather than attempt 2 ("bad").
  base_mod <- module(signature("question -> answer"))
  asserted <- with_assertions(
    base_mod,
    assertions = assertion_set(
      assert_contains("EX", field = "answer"),
      assert_contains("4", field = "answer")
    ),
    max_retries = 1L,
    on_failure = "warn"
  )

  attempt_calls <- 0L
  chat <- make_graph_chat(function(prompt, type, ...) {
    attempt_calls <<- attempt_calls + 1L
    if (attempt_calls %% 2L == 1L) {
      list(answer = "4")
    } else {
      list(answer = "bad")
    }
  })

  train <- data.frame(
    question = "2+2?",
    answer = "4",
    stringsAsFactors = FALSE
  )

  compiled <- suppressWarnings(compile(
    asserted,
    BootstrapFewShot(
      metric = metric_exact_match(field = "answer"),
      max_labeled_demos = 0L,
      max_bootstrapped_demos = 1L,
      seed = 42L
    ),
    train,
    .llm = chat
  ))

  expect_length(compiled$module$demos, 1L)
  expect_identical(compiled$module$demos[[1L]]$output, list(answer = "4"))
})

test_that("KNNFewShot per-target demo pools and original demos survive artifact round trips", {
  local_reset_cache()

  sent <- module(signature("text -> sentiment"))
  sent$demos <- list(list(
    inputs = list(text = "seed"),
    output = list(sentiment = "neutral")
  ))
  summ <- module(signature("text -> summary"))
  summ$demos <- list(list(
    inputs = list(text = "seed"),
    output = list(summary = "seed summary")
  ))
  par_mod <- parallel(sentiment = sent, summary = summ)

  vec_fn <- function(texts) {
    do.call(
      rbind,
      lapply(texts, function(t) {
        if (grepl("great", t, fixed = TRUE)) c(1, 0) else c(0, 1)
      })
    )
  }
  input_fn <- function(example) as.character(example$text)

  train <- data.frame(
    text = c("great day", "bad rain"),
    sentiment = c("pos", "neg"),
    summary = c("sunny", "stormy"),
    stringsAsFactors = FALSE
  )

  compiled <- compile(
    par_mod,
    KNNFewShot(
      k = 1L,
      vectorizer = vec_fn,
      input_text = input_fn,
      merge_demos = TRUE
    ),
    train
  )

  # Execute once before saving so branch $demos are already mutated with dynamic
  # demos; reloading must still preserve true target_original_demos.
  chat <- make_graph_chat(function(prompt, type, ...) {
    if ("sentiment" %in% names(type@properties)) {
      list(sentiment = "pos")
    } else {
      list(summary = "sunny")
    }
  })
  run(compiled, text = "great morning", .llm = chat, .cache = FALSE)

  reg <- list(vec = vec_fn, txt = input_fn)
  path <- withr::local_tempfile(fileext = ".rds")
  save_program(compiled, path, registry = reg)
  reloaded <- load_program(path, registry = reg)

  expect_identical(
    reloaded$target_paths,
    c("$/modules/sentiment", "$/modules/summary")
  )
  expect_identical(
    reloaded$target_trainset_demos[["$/modules/sentiment"]][[1L]]$output,
    "pos"
  )
  expect_identical(
    reloaded$target_trainset_demos[["$/modules/summary"]][[1L]]$output,
    "sunny"
  )
  expect_length(reloaded$target_original_demos[["$/modules/sentiment"]], 1L)
  expect_length(reloaded$target_original_demos[["$/modules/summary"]], 1L)

  # Running the reloaded program selects each branch's own schema demos and
  # merges with each branch's true original demo (2 demos total, not 3)
  run(reloaded, text = "bad storm", .llm = chat, .cache = FALSE)
  expect_length(reloaded$module$modules$sentiment$demos, 2L)
  expect_identical(
    reloaded$module$modules$sentiment$demos[[1L]]$output,
    list(sentiment = "neutral")
  )
  expect_identical(
    reloaded$module$modules$sentiment$demos[[2L]]$output,
    "neg"
  )
  expect_length(reloaded$module$modules$summary$demos, 2L)
  expect_identical(
    reloaded$module$modules$summary$demos[[1L]]$output,
    list(summary = "seed summary")
  )
  expect_identical(
    reloaded$module$modules$summary$demos[[2L]]$output,
    "stormy"
  )

  # Malformed per-target pool length is rejected on load
  bad_artifact <- readRDS(path)
  bad_artifact$graph$nodes[["$"]]$fields$target_trainset_demos[[
    "$/modules/summary"
  ]] <- list()
  bad_artifact$integrity <- dsprrr:::artifact_integrity(bad_artifact)
  bad_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(bad_artifact, bad_path)
  expect_error(
    load_program(bad_path, registry = reg),
    class = "dsprrr_artifact_malformed"
  )

  # Legacy 7-field KNN artifacts remain backward-compatible
  single <- compile(
    module(signature("text -> sentiment")),
    KNNFewShot(k = 1L, vectorizer = vec_fn, input_text = input_fn),
    train[, c("text", "sentiment")]
  )
  single_path <- withr::local_tempfile(fileext = ".rds")
  save_program(single, single_path, registry = reg)
  legacy_artifact <- readRDS(single_path)
  legacy_artifact$graph$nodes[["$"]]$fields[c(
    "target_paths",
    "target_trainset_demos",
    "target_original_demos"
  )] <- NULL
  legacy_artifact$integrity <- dsprrr:::artifact_integrity(legacy_artifact)
  legacy_path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(legacy_artifact, legacy_path)
  restored_legacy <- load_program(legacy_path, registry = reg)
  expect_s3_class(restored_legacy, "KNNFewShotModule")
  expect_identical(restored_legacy$target_paths, "$")
})
