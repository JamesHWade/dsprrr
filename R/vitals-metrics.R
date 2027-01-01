#' Use a vitals scorer as a dsprrr metric
#'
#' @description
#' `as_dsprrr_metric()` turns a vitals scorer into a per-example metric that
#' [evaluate()], [optimize_grid()] and the optimizers can call. Each call
#' builds a one-row vitals sample from the prediction and the data row, runs
#' the scorer, and converts its grade to a number.
#'
#' @details
#' The sample has three columns. The `input_column` and `target_column`
#' columns are copied from the data column of the same name (`NA` when the row
#' has no such column), and `result_column` holds the prediction. vitals'
#' built-in scorers read the columns `input`, `target` and `result`, so keep
#' the defaults with them and give your data a `target` column (and an `input`
#' column for model-graded scorers). The other names are for scorers of your
#' own that read different columns.
#'
#' Grades are converted as follows: numbers are kept, `TRUE`/`FALSE` become
#' 1/0, and `"C"`/`"correct"`/`"pass"`, `"I"`/`"incorrect"`/`"fail"` and
#' `"P"`/`"partial"` become 1, 0 and 0.5. Anything else gives `NA` with a
#' warning.
#'
#' @param vitals_scorer A scorer function that takes a samples tibble and
#'   returns a list (or data frame) with a `score` element, such as
#'   `vitals::detect_includes()`.
#' @param input_column Name of the input column, in both the data and the
#'   sample (default `"input"`).
#' @param target_column Name of the expected-answer column, in both the data
#'   and the sample (default `"target"`).
#' @param result_column Name of the sample column that receives the prediction
#'   (default `"result"`).
#'
#' @return A metric function `function(prediction, expected_row)` that returns
#'   a number, usually in `[0, 1]`, or `NA`.
#' @family integrations
#' @family metrics
#' @examples
#' # A scorer written in the vitals style
#' exact_match <- function(samples) {
#'   list(score = as.numeric(samples$result[[1]] == samples$target[[1]]))
#' }
#' metric <- as_dsprrr_metric(exact_match)
#' metric("yes", data.frame(input = "Continue?", target = "yes"))
#'
#' @examplesIf rlang::is_installed("vitals")
#' # A vitals scorer; the data needs a `target` column
#' includes <- as_dsprrr_metric(vitals::detect_includes())
#' includes("The capital is Paris.", data.frame(target = "Paris"))
#' @export
as_dsprrr_metric <- function(
  vitals_scorer,
  input_column = "input",
  target_column = "target",
  result_column = "result"
) {
  if (!is.function(vitals_scorer)) {
    cli::cli_abort("vitals_scorer must be a function")
  }

  function(prediction, expected_row) {
    input_val <- if (input_column %in% names(expected_row)) {
      expected_row[[input_column]]
    } else {
      NA
    }
    target_val <- if (target_column %in% names(expected_row)) {
      expected_row[[target_column]]
    } else {
      NA
    }
    sample <- tibble::new_tibble(
      stats::setNames(
        list(list(input_val), list(target_val), list(prediction)),
        c(input_column, target_column, result_column)
      ),
      nrow = 1L
    )

    scores <- vitals_scorer(sample)

    # Handle both list (vitals native) and data.frame (mock) return formats
    if (is.list(scores) && !is.data.frame(scores)) {
      # vitals scorers return a list with $score element
      if (is.null(scores$score)) {
        cli::cli_warn("vitals scorer returned no score; treating as NA")
        return(NA_real_)
      }
      score_val <- scores$score
    } else if (is.data.frame(scores) && nrow(scores) > 0) {
      # Mock scorers return a data.frame with score column
      score_val <- scores$score[[1]]
    } else {
      cli::cli_warn("vitals scorer returned no results; treating as NA")
      return(NA_real_)
    }

    if (is.numeric(score_val)) {
      return(score_val)
    }

    if (is.logical(score_val)) {
      return(as.numeric(score_val))
    }

    # Handle factor (vitals uses ordered factors like "C", "I", "P")
    if (is.factor(score_val)) {
      score_val <- as.character(score_val)
    }

    if (is.character(score_val)) {
      score_lower <- tolower(score_val)
      if (score_lower %in% c("c", "correct", "pass")) {
        return(1)
      }
      if (score_lower %in% c("i", "incorrect", "fail")) {
        return(0)
      }
      if (score_lower %in% c("p", "partial")) {
        return(0.5)
      }
      suppressWarnings(num <- as.numeric(score_val))
      if (!is.na(num)) {
        return(num)
      }
    }

    cli::cli_warn("Unrecognised vitals score value ({score_val}); returning NA")
    NA_real_
  }
}

#' Wrap a built-in vitals scorer
#'
#' The built-in scorers only read columns called `input`, `target` and `result`,
#' so give the sample those names whatever the data calls them.
#' @noRd
builtin_vitals_metric <- function(
  scorer,
  input_column,
  target_column,
  result_column
) {
  as_dsprrr_metric(
    function(samples) {
      names(samples) <- c("input", "target", "result")
      scorer(samples)
    },
    input_column = input_column,
    target_column = target_column,
    result_column = result_column
  )
}

#' Require a grader for model-graded metrics
#'
#' vitals falls back on the solver's Chat, which only exists inside a Task.
#' @noRd
check_scorer_chat <- function(scorer_chat, call = rlang::caller_env()) {
  if (is.null(scorer_chat)) {
    cli::cli_abort(
      c(
        "{.arg scorer_chat} is required",
        "i" = "Supply the Chat that grades, such as {.code ellmer::chat_openai()}."
      ),
      call = call
    )
  }
}

#' Metrics built on vitals scorers
#'
#' @description
#' These functions wrap vitals scorers with [as_dsprrr_metric()] so they can
#' be used directly as dsprrr metrics:
#'
#' * `metric_model_graded_qa()` and `metric_model_graded_fact()` ask a model to
#'   grade the answer against the target.
#' * `metric_detect_match()`, `metric_detect_includes()` and
#'   `metric_detect_pattern()` compare strings without a model.
#'
#' @details
#' The expected answer comes from the data's `target` column, and the graded
#' metrics also show the grader the question from its `input` column. If your
#' data uses other names, pass them, for example
#' `metric_detect_includes(target_column = "answer")`.
#'
#' The graded metrics need `scorer_chat`: outside a vitals `Task`, there is no
#' solver chat for vitals to fall back on.
#'
#' @name vitals_metrics
#' @param template Grading prompt template, a glue string with `input`,
#'   `answer`, `criterion` and `instructions` fields. `NULL` uses the vitals
#'   default.
#' @param instructions Grading instructions. `NULL` uses the vitals default.
#' @param grade_pattern Regular expression that extracts the grade from the
#'   grader's reply.
#' @param partial_credit Whether the grader may award partial credit (0.5).
#' @param scorer_chat The ellmer Chat that grades, such as
#'   `ellmer::chat_openai(model = "gpt-6-luna")`. Required; see Details.
#' @param input_column,target_column Names of the data columns that hold the
#'   question and the expected answer.
#' @param result_column Has no effect on the score. The prediction is always
#'   passed to the scorer as `result`.
#'
#' @return A metric function `function(prediction, expected_row)`.
#' @family metrics
#' @family integrations
#' @export
#'
#' @examplesIf rlang::is_installed("vitals")
#' # String comparisons need no model
#' ends_with_answer <- metric_detect_match(location = "end")
#' ends_with_answer("The answer is Paris", data.frame(target = "Paris"))
#'
#' mentions <- metric_detect_includes()
#' mentions("Paris is the capital", data.frame(target = "Paris"))
#'
#' number <- metric_detect_pattern("([0-9]+)")
#' number("The total is 42", data.frame(target = "42"))
#'
#' \donttest{
#' # Model-graded metrics call scorer_chat once per example
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   graded <- metric_model_graded_qa(
#'     scorer_chat = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#'   graded(
#'     "Paris",
#'     data.frame(input = "What is the capital of France?", target = "Paris")
#'   )
#' }
#'
#' if (nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
#'   fact <- metric_model_graded_fact(
#'     scorer_chat = ellmer::chat_anthropic(model = "claude-sonnet-4-5"),
#'     partial_credit = TRUE
#'   )
#' }
#' }
metric_model_graded_qa <- function(
  template = NULL,
  instructions = NULL,

  grade_pattern = "(?i)GRADE\\s*:\\s*([CPI])(.*)$",
  partial_credit = FALSE,
  scorer_chat = NULL,
  input_column = "input",
  target_column = "target",
  result_column = "result"
) {
  rlang::check_installed("vitals", reason = "for model_graded_qa scorer")
  check_scorer_chat(scorer_chat)

  scorer <- vitals::model_graded_qa(
    template = template,
    instructions = instructions,
    grade_pattern = grade_pattern,
    partial_credit = partial_credit,
    scorer_chat = scorer_chat
  )

  builtin_vitals_metric(
    scorer,
    input_column = input_column,
    target_column = target_column,
    result_column = result_column
  )
}

#' @rdname vitals_metrics
#' @export
metric_model_graded_fact <- function(
  template = NULL,
  instructions = NULL,
  grade_pattern = "(?i)GRADE\\s*:\\s*([CPI])(.*)$",
  partial_credit = FALSE,
  scorer_chat = NULL,
  input_column = "input",
  target_column = "target",
  result_column = "result"
) {
  rlang::check_installed("vitals", reason = "for model_graded_fact scorer")
  check_scorer_chat(scorer_chat)

  scorer <- vitals::model_graded_fact(
    template = template,
    instructions = instructions,
    grade_pattern = grade_pattern,
    partial_credit = partial_credit,
    scorer_chat = scorer_chat
  )

  builtin_vitals_metric(
    scorer,
    input_column = input_column,
    target_column = target_column,
    result_column = result_column
  )
}

#' @rdname vitals_metrics
#' @param location Where to look for the target in the result: `"end"` (the
#'   default), `"begin"`, `"any"` or `"exact"`.
#' @param case_sensitive Whether matching is case-sensitive (default `FALSE`).
#' @export
metric_detect_match <- function(
  location = c("end", "begin", "any", "exact"),
  case_sensitive = FALSE,
  input_column = "input",
  target_column = "target",
  result_column = "result"
) {
  rlang::check_installed("vitals", reason = "for detect_match scorer")
  location <- match.arg(location)

  scorer <- vitals::detect_match(
    location = location,
    case_sensitive = case_sensitive
  )

  builtin_vitals_metric(
    scorer,
    input_column = input_column,
    target_column = target_column,
    result_column = result_column
  )
}

#' @rdname vitals_metrics
#' @export
metric_detect_includes <- function(
  case_sensitive = FALSE,
  input_column = "input",
  target_column = "target",
  result_column = "result"
) {
  rlang::check_installed("vitals", reason = "for detect_includes scorer")

  scorer <- vitals::detect_includes(case_sensitive = case_sensitive)

  builtin_vitals_metric(
    scorer,
    input_column = input_column,
    target_column = target_column,
    result_column = result_column
  )
}

#' @rdname vitals_metrics
#' @param pattern Regular expression with capture groups, such as
#'   `"([0-9]+)"`. The captured text is compared with the target.
#' @param all Whether every captured group must match the target (`TRUE`) or
#'   at least one (`FALSE`, the default).
#' @export
metric_detect_pattern <- function(
  pattern,
  case_sensitive = FALSE,
  all = FALSE,
  input_column = "input",
  target_column = "target",
  result_column = "result"
) {
  rlang::check_installed("vitals", reason = "for detect_pattern scorer")

  scorer <- vitals::detect_pattern(
    pattern = pattern,
    case_sensitive = case_sensitive,
    all = all
  )

  builtin_vitals_metric(
    scorer,
    input_column = input_column,
    target_column = target_column,
    result_column = result_column
  )
}
