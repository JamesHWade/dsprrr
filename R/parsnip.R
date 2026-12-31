#' parsnip integration
#'
#' Registers an `llm_predict` model with a "dsprrr" engine; see
#' [llm_predict()].
#'
#' @name parsnip-integration
#' @noRd
NULL

#' LLM model specification for parsnip
#'
#' @description
#' `llm_predict()` creates a parsnip model specification whose "dsprrr"
#' engine predicts with a dsprrr module, for classification or regression on
#' text columns. `temperature` and `top_p` can be marked for tuning with
#' `tune()`. See [temperature()] and [top_p()]. Use [stats::update()] to
#' change a parameter. To compare settings in a workflow, use [tune::tune_grid()]
#' or [tune::tune_bayes()]. Pass the result of [module_parameters()] as
#' `param_info` to use ranges inferred from a module's configuration.
#'
#' @details
#' The engine is registered automatically when parsnip is loaded (see
#' [register_dsprrr_engine()]). Fitting builds a Predict module from the
#' predictor columns and the outcome: an enum output with the outcome's levels
#' for classification, or a number for regression, unless you give a
#' `signature`. Prediction runs the module on the new data with the default
#' chat (see [dsp_configure()]); a fitted model makes no model calls until
#' it predicts.
#'
#' If a `signature` has several output fields, such as
#' `"text -> reasoning, label: enum('a', 'b')"`, the prediction comes from the
#' field named `output` if there is one. Otherwise it comes from the only field
#' whose type fits the outcome: an enum that shares values with the outcome's
#' levels, or a number for regression. If no field or more than one fits, the
#' first field is used.
#'
#' Use [parsnip::fit_xy()] (or `workflows::add_variables()`) rather than a
#' formula when predictors are free-text character columns: R's formula
#' interface converts character columns to factors with fixed training levels,
#' which rejects unseen text at prediction time.
#'
#' @param mode `"classification"` (the default) or `"regression"`.
#' @param signature Optional signature string or [signature()] object for the
#'   module. `NULL` derives one from the data when fitting.
#' @param temperature Sampling temperature for the module, or `tune()`.
#' @param top_p Nucleus sampling parameter for the module, or `tune()`.
#'
#' @return A parsnip model specification of class `llm_predict`.
#'
#' @export
#' @family integrations
#' @examplesIf rlang::is_installed("parsnip")
#' spec <- llm_predict(
#'   mode = "classification",
#'   signature = "text -> sentiment: enum('positive', 'negative', 'neutral')"
#' ) |>
#'   parsnip::set_engine("dsprrr")
#' spec
#'
#' # Mark a parameter for tuning
#' llm_predict(signature = "text -> sentiment", temperature = parsnip::tune())
llm_predict <- function(
  mode = "classification",
  signature = NULL,
  temperature = NULL,
  top_p = NULL
) {
  # Check for parsnip
  rlang::check_installed("parsnip", reason = "for llm_predict()")

  args <- list(
    signature = rlang::enquo(signature),
    temperature = rlang::enquo(temperature),
    top_p = rlang::enquo(top_p)
  )

  parsnip::new_model_spec(
    "llm_predict",
    args = args,
    eng_args = NULL,
    mode = mode,
    user_specified_mode = !missing(mode),
    method = NULL,
    engine = NULL,
    user_specified_engine = FALSE
  )
}

#' @export
print.llm_predict <- function(x, ...) {
  cli::cli_h3("LLM Predict Model Specification")
  cli::cli_text("{.field Mode}: {x$mode}")

  if (!is.null(x$engine)) {
    cli::cli_text("{.field Engine}: {x$engine}")
  }

  # Show tunable parameters
  tuned <- vapply(
    x$args,
    function(a) {
      # Parameter lists can replace a quosure with a concrete value.
      expr <- rlang::get_expr(a)
      rlang::is_call(expr, "tune", ns = c("", "parsnip", "tune"))
    },
    logical(1)
  )

  if (any(tuned)) {
    cli::cli_text("{.field Tuned}: {names(x$args)[tuned]}")
  }

  invisible(x)
}

#' @importFrom stats update
#' @export
update.llm_predict <- function(
  object,
  parameters = NULL,
  signature = NULL,
  temperature = NULL,
  top_p = NULL,
  fresh = FALSE,
  ...
) {
  args <- list(
    signature = rlang::enquo(signature),
    temperature = rlang::enquo(temperature),
    top_p = rlang::enquo(top_p)
  )

  parsnip::update_spec(
    object = object,
    parameters = parameters,
    args_enquo_list = args,
    fresh = fresh,
    cls = "llm_predict",
    ...
  )
}

#' Register the dsprrr engine with parsnip
#'
#' @description
#' `register_dsprrr_engine()` registers the `llm_predict` model and its
#' "dsprrr" engine with parsnip. dsprrr calls it automatically when parsnip
#' is loaded, so you rarely need it. It does nothing when parsnip is not
#' installed or the model is already registered.
#'
#' @return `NULL`, invisibly.
#'
#' @export
#' @family integrations
#' @examplesIf rlang::is_installed("parsnip")
#' register_dsprrr_engine()
#' parsnip::show_engines("llm_predict")
register_dsprrr_engine <- function() {
  if (!rlang::is_installed("parsnip")) {
    return(invisible(NULL))
  }

  # Check if already registered
  if ("llm_predict" %in% parsnip::get_model_env()$models) {
    return(invisible(NULL))
  }

  # Register model type
  parsnip::set_new_model("llm_predict")
  parsnip::set_model_mode("llm_predict", "classification")
  parsnip::set_model_mode("llm_predict", "regression")

  # Register dsprrr engine
  for (mode in c("classification", "regression")) {
    parsnip::set_model_engine(
      model = "llm_predict",
      mode = mode,
      eng = "dsprrr"
    )
    parsnip::set_encoding(
      model = "llm_predict",
      eng = "dsprrr",
      mode = mode,
      options = list(
        predictor_indicators = "none",
        compute_intercept = FALSE,
        remove_intercept = FALSE,
        allow_sparse_x = FALSE
      )
    )
    parsnip::set_fit(
      model = "llm_predict",
      eng = "dsprrr",
      mode = mode,
      value = list(
        interface = "data.frame",
        protect = c("x", "y"),
        func = c(pkg = "dsprrr", fun = "fit_llm_predict"),
        defaults = list()
      )
    )
  }

  # Register arguments
  parsnip::set_model_arg(
    model = "llm_predict",
    eng = "dsprrr",
    parsnip = "signature",
    original = "signature",
    func = list(pkg = "dials", fun = "unknown"),
    has_submodel = FALSE
  )

  parsnip::set_model_arg(
    model = "llm_predict",
    eng = "dsprrr",
    parsnip = "temperature",
    original = "temperature",
    func = list(pkg = "dsprrr", fun = "temperature"),
    has_submodel = FALSE
  )

  parsnip::set_model_arg(
    model = "llm_predict",
    eng = "dsprrr",
    parsnip = "top_p",
    original = "top_p",
    func = list(pkg = "dsprrr", fun = "top_p"),
    has_submodel = FALSE
  )

  # Register predict function
  parsnip::set_pred(
    model = "llm_predict",
    eng = "dsprrr",
    mode = "classification",
    type = "class",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(pkg = "dsprrr", fun = "predict_llm_class"),
      args = list(
        object = quote(object$fit),
        new_data = quote(new_data)
      )
    )
  )

  parsnip::set_pred(
    model = "llm_predict",
    eng = "dsprrr",
    mode = "regression",
    type = "numeric",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(pkg = "dsprrr", fun = "predict_llm_numeric"),
      args = list(
        object = quote(object$fit),
        new_data = quote(new_data)
      )
    )
  )

  invisible(NULL)
}

#' Engine functions behind llm_predict()
#'
#' @description
#' These functions implement the "dsprrr" engine of [llm_predict()]. parsnip
#' calls them; they are exported for that purpose, not for direct use.
#'
#' * `fit_llm_predict()` builds a Predict module from the predictors `x` and
#'   outcome `y`. Without a `signature`, the inputs are the columns of `x` and
#'   the output is an enum of the outcome's levels (factor or character `y`)
#'   or a number.
#' * `predict_llm_class()` runs the module on `new_data` with the default chat
#'   and returns a tibble with a `.pred_class` factor column. Outputs that are
#'   not levels of the outcome become `NA` with a warning.
#' * `predict_llm_numeric()` does the same and returns a `.pred` column;
#'   outputs that cannot be converted to numbers become `NA` with a warning.
#'
#' @param x Data frame of predictors.
#' @param y Outcome vector.
#' @param signature Optional signature string or [signature()] object.
#' @param temperature,top_p Optional sampling settings stored in the module's
#'   config.
#' @param object A module returned by `fit_llm_predict()`.
#' @param new_data Data frame with the predictor columns.
#' @param ... Unused.
#'
#' @return `fit_llm_predict()` returns a Predict module. The predict functions
#'   return a tibble with one row per row of `new_data`.
#' @keywords internal
#' @examples
#' fit_llm_predict(
#'   data.frame(text = c("helpful", "unhelpful")),
#'   factor(c("positive", "negative"))
#' )
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   previous <- set_default_chat(ellmer::chat_openai(model = "gpt-6-luna"))
#'   fit <- fit_llm_predict(
#'     data.frame(text = c("helpful", "unhelpful")),
#'     factor(c("positive", "negative"))
#'   )
#'   predict_llm_class(fit, data.frame(text = "clear and useful"))
#'   set_default_chat(previous)
#' }
#' }
#' @export
fit_llm_predict <- function(
  x,
  y,
  signature = NULL,
  temperature = NULL,
  top_p = NULL
) {
  # Auto-generate signature directly via S7 without string round-tripping
  if (is.null(signature)) {
    input_names <- names(x)
    if (length(input_names) == 0) {
      input_names <- "input"
    }

    output_type <- if (is.factor(y) || is.character(y)) {
      lvls <- if (is.factor(y)) levels(y) else unique(as.character(y))
      ellmer::type_object(output = ellmer::type_enum(values = lvls))
    } else {
      ellmer::type_object(output = ellmer::type_number())
    }

    signature <- Signature(
      inputs = lapply(input_names, function(nm) input(nm)),
      output_type = output_type
    )
  }

  if (is.character(signature) && length(signature) == 1L) {
    signature <- parse_signature(signature)
  }
  if (!S7::S7_inherits(signature, Signature)) {
    cli::cli_abort(
      "{.arg signature} must be one signature string or the result of {.fn signature}"
    )
  }

  # Build config
  config <- list()
  if (!is.null(temperature)) {
    config$temperature <- temperature
  }
  if (!is.null(top_p)) {
    config$top_p <- top_p
  }
  # Create module
  mod <- module(
    signature = signature,
    config = config
  )

  # Store training data info for reference
  attr(mod, "input_names") <- names(x)
  attr(mod, "outcome_type") <- if (is.factor(y)) "factor" else class(y)[1]
  if (is.factor(y)) {
    attr(mod, "outcome_levels") <- levels(y)
  }
  attr(mod, "outcome_field") <- llm_predict_outcome_field(signature, y)

  mod
}

#' Choose the output field that holds the outcome
#'
#' A field named `output` comes first, then the only field whose type fits the
#' outcome, then the first field.
#' @noRd
llm_predict_outcome_field <- function(signature, y) {
  type <- signature@output_type
  if (!inherits(type, "ellmer::TypeObject")) {
    return(NULL)
  }
  fields <- type@properties
  if (length(fields) == 0L) {
    return(NULL)
  }
  if ("output" %in% names(fields)) {
    return("output")
  }

  labels <- if (is.factor(y)) levels(y) else unique(as.character(y))
  fits <- vapply(
    fields,
    function(field) {
      if (is.numeric(y)) {
        inherits(field, "ellmer::TypeBasic") &&
          field@type %in% c("number", "integer")
      } else {
        inherits(field, "ellmer::TypeEnum") && any(field@values %in% labels)
      }
    },
    logical(1)
  )
  if (sum(fits) == 1L) names(fields)[fits] else names(fields)[[1L]]
}

predict_llm_extract <- function(object, new_data) {
  if (!inherits(object, "Module")) {
    cli::cli_abort(c(
      "{.arg object} must be a dsprrr Module",
      "x" = "Got {.cls {class(object)[1]}}"
    ))
  }

  if (!is.data.frame(new_data)) {
    cli::cli_abort(c(
      "{.arg new_data} must be a data frame",
      "x" = "Got {.cls {class(new_data)[1]}}"
    ))
  }

  input_names <- attr(object, "input_names") %||% names(new_data)
  missing_cols <- setdiff(input_names, names(new_data))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "Required columns missing from {.arg new_data}",
      "x" = "Missing: {.field {missing_cols}}"
    ))
  }

  results <- tryCatch(
    run_dataset(
      object,
      new_data[input_names],
      .progress = FALSE,
      .return_format = "simple"
    ),
    error = function(e) {
      cli::cli_abort(
        c(
          "Failed to generate predictions",
          "x" = conditionMessage(e)
        ),
        parent = e
      )
    }
  )

  field <- attr(object, "outcome_field")
  lapply(results$result, function(x) {
    raw <- if (is.list(x)) {
      if (!is.null(field) && field %in% names(x)) {
        x[[field]]
      } else if (!is.null(x$output)) {
        x$output
      } else if (length(x) >= 1L) {
        x[[1L]]
      } else {
        NULL
      }
    } else {
      x
    }
    if (length(raw) == 0L || is.na(raw[[1L]])) NULL else raw[[1L]]
  })
}

#' @rdname fit_llm_predict
#' @export
predict_llm_class <- function(object, new_data, ...) {
  raw_preds <- predict_llm_extract(object, new_data)
  preds <- vapply(
    raw_preds,
    function(val) if (is.null(val)) NA_character_ else as.character(val),
    character(1)
  )

  outcome_levels <- attr(object, "outcome_levels")
  unknown <- setdiff(preds, c(outcome_levels, NA))
  if (!is.null(outcome_levels) && length(unknown) > 0L) {
    cli::cli_warn(c(
      "Some predictions are not levels of the outcome and became {.val {NA}}.",
      "x" = "Unknown value{?s}: {.val {unknown}}",
      "i" = "Declare the outcome as an enum in {.arg signature}, or name its field {.field output}."
    ))
  }
  pred_factor <- if (!is.null(outcome_levels)) {
    factor(preds, levels = outcome_levels)
  } else {
    factor(preds)
  }

  tibble::tibble(.pred_class = pred_factor)
}

#' @rdname fit_llm_predict
#' @export
predict_llm_numeric <- function(object, new_data, ...) {
  raw_preds <- predict_llm_extract(object, new_data)
  preds <- vapply(
    seq_along(raw_preds),
    function(i) {
      raw <- raw_preds[[i]]
      if (is.null(raw)) {
        return(NA_real_)
      }
      val <- suppressWarnings(as.numeric(raw))
      if (is.na(val)) {
        cli::cli_warn(
          "Could not convert LLM output to numeric for row {i}: {.val {raw}}"
        )
        NA_real_
      } else {
        val
      }
    },
    numeric(1)
  )

  tibble::tibble(.pred = preds)
}

#' Temperature parameter for dials
#'
#' @description
#' `temperature()` creates a dials parameter for a model's sampling
#' temperature, for tuning [llm_predict()] specifications or building grids
#' for [optimize_grid()]. Reasoning models restrict it: gpt-6-luna, for
#' example, accepts `temperature` only when its reasoning effort is `"none"`.
#'
#' @param range Range of values (default `c(0, 1)`).
#' @param trans Optional transformation from the scales package; `NULL` (the
#'   default) means none.
#'
#' @return A dials quantitative parameter.
#' @export
#' @family integrations
#' @examplesIf rlang::is_installed("dials")
#' temperature()
#' temperature(range = c(0.1, 0.9))
#' dials::grid_regular(temperature(), levels = 3)
temperature <- function(range = c(0, 1), trans = NULL) {
  rlang::check_installed("dials", reason = "for temperature()")

  dials::new_quant_param(
    type = "double",
    range = range,
    inclusive = c(TRUE, TRUE),
    trans = trans,
    label = c(temperature = "Temperature"),
    finalize = NULL
  )
}

#' Top-p parameter for dials
#'
#' @description
#' `top_p()` creates a dials parameter for nucleus sampling (the share of
#' probability mass the model samples from), for tuning [llm_predict()]
#' specifications or building grids for [optimize_grid()]. Like
#' [temperature()], it applies to gpt-6-luna only when its reasoning effort is
#' `"none"`.
#'
#' @inheritParams temperature
#'
#' @return A dials quantitative parameter.
#' @export
#' @family integrations
#' @examplesIf rlang::is_installed("dials")
#' top_p()
#' top_p(range = c(0.5, 1))
top_p <- function(range = c(0, 1), trans = NULL) {
  rlang::check_installed("dials", reason = "for top_p()")

  dials::new_quant_param(
    type = "double",
    range = range,
    inclusive = c(TRUE, TRUE),
    trans = trans,
    label = c(top_p = "Top P"),
    finalize = NULL
  )
}

#' Reasoning effort parameter for dials
#'
#' @description
#' `reasoning_effort()` creates a dials parameter for the reasoning effort of
#' reasoning models such as gpt-6-luna, with the values `"low"`, `"medium"`
#' and `"high"`. Use it instead of [temperature()] when tuning a reasoning
#' model.
#'
#' @param values Character vector of allowed effort levels (default
#'   `c("low", "medium", "high")`).
#' @return A dials qualitative parameter.
#' @export
#' @family integrations
#' @examplesIf rlang::is_installed("dials")
#' reasoning_effort()
#' dials::grid_regular(reasoning_effort())
reasoning_effort <- function(values = c("low", "medium", "high")) {
  rlang::check_installed("dials", reason = "for reasoning_effort()")

  dials::new_qual_param(
    type = "character",
    values = values,
    label = c(reasoning_effort = "Reasoning Effort")
  )
}
