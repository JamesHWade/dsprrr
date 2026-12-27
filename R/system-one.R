# System One / Decisions API module ---------------------------------------

#' Default endpoint URL for a System One / Decisions API provider
#' @noRd
system_one_default_url <- function(provider) {
  switch(
    provider,
    openrouter = "https://openrouter.ai/api/v1/decisions",
    typesafe = "https://api.typesafe.ai/v1/systemone",
    ollama = "http://localhost:11434/v1/systemone",
    cli::cli_abort(
      "Unknown System One provider {.val {provider}}",
      class = "dsprrr_system_one_config_error"
    )
  )
}

#' Resolve API key for a System One provider
#' @noRd
system_one_resolve_api_key <- function(provider, api_key = NULL) {
  if (!is.null(api_key)) {
    if (is.function(api_key)) {
      api_key <- api_key()
    }
    if (
      !is.character(api_key) ||
        length(api_key) != 1L ||
        is.na(api_key) ||
        !nzchar(trimws(api_key))
    ) {
      cli::cli_abort(
        "{.arg api_key} must be a non-empty string, a zero-arg function, or {.code NULL}",
        class = "dsprrr_system_one_config_error"
      )
    }
    return(api_key)
  }

  if (identical(provider, "ollama")) {
    return(NULL)
  }

  env_var <- switch(
    provider,
    openrouter = "OPENROUTER_API_KEY",
    typesafe = "TYPESAFE_API_KEY",
    NULL
  )
  val <- if (!is.null(env_var)) Sys.getenv(env_var, unset = "") else ""
  if (!nzchar(val)) {
    cli::cli_abort(
      c(
        "API key required for System One provider {.val {provider}}",
        "i" = "Set {.envvar {env_var}} or pass {.arg api_key} to {.fn system_one_module}."
      ),
      class = "dsprrr_system_one_auth_error"
    )
  }
  val
}

#' Validate decision specifications against System One output field specs
#' @noRd
system_one_validate_decisions <- function(decisions, specs) {
  if (length(decisions) == 0L) {
    return(list())
  }
  dec_names <- names(decisions)
  if (
    is.null(dec_names) || !all(nzchar(dec_names)) || anyDuplicated(dec_names)
  ) {
    decision_abort("All decision specifications must have unique field names")
  }
  unknown_fields <- setdiff(dec_names, names(specs))
  if (length(unknown_fields) > 0L) {
    decision_abort(
      "Decision field{?s} {.field {unknown_fields}} {?is/are} not declared in the signature output"
    )
  }

  validated <- list()
  for (field in dec_names) {
    spec <- decisions[[field]]
    if (is.null(spec)) {
      next
    }
    if (
      !inherits(spec, "dsprrr_decision_spec") &&
        !(is.list(spec) &&
          is.character(spec$kind) &&
          length(spec$kind) == 1L &&
          !is.na(spec$kind))
    ) {
      decision_abort(c(
        "Decision for {.field {field}} must be created with a decision helper",
        "i" = "Use {.fn decision_bool}, {.fn decision_score}, or {.fn decision_choice}."
      ))
    }
    type_spec <- specs[[field]]
    kind <- spec$kind
    resolved <- spec

    if (identical(kind, "bool")) {
      if (
        !inherits(type_spec, "ellmer::TypeBasic") ||
          !identical(type_spec@type, "boolean")
      ) {
        decision_abort(
          "{.fn decision_bool} requires {.field {field}} to be a boolean output"
        )
      }
      resolved$threshold <- validate_decision_threshold(
        spec$threshold %||% 0.5,
        field
      )
      if (!is.null(spec$criteria)) {
        crit <- as.list(spec$criteria)
        if (
          is.null(names(crit)) ||
            !all(names(crit) %in% c("true", "false")) ||
            anyDuplicated(names(crit))
        ) {
          decision_abort(
            "Boolean criteria for {.field {field}} must be named {.val true} and/or {.val false}"
          )
        }
        resolved$criteria <- lapply(crit, validate_decision_text, field = field)
      }
    } else if (identical(kind, "score")) {
      if (inherits(type_spec, "ellmer::TypeEnum")) {
        levels <- as.character(type_spec@values)
        if (anyDuplicated(levels)) {
          decision_abort("Enum values for {.field {field}} must be distinct")
        }
        n <- length(levels)
        if (n < 2L || n > 10L) {
          decision_abort(
            "{.fn decision_score} requires 2 to 10 ordered levels for {.field {field}}"
          )
        }
        if (!is.null(spec$cuts)) {
          resolved$cuts <- validate_decision_cuts(spec$cuts, n, field)
        }
        if (!is.null(spec$criteria)) {
          crit <- as.list(spec$criteria)
          if (length(crit) != n || !is.null(names(spec$criteria))) {
            decision_abort(
              "Score criteria for {.field {field}} must be an unnamed list or vector with one entry per level"
            )
          }
          resolved$criteria <- unname(lapply(
            crit,
            validate_decision_text,
            field = field
          ))
        }
      } else if (
        inherits(type_spec, "ellmer::TypeBasic") &&
          type_spec@type %in% c("number", "integer")
      ) {
        if (!is.null(spec$cuts)) {
          decision_abort(
            "{.arg cuts} is only supported for ordered enum {.fn decision_score} outputs"
          )
        }
      } else {
        decision_abort(
          "{.fn decision_score} requires {.field {field}} to be an enum or numeric output"
        )
      }
    } else if (identical(kind, "choice")) {
      if (!inherits(type_spec, "ellmer::TypeEnum")) {
        decision_abort(
          "{.fn decision_choice} requires {.field {field}} to be an enum output"
        )
      }
      levels <- as.character(type_spec@values)
      if (anyDuplicated(levels)) {
        decision_abort("Enum values for {.field {field}} must be distinct")
      }
      if (!is.null(spec$weights)) {
        resolved$weights <- unlist(validate_decision_weights(
          spec$weights,
          levels,
          field
        ))
      }
      if (!is.null(spec$criteria)) {
        crit <- as.list(spec$criteria)
        if (
          is.null(names(crit)) ||
            !all(names(crit) %in% levels) ||
            anyDuplicated(names(crit))
        ) {
          decision_abort(
            "Choice criteria for {.field {field}} must be named by its enum values"
          )
        }
        resolved$criteria <- lapply(crit, validate_decision_text, field = field)
      }
    } else {
      decision_abort(
        "Unsupported decision kind {.val {kind}} for {.field {field}}"
      )
    }

    validated[[field]] <- resolved
  }

  validated
}

#' Map a Signature's output fields to System One / Decisions API question specs
#' @noRd
system_one_build_questions <- function(
  signature,
  criteria = list(),
  decisions = list()
) {
  output_type <- signature@output_type
  specs <- if (inherits(output_type, "ellmer::TypeObject")) {
    ellmer_object_fields(output_type, character())$properties
  } else {
    list(output = output_type)
  }
  if (
    length(criteria) &&
      (is.null(names(criteria)) ||
        anyDuplicated(names(criteria)) ||
        !all(names(criteria) %in% names(specs)))
  ) {
    cli::cli_abort(
      "Criteria must uniquely name declared outputs {.field {names(specs)}}. Received {.field {names(criteria)}}.",
      class = "dsprrr_system_one_config_error"
    )
  }
  decisions <- system_one_validate_decisions(decisions, specs)

  questions <- list()
  for (field in names(specs)) {
    type_spec <- specs[[field]]
    dec_spec <- decisions[[field]]
    field_criteria <- criteria[[field]] %||%
      if (is.list(dec_spec)) dec_spec$criteria else NULL
    field_desc <- (if (is.list(dec_spec)) dec_spec$description else NULL) %||%
      tryCatch(
        {
          d <- type_spec@description
          if (is.character(d) && length(d) == 1L && nzchar(d)) d else NULL
        },
        error = function(e) NULL
      )

    if (inherits(type_spec, "ellmer::TypeEnum")) {
      levels <- as.character(type_spec@values)
      is_score <- !is.null(dec_spec) && identical(dec_spec$kind, "score")
      if (is_score) {
        score_criteria <- if (!is.null(field_criteria)) {
          as.list(as.character(field_criteria))
        } else {
          as.list(levels)
        }
        q <- list(type = "score", criteria = score_criteria)
      } else {
        choice_criteria <- stats::setNames(as.list(levels), levels)
        if (!is.null(field_criteria)) {
          if (is.null(names(field_criteria))) {
            if (length(field_criteria) != length(levels)) {
              cli::cli_abort(
                "Unnamed choice criteria for {.field {field}} must have {length(levels)} entries matching the enum levels",
                class = "dsprrr_system_one_schema_error"
              )
            }
            choice_criteria <- stats::setNames(
              as.list(as.character(field_criteria)),
              levels
            )
          } else {
            supplied <- as.list(field_criteria)
            unknown <- setdiff(names(supplied), levels)
            if (length(unknown) > 0L) {
              cli::cli_abort(
                c(
                  "Unknown choice criteria options for {.field {field}}",
                  "x" = "Unexpected: {.val {unknown}}",
                  "i" = "Allowed values: {.val {levels}}"
                ),
                class = "dsprrr_system_one_schema_error"
              )
            }
            for (nm in names(supplied)) {
              choice_criteria[[nm]] <- as.character(supplied[[nm]])[[1L]]
            }
          }
        }
        q <- list(type = "choice", criteria = choice_criteria)
      }
      if (!is.null(field_desc)) {
        q$instructions <- field_desc
      }
      questions[[field]] <- q
    } else if (
      inherits(type_spec, "ellmer::TypeBasic") &&
        identical(type_spec@type, "boolean")
    ) {
      q <- list(type = "noul")
      if (!is.null(field_desc)) {
        q$instructions <- field_desc
      }
      if (!is.null(field_criteria)) {
        q$criteria <- as.list(field_criteria)
      }
      questions[[field]] <- q
    } else if (
      inherits(type_spec, "ellmer::TypeBasic") &&
        type_spec@type %in% c("number", "integer")
    ) {
      q <- list(type = "score")
      if (!is.null(field_desc)) {
        q$instructions <- field_desc
      }
      if (!is.null(field_criteria)) {
        q$criteria <- as.list(as.character(field_criteria))
      }
      questions[[field]] <- q
    } else {
      cli::cli_abort(
        c(
          "Unsupported output type for System One field {.field {field}}",
          "x" = "Got {.cls {class(type_spec)[1]}}.",
          "i" = "System One modules map {.fn type_enum} -> choice/score, {.fn type_boolean} -> noul, and {.fn type_number} -> score."
        ),
        class = "dsprrr_system_one_schema_error"
      )
    }
  }

  list(questions = questions, specs = specs, decisions = decisions)
}

#' Decode one System One answer record into native output + decision evidence
#' @noRd
system_one_decode_field <- function(
  raw_answer,
  field,
  type_spec,
  dec_spec = NULL
) {
  if (is.null(raw_answer)) {
    cli::cli_abort(
      "System One response is missing answer for field {.field {field}}",
      class = "dsprrr_system_one_response_error"
    )
  }

  if (is.list(raw_answer) && anyDuplicated(names(raw_answer))) {
    cli::cli_abort(
      "Duplicate evidence keys for {.field {field}}.",
      class = "dsprrr_system_one_response_error"
    )
  }
  provider_conf <- if (
    is.list(raw_answer) && !is.null(raw_answer[["confidence"]])
  ) {
    decision_probability(raw_answer[["confidence"]], field, "confidence")
  }
  scalar <- function(keys, optional = FALSE) {
    x <- raw_answer
    if (is.list(x)) {
      present <- intersect(keys, names(x))
      if (!length(present) && optional) {
        return(NULL)
      }
      x <- if (length(present)) x[[present[[1L]]]]
    }
    if (
      !is.numeric(x) || length(x) != 1L || !is.finite(x) || !is.null(dim(x))
    ) {
      cli::cli_abort(
        "Expected one finite numeric {.field {keys[[1L]]}} for {.field {field}}.",
        class = "dsprrr_system_one_response_error"
      )
    }
    as.numeric(x)
  }

  # Boolean / noul primitive
  if (
    inherits(type_spec, "ellmer::TypeBasic") &&
      identical(type_spec@type, "boolean")
  ) {
    prob <- scalar(c("probability", "p", "score", "value"))
    if (is.na(prob) || !is.finite(prob) || prob < 0 || prob > 1) {
      cli::cli_abort(
        "System One returned invalid probability for boolean field {.field {field}}",
        class = "dsprrr_system_one_response_error"
      )
    }
    threshold <- if (is.list(dec_spec)) dec_spec$threshold %||% 0.5 else 0.5
    record <- decision_decode_field(
      list(probability = prob),
      list(kind = "bool", threshold = threshold),
      field
    )
    value <- record$value
    record$score <- NA_real_
    record$level <- NA_integer_
    record$probabilities <- stats::setNames(
      c(1 - prob, prob),
      c("FALSE", "TRUE")
    )
    if (!is.null(provider_conf)) {
      record$provider_confidence <- provider_conf
    }
    return(list(value = value, record = record))
  }

  # Enum -> choice or ordered score
  if (inherits(type_spec, "ellmer::TypeEnum")) {
    levels <- as.character(type_spec@values)
    is_score <- !is.null(dec_spec) && identical(dec_spec$kind, "score")

    probs <- if (is.list(raw_answer)) raw_answer[["probabilities"]]
    if (!is.null(probs)) {
      if (
        (!is.list(probs) && !is.numeric(probs)) ||
          anyDuplicated(names(probs)) ||
          !is.null(dim(probs))
      ) {
        decision_evidence_abort("Invalid probabilities for {.field {field}}")
      }
      probs <- vapply(
        probs,
        decision_probability,
        numeric(1),
        field = field,
        what = "probability"
      )
    }
    align_probabilities <- function(p) {
      if (is.null(p) || length(p) == 0L) {
        decision_evidence_abort(
          "Decision {.field {field}} reported no probability mass"
        )
      }
      if (is.null(names(p)) && length(p) == length(levels)) {
        names(p) <- levels
      }
      if (is.null(names(p))) {
        decision_evidence_abort(
          "System One response for {.field {field}} returned unnamed probabilities of length {length(p)} (expected {length(levels)})"
        )
      }
      extra_levels <- setdiff(names(p), levels)
      if (length(extra_levels) > 0L) {
        cli::cli_abort(
          c(
            "System One returned unknown probability levels for {.field {field}}",
            "x" = "Unexpected: {.val {extra_levels}}",
            "i" = "Expected levels: {.val {levels}}"
          ),
          class = "dsprrr_system_one_response_error"
        )
      }
      if (any(is.na(p) | !is.finite(p) | p < 0 | p > 1)) {
        decision_evidence_abort(
          "System One response for {.field {field}} returned invalid probabilities"
        )
      }
      aligned <- stats::setNames(rep(0, length(levels)), levels)
      aligned[names(p)] <- as.numeric(p)
      total_mass <- sum(aligned)
      if (!is.finite(total_mass) || total_mass <= 0) {
        decision_evidence_abort(
          "Decision {.field {field}} reported no probability mass"
        )
      }
      aligned
    }

    if (!is.null(probs)) {
      probs <- align_probabilities(probs)
    }
    if (is_score) {
      cont_score <- scalar(c("score", "value"), optional = !is.null(probs))
      if (is.null(cont_score)) {
        cont_score <- decision_expected_score(probs)
      }
      cuts <- if (is.list(dec_spec) && !is.null(dec_spec$cuts)) {
        dec_spec$cuts
      } else {
        seq(0.5, length(levels) - 1.5, by = 1)
      }
      lvl_idx <- decision_score_level(cont_score, cuts)
      value <- levels[[lvl_idx + 1L]]
      conf <- if (!is.null(provider_conf)) {
        provider_conf
      } else if (!is.null(probs)) {
        max(probs, na.rm = TRUE)
      } else {
        NA_real_
      }
      return(list(
        value = value,
        record = list(
          kind = "score",
          value = value,
          probability = NA_real_,
          score = cont_score,
          level = as.integer(lvl_idx),
          confidence = conf,
          probabilities = probs
        )
      ))
    }

    # Unordered choice
    weights <- if (is.list(dec_spec)) dec_spec$weights else NULL
    if (!is.null(weights)) {
      if (is.null(probs) || length(probs) == 0L) {
        decision_evidence_abort(
          "System One response for {.field {field}} omitted probabilities needed to apply choice weights"
        )
      }
      chosen <- decision_decode_field(
        list(probabilities = probs),
        dec_spec,
        field
      )$value
    } else if (is.character(raw_answer) && length(raw_answer) == 1L) {
      chosen <- raw_answer
    } else if (is.list(raw_answer)) {
      explicit_choice <- raw_answer[["choice"]] %||%
        raw_answer[["answer"]] %||%
        raw_answer[["value"]]
      if (!is.null(explicit_choice)) {
        chosen <- explicit_choice
      } else if (!is.null(probs)) {
        chosen <- levels[[which.max(probs)]]
      } else {
        chosen <- ""
      }
    } else {
      chosen <- ""
    }

    if (!rlang::is_string(chosen) || !chosen %in% levels) {
      cli::cli_abort(
        c(
          "System One returned unknown choice {.val {chosen}} for {.field {field}}",
          "i" = "Allowed values: {.val {levels}}"
        ),
        class = "dsprrr_system_one_response_error"
      )
    }

    conf <- if (!is.null(provider_conf)) {
      provider_conf
    } else if (!is.null(probs)) {
      probs[[chosen]]
    } else {
      NA_real_
    }

    return(list(
      value = chosen,
      record = list(
        kind = "choice",
        value = chosen,
        probability = NA_real_,
        score = NA_real_,
        level = as.integer(match(chosen, levels) - 1L),
        confidence = conf,
        probabilities = probs
      )
    ))
  }

  # Numeric score
  cont_score <- scalar(c("score", "value"))
  value <- if (
    inherits(type_spec, "ellmer::TypeBasic") &&
      identical(type_spec@type, "integer")
  ) {
    if (abs(round(cont_score)) > .Machine$integer.max) {
      cli::cli_abort(
        "Score for {.field {field}} is outside the integer range.",
        class = "dsprrr_system_one_response_error"
      )
    }
    as.integer(round(cont_score))
  } else {
    cont_score
  }
  conf <- provider_conf %||% NA_real_
  probs <- if (is.list(raw_answer) && !is.null(raw_answer[["probabilities"]])) {
    vapply(
      raw_answer[["probabilities"]],
      decision_probability,
      numeric(1),
      field = field,
      what = "probability"
    )
  } else {
    NULL
  }
  list(
    value = value,
    record = list(
      kind = "score",
      value = value,
      probability = NA_real_,
      score = cont_score,
      level = NA_integer_,
      confidence = conf,
      probabilities = probs
    )
  )
}

#' Default HTTP transport for System One / Decisions API requests
#' @noRd
system_one_http_post <- function(body, url, headers = list(), timeout = 30) {
  rlang::check_installed("httr2", reason = "for System One API calls")
  req <- httr2::request(url) |>
    httr2::req_method("POST") |>
    httr2::req_body_json(body, auto_unbox = TRUE) |>
    httr2::req_timeout(timeout)
  if (length(headers) > 0L) {
    req <- do.call(httr2::req_headers, c(list(req), headers))
  }
  resp <- httr2::req_perform(req)
  httr2::resp_body_json(resp, simplifyVector = FALSE)
}

#' Create a System One / Decisions API module
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' `system_one_module()` builds a module backed by a non-generative "System One"
#' decision model (such as TypeSafe Jev on OpenRouter's Decisions API, TypeSafe's
#' `/v1/systemone` endpoint, or local Ollama `/v1/systemone`).
#'
#' Signature output fields map directly to System One decision primitives:
#' - `ellmer::type_enum(...)` -> `"choice"` (or `"score"` when configured with
#'   [decision_score()] in `decisions`)
#' - `ellmer::type_boolean()` -> `"noul"` (binary predicate returning P(TRUE))
#' - `ellmer::type_number()` / `ellmer::type_integer()` -> `"score"`
#'
#' Predictions return native R types matching `signature`, while calibrated
#' per-field probabilities, confidences, token counts, and costs are recorded
#' in structured metadata (compatible with [decision_evidence()],
#' [summarize_traces()], [export_traces()], [evaluate()], and [session_cost()]).
#'
#' @param signature A [signature()] object or signature string whose output
#'   fields are boolean, enum, or numeric decision types.
#' @param model Model identifier sent in the request payload (default
#'   `"typesafe/jev-latest"`).
#' @param provider API provider preset: `"openrouter"` (default,
#'   `https://openrouter.ai/api/v1/decisions`), `"typesafe"`
#'   (`https://api.typesafe.ai/v1/systemone`), or `"ollama"`
#'   (`http://localhost:11434/v1/systemone`).
#' @param base_url Optional custom endpoint URL overriding the `provider`
#'   default (for example `"https://openrouter.ai/api/alpha/decisions"`).
#' @param api_key Optional API key string or zero-argument function returning
#'   the key. Defaults to `OPENROUTER_API_KEY` (for `"openrouter"`),
#'   `TYPESAFE_API_KEY` (for `"typesafe"`), or none (for `"ollama"`).
#' @param criteria Optional named list mapping output field names to option or
#'   rubric criteria descriptions sent to the decision model.
#' @param decisions Optional named list of [decision_bool()],
#'   [decision_choice()], or [decision_score()] specs controlling thresholds,
#'   weights, cuts, and criteria.
#' @param state_fn Optional function `function(inputs)` returning a character
#'   string state passed to the API. Defaults to formatting the signature's
#'   inputs with optional instructions.
#' @param timeout Request timeout in seconds (default `30`).
#' @param name Optional module name stored in `config$name`.
#' @param config Optional configuration list.
#' @param .transport Optional transport function `function(body, url, headers)`
#'   returning a parsed response list, useful for offline testing or custom
#'   proxies.
#'
#' @return A `SystemOneModule` (R6 subclass of `FnModule` / `Module`) ready for
#'   [run()], [run_dataset()], and [evaluate()].
#' @export
#' @family decisions
#' @family program constructors
#' @examples
#' # Offline example using a mock transport
#' mock_transport <- function(body, url, headers) {
#'   list(
#'     answers = list(
#'       kind = list(
#'         choice = "bug",
#'         confidence = 0.94,
#'         probabilities = list(bug = 0.94, feature = 0.06)
#'       ),
#'       urgent = list(probability = 0.88)
#'     ),
#'     usage = list(prompt_tokens = 42L, completion_tokens = 0L, cost = 0.00004)
#'   )
#' }
#'
#' sig <- signature(
#'   "issue -> kind: enum('bug', 'feature'), urgent: bool",
#'   instructions = "Triage incoming software issues."
#' )
#' triage <- system_one_module(
#'   sig,
#'   model = "typesafe/jev-latest",
#'   api_key = "demo-key",
#'   .transport = mock_transport
#' )
#' res <- run(
#'   triage,
#'   issue = "App crashes on launch",
#'   .return_format = "structured"
#' )
#' res$output
#' decision_evidence(res)
system_one_module <- function(
  signature,
  model = "typesafe/jev-latest",
  provider = c("openrouter", "typesafe", "ollama"),
  base_url = NULL,
  api_key = NULL,
  criteria = list(),
  decisions = list(),
  state_fn = NULL,
  timeout = 30,
  name = NULL,
  config = list(),
  .transport = NULL
) {
  if (is.character(signature)) {
    signature <- parse_signature(signature)
  }
  if (!S7::S7_inherits(signature, Signature)) {
    cli::cli_abort(
      "{.arg signature} must be a Signature object or string",
      class = "dsprrr_system_one_config_error"
    )
  }
  if (
    !is.character(model) ||
      length(model) != 1L ||
      is.na(model) ||
      !nzchar(trimws(model))
  ) {
    cli::cli_abort(
      "{.arg model} must be a single non-empty string",
      class = "dsprrr_system_one_config_error"
    )
  }
  provider <- rlang::arg_match(provider)
  url <- base_url %||% system_one_default_url(provider)
  if (!is.character(url) || length(url) != 1L || !nzchar(trimws(url))) {
    cli::cli_abort(
      "{.arg base_url} must be a single non-empty string or {.code NULL}",
      class = "dsprrr_system_one_config_error"
    )
  }
  if (!is.list(criteria)) {
    cli::cli_abort(
      "{.arg criteria} must be a named list",
      class = "dsprrr_system_one_config_error"
    )
  }
  if (!is.list(decisions)) {
    cli::cli_abort(
      "{.arg decisions} must be a named list",
      class = "dsprrr_system_one_config_error"
    )
  }
  if (!is.null(state_fn) && !is.function(state_fn)) {
    cli::cli_abort(
      "{.arg state_fn} must be a function or {.code NULL}",
      class = "dsprrr_system_one_config_error"
    )
  }
  if (!is.null(.transport) && !is.function(.transport)) {
    cli::cli_abort(
      "{.arg .transport} must be a function or {.code NULL}",
      class = "dsprrr_system_one_config_error"
    )
  }

  # Validate schema mapping and decision specs eagerly at construction time
  built <- system_one_build_questions(signature, criteria, decisions)
  spec <- list(
    model = model,
    provider = provider,
    base_url = base_url,
    criteria = criteria,
    decisions = built$decisions,
    timeout = timeout,
    state_fn = state_fn,
    transport = .transport
  )
  config$.module_kind <- "system_one"
  config$system_one_provider <- provider
  config$system_one_model <- model
  config$system_one_url <- url
  SystemOneModule$new(signature, spec, api_key, name, config)
}

SystemOneModule <- R6::R6Class(
  "SystemOneModule",
  inherit = FnModule,
  public = list(
    initialize = function(signature, spec, api_key, name, config) {
      private$spec <- spec
      private$key <- api_key
      super$initialize(signature, private$predict, name = name, config = config)
    },
    .artifact_spec = function() private$spec,
    deepcopy = function() private$copy_module(FALSE),
    reset_copy = function() private$copy_module(TRUE)
  ),
  private = list(
    spec = NULL,
    key = NULL,
    copy_module = function(reset) {
      copy <- SystemOneModule$new(
        self$signature,
        private$spec,
        private$key,
        NULL,
        if (reset) list() else self$config
      )
      if (!reset) {
        copy$state <- self$state
      }
      artifact_copy_runtime(self, copy)
    },
    predict = function(..., .llm = NULL, .cache = NULL) {
      system_one_predict(self$signature, private$spec, private$key, list(...))
    }
  )
)

system_one_predict <- function(signature, spec, api_key, raw_inputs) {
  provider <- spec$provider
  url <- spec$base_url %||% system_one_default_url(provider)
  model <- spec$model
  state_fn <- spec$state_fn
  .transport <- spec$transport
  timeout <- spec$timeout
  built <- system_one_build_questions(signature, spec$criteria, spec$decisions)
  questions <- built$questions
  specs <- built$specs
  decisions <- built$decisions
  is_object_output <- inherits(signature@output_type, "ellmer::TypeObject")

  transport_fn <- .transport %||%
    function(body, url, headers) {
      system_one_http_post(body, url, headers = headers, timeout = timeout)
    }

  input_names <- vapply(signature@inputs, function(x) x$name, character(1))

  inputs <- if (length(input_names) > 0L) {
    raw_inputs[intersect(names(raw_inputs), input_names)]
  } else {
    nms <- names(raw_inputs)
    keep <- if (is.null(nms)) {
      rep(TRUE, length(raw_inputs))
    } else {
      !startsWith(nms, ".")
    }
    raw_inputs[keep]
  }
  state_text <- if (!is.null(state_fn)) {
    as.character(state_fn(inputs))[[1L]]
  } else {
    body_txt <- format_inputs(inputs, signature@inputs)
    instr <- signature@instructions %||% ""
    if (nzchar(instr)) {
      paste(instr, body_txt, sep = "\n\n")
    } else {
      body_txt
    }
  }

  key <- if (is.null(.transport)) {
    system_one_resolve_api_key(provider, api_key)
  } else if (!is.null(api_key)) {
    if (is.function(api_key)) api_key() else api_key
  } else {
    NULL
  }

  headers <- list(`Content-Type` = "application/json")
  if (!is.null(key) && nzchar(key)) {
    headers$Authorization <- paste("Bearer", key)
  }

  payload <- list(
    model = model,
    state = state_text,
    questions = questions
  )

  resp <- transport_fn(payload, url, headers)
  if (!is.list(resp)) {
    cli::cli_abort(
      "System One transport must return a list",
      class = "dsprrr_system_one_response_error"
    )
  }

  raw_answers <- resp[["answers"]] %||%
    resp[["decisions"]] %||%
    resp[["results"]]
  if (!is.list(raw_answers)) {
    cli::cli_abort(
      "System One response is missing {.field answers} / {.field decisions}",
      class = "dsprrr_system_one_response_error"
    )
  }

  decoded_values <- list()
  decision_records <- list()
  confidences <- numeric()
  prob_map <- list()

  for (field in names(specs)) {
    if (
      is.null(raw_answers[[field]]) &&
        !isTRUE(specs[[field]]@required) &&
        is_object_output
    ) {
      next
    }
    dec <- system_one_decode_field(
      raw_answer = raw_answers[[field]],
      field = field,
      type_spec = specs[[field]],
      dec_spec = decisions[[field]]
    )
    decoded_values[[field]] <- dec$value
    decision_records[[field]] <- dec$record
    confidences[[field]] <- dec$record$confidence
    prob_map[[field]] <- dec$record$probabilities
  }

  usage <- if (is.list(resp[["usage"]])) resp[["usage"]] else list()
  input_tokens <- usage[["prompt_tokens"]] %||%
    usage[["input_tokens"]] %||%
    NA_integer_
  output_tokens <- usage[["completion_tokens"]] %||%
    usage[["output_tokens"]] %||%
    0L
  total_tokens <- usage[["total_tokens"]] %||%
    if (!is.na(input_tokens)) {
      as.integer(input_tokens + output_tokens)
    } else {
      NA_integer_
    }
  cost <- usage[["cost"]] %||% resp[["cost"]] %||% NA_real_

  meta <- list(
    provider = provider,
    provider_calls = 1L,
    endpoint = url,
    model = resp[["model"]] %||% model,
    prompt = state_text,
    tokens = list(
      input_tokens = input_tokens,
      output_tokens = output_tokens,
      cached_input_tokens = usage[["cached_tokens"]] %||% NA_integer_,
      total_tokens = total_tokens
    ),
    cost = cost,
    confidence = confidences,
    min_confidence = if (length(confidences) > 0L && !all(is.na(confidences))) {
      min(confidences, na.rm = TRUE)
    } else {
      NA_real_
    },
    probabilities = prob_map,
    decisions = decision_records
  )

  if (is_object_output) {
    c(decoded_values, list(.metadata = meta))
  } else {
    structure(decoded_values[[1L]], dsprrr_fn_metadata = meta)
  }
}
