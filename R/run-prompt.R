#' Determine if a value is an ellmer content object
#' @noRd
is_content_input <- function(x) {
  inherits(x, "ellmer::Content") ||
    any(grepl("(^|::)Content", class(x)))
}

#' Build a canonical request payload from an already-rendered prompt
#' @noRd
build_prompt_request <- function(
  prompt,
  instructions = "",
  inputs = list(),
  system_prompt = NULL,
  prompt_cache = NULL
) {
  prompt <- as.character(prompt %||% "")
  if (length(prompt) != 1L || is.na(prompt)) {
    prompt <- ""
  }
  instructions <- as.character(instructions %||% "")
  if (length(instructions) != 1L || is.na(instructions)) {
    instructions <- ""
  }
  system_prompt <- as.character(system_prompt %||% "")
  if (length(system_prompt) != 1L || is.na(system_prompt)) {
    system_prompt <- ""
  }

  has_system_prefix <- nzchar(system_prompt)
  user_message <- if (has_system_prefix) {
    prompt
  } else if (nzchar(instructions) && nzchar(prompt)) {
    paste(instructions, prompt, sep = "\n\n")
  } else if (nzchar(instructions)) {
    instructions
  } else {
    prompt
  }

  full_prompt <- if (has_system_prefix) {
    if (nzchar(prompt)) {
      paste(system_prompt, prompt, sep = "\n\n")
    } else {
      system_prompt
    }
  } else {
    user_message
  }

  content_inputs <- unname(Filter(is_content_input, inputs))
  payload <- if (length(content_inputs) > 0L) {
    c(list(ellmer::ContentText(user_message)), content_inputs)
  } else {
    user_message
  }

  list(
    prompt = prompt,
    instructions = instructions,
    system_prompt = if (has_system_prefix) system_prompt else NULL,
    user_message = user_message,
    full_prompt = full_prompt,
    payload = payload,
    is_multimodal = length(content_inputs) > 0L,
    prompt_cache = prompt_cache
  )
}

#' Build the canonical request payload for a module execution
#' @noRd
build_module_request <- function(module, inputs, prompt_cache = NULL) {
  resolved_cache <- resolve_prompt_cache_control(
    module = module,
    prompt_cache = prompt_cache
  )
  instructions <- module$signature@instructions %||% ""

  if (
    !is.null(resolved_cache) &&
      isTRUE(resolved_cache$enabled) &&
      !identical(resolved_cache$prefix, "none")
  ) {
    parts <- build_prompt_parts(module, inputs)
    if (identical(resolved_cache$prefix, "instructions_and_demos")) {
      static_parts <- c(
        if (nzchar(instructions)) instructions,
        if (nzchar(parts$demos)) parts$demos
      )
      system_prefix <- paste(static_parts, collapse = "\n\n")
      return(build_prompt_request(
        prompt = parts$user_prompt,
        instructions = instructions,
        inputs = inputs,
        system_prompt = system_prefix,
        prompt_cache = resolved_cache
      ))
    }

    if (identical(resolved_cache$prefix, "instructions")) {
      user_parts <- c(
        if (nzchar(parts$demos)) c(parts$demos, ""),
        parts$user_prompt
      )
      return(build_prompt_request(
        prompt = paste(user_parts, collapse = "\n"),
        instructions = instructions,
        inputs = inputs,
        system_prompt = instructions,
        prompt_cache = resolved_cache
      ))
    }
  }

  build_prompt_request(
    prompt = build_prompt(module, inputs),
    instructions = instructions,
    inputs = inputs,
    prompt_cache = resolved_cache
  )
}

#' Split a module's rendered prompt into static demos and dynamic user input
#' @noRd
build_prompt_parts <- function(module, inputs) {
  demos <- if (length(module$demos) > 0) {
    format_demos(module$demos, module$signature)
  } else {
    ""
  }

  user_parts <- character()
  if (nchar(module$template) > 0) {
    if (grepl("\\{\\{[^}]+\\}\\}", module$template)) {
      cli::cli_abort(
        c(
          "Predict templates use single-brace placeholders",
          "x" = "Found a double-brace placeholder in {.arg template}.",
          "i" = "Use one brace pair around each declared input name."
        ),
        class = "dsprrr_template_syntax_error"
      )
    }
    retry_fields <- attr(inputs, "dsprrr_retry_fields", exact = TRUE)
    transform <- glue::identity_transformer
    if (length(retry_fields) > 0L) {
      # Respect glue expressions such as {toupper(feedback)} as well as
      # simple placeholders. Evaluate each expression only once.
      transform <- function(text, envir) {
        value <- glue::identity_transformer(text, envir)
        retry_fields <<- setdiff(retry_fields, all.vars(parse(text = text)))
        value
      }
    }
    filled_template <- glue::glue_data(
      .x = inputs,
      module$template,
      .transformer = transform,
      .envir = parent.frame()
    )
    user_parts <- c(user_parts, filled_template)
    for (field in retry_fields) {
      user_parts <- c(user_parts, paste0(field, ": ", inputs[[field]]))
    }
  } else {
    input_text <- format_inputs(inputs, module$signature@inputs)
    user_parts <- c(user_parts, input_text)
  }

  list(
    demos = demos,
    user_prompt = paste(user_parts, collapse = "\n")
  )
}


#' Build a prompt from a module and inputs
#'
#' @noRd
build_prompt <- function(module, inputs) {
  parts <- build_prompt_parts(module, inputs)
  prompt_parts <- character()

  if (nzchar(parts$demos)) {
    prompt_parts <- c(prompt_parts, parts$demos, "")
  }

  prompt_parts <- c(prompt_parts, parts$user_prompt)

  paste(prompt_parts, collapse = "\n")
}

#' Format demonstrations for inclusion in prompt
#'
#' @noRd
format_demos <- function(demos, signature) {
  demo_lines <- character()
  output_names <- signature_output_field_names(signature@output_type)

  for (i in seq_along(demos)) {
    demo <- demos[[i]]
    demo_lines <- c(demo_lines, paste0("Example ", i, ":"))

    # Format inputs
    if (!is.null(demo$inputs)) {
      for (name in names(demo$inputs)) {
        demo_lines <- c(
          demo_lines,
          paste0(name, ": ", format_prompt_value(demo$inputs[[name]]))
        )
      }
    }

    # Format multi-turn tool trajectory when present (e.g. ReAct demos)
    if (is.list(demo$trajectory) && length(demo$trajectory) > 0L) {
      demo_lines <- c(
        demo_lines,
        react_format_trajectory_lines(demo$trajectory)
      )
    }

    # Format output
    if (!is.null(demo$output)) {
      demo_lines <- c(
        demo_lines,
        format_demo_output(demo$output, output_names)
      )
    }

    demo_lines <- c(demo_lines, "")
  }

  paste(demo_lines, collapse = "\n")
}

format_demo_output <- function(output, fields) {
  if (length(fields) == 1L && !identical(names(output), fields)) {
    output <- stats::setNames(list(output), fields)
  } else if (is.null(names(output)) && length(output) == length(fields)) {
    names(output) <- fields
  }

  # Preserve the entire value when the field mapping is ambiguous.
  if (
    length(names(output)) == 0L ||
      anyDuplicated(names(output)) > 0L ||
      !all(names(output) %in% fields)
  ) {
    return(paste0("Output: ", format_output(output)))
  }

  fields <- intersect(fields, names(output))
  values <- vapply(
    output[fields],
    \(value) paste(format_output(value), collapse = ", "),
    character(1)
  )
  paste0(fields, ": ", values)
}

#' Format inputs when no template is provided
#'
#' @noRd
format_inputs <- function(inputs, sig_inputs) {
  input_lines <- character()

  for (name in names(inputs)) {
    value <- format_prompt_value(inputs[[name]])
    # Find the corresponding signature input for description
    sig_input <- Find(function(x) x$name == name, sig_inputs)

    if (!is.null(sig_input) && !is.null(sig_input$description)) {
      input_lines <- c(input_lines, paste0("# ", sig_input$description))
    }

    input_lines <- c(input_lines, paste0(name, ": ", value))
  }

  paste(input_lines, collapse = "\n")
}

#' Format output for display
#'
#' @noRd
format_output <- function(output) {
  if (is.list(output)) {
    jsonlite::toJSON(output, auto_unbox = TRUE, pretty = FALSE)
  } else {
    as.character(output)
  }
}

#' Format a value for prompt rendering
#' @noRd
format_prompt_value <- function(value) {
  if (is_content_input(value)) {
    return(paste0("<", class(value)[1], ">"))
  }

  if (is.list(value) && !is.null(names(value))) {
    return(jsonlite::toJSON(value, auto_unbox = TRUE, pretty = FALSE))
  }

  paste(value, collapse = ", ")
}


# Internal: Show prompt preview before LLM call
show_prompt_preview <- function(module) {
  cli::cli_h3("Prompt Preview")

  # Show instructions
  instructions <- module$signature@instructions
  if (nzchar(instructions)) {
    cli::cli_text("{.emph Instructions:}")
    # Truncate if very long
    if (nchar(instructions) > 200) {
      instructions <- paste0(substr(instructions, 1, 200), "...")
    }
    cli::cat_line(instructions)
    cli::cat_line()
  }

  # Show input fields expected
  input_names <- vapply(
    module$signature@inputs,
    function(x) x$name,
    character(1)
  )
  if (length(input_names) > 0) {
    cli::cli_text("{.emph Input fields:} {.field {input_names}}")
  }

  # Show output type
  output_type <- module$signature@output_type
  cli::cli_text("{.emph Output type:} {.cls {class(output_type)[1]}}")

  # Show if module has demos
  if (inherits(module, "PredictModule") && length(module$demos) > 0) {
    cli::cli_text("{.emph Demos:} {length(module$demos)} example{?s}")
  }

  cli::cat_line()
}
