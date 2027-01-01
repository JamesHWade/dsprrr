#' Program of Thought module
#'
#' @description
#' A module that answers by writing and running R code. Documented with
#' [program_of_thought()].
#'
#' @name module-program-of-thought
#' @noRd
NULL

#' Create a Program of Thought module that answers by running R code
#'
#' @description
#' `program_of_thought()` creates a module that answers by writing R code,
#' running it with `runner`, and reading the answer from the result. It suits
#' tasks that need exact computation, such as arithmetic, statistics or data
#' manipulation, where a model's direct answer is unreliable. Run it with
#' [run()].
#'
#' @details
#' Each call works as follows:
#'
#' 1. The model writes R code for the inputs.
#' 2. The runner executes it.
#' 3. If it fails, the error goes back to the model, which repairs the code.
#'    Steps 2 and 3 repeat up to `max_iters` times; if no attempt succeeds,
#'    the call fails.
#' 4. With `extract_answer = TRUE`, a second model call turns the execution
#'    result into the output fields; otherwise the result itself is returned.
#'
#' Structured code-generation and repair requests use the shared response
#' cache when enabled. The runner always executes for each invocation, and the
#' plain-text answer extraction call is never cached.
#'
#' Code runs only through the runtime you supply, as either `runner` or
#' `interpreter_factory`; see [r_code_runner()] for how each is owned and shut
#' down. [r_code_runner()] runs code in a separate process with your
#' permissions and is not a sandbox. For untrusted input, use a sandboxed
#' runner such as [mcp_repl_runner()]; `runner$policy()` shows what a runner
#' enforces. A stateful `runner` must not be used by two calls at the same
#' time.
#'
#' [run_async()] supports Program of Thought with an `interpreter_factory`, in
#' a separate mirai process, but rejects a caller-owned `runner`. Token
#' streaming with [stream_async()] or the module's `$stream()` method is
#' unavailable, because it would bypass code execution. [run_stream()] runs
#' the module as one non-streaming call and rejects requests for token
#' streaming.
#'
#' @param signature A [signature()] object or a signature string such as
#'   `"question -> answer"`.
#' @param runner A code runner you own, such as [r_code_runner()]. It is
#'   reused across calls and never shut down by dsprrr.
#' @param max_iters Integer maximum number of attempts to write working code
#'   (default `3L`).
#' @param extract_answer If `TRUE` (the default), a model call turns the
#'   execution result into the output fields. If `FALSE`, the formatted result
#'   is returned directly.
#' @param interpreter_factory A function with no arguments that returns a fresh
#'   runner for each call. Supply exactly one of `runner` and
#'   `interpreter_factory`.
#' @param config Optional module configuration, such as runtime settings.
#' @param chat Optional ellmer Chat stored on the module.
#' @param ... Must be empty.
#'
#' @return A Program of Thought module.
#'
#' @export
#' @family program constructors
#' @family code execution
#' @examplesIf rlang::is_installed("callr")
#' pot <- program_of_thought(
#'   "question -> answer",
#'   runner = r_code_runner(timeout = 30)
#' )
#' pot
#'
#' \donttest{
#' if (nzchar(Sys.getenv("OPENAI_API_KEY"))) {
#'   run(
#'     pot,
#'     question = "What is the sum of the primes below 100?",
#'     .llm = ellmer::chat_openai(model = "gpt-6-luna")
#'   )
#' }
#' }
program_of_thought <- function(
  signature,
  runner = NULL,
  interpreter_factory = NULL,
  max_iters = 3L,
  extract_answer = TRUE,
  config = list(),
  chat = NULL,
  ...
) {
  reject_partial_argument_matches(sys.call(), sys.function())
  reject_constructor_arguments("program_of_thought", ...)

  binding <- normalize_code_runner_binding(
    runner = runner,
    interpreter_factory = interpreter_factory,
    module_name = "Code execution"
  )

  # Parse signature if string
  signature <- as_signature(signature)
  max_iters <- normalize_pot_max_iters(max_iters)

  mod <- ProgramOfThoughtModule$new(
    signature = signature,
    runner = binding$runner,
    interpreter_factory = binding$interpreter_factory,
    max_iters = max_iters,
    extract_answer = extract_answer,
    config = config,
    chat = chat
  )
  stamp_module_kind(mod, "program_of_thought")
}

normalize_pot_max_iters <- function(value) {
  validate_integer_bound(
    value,
    arg = "max_iters",
    min = 1L,
    message = "{.arg max_iters} must be one positive integer",
    class = "dsprrr_pot_bounds_error"
  )
}


#' ProgramOfThought Module R6 Class
#'
#' @description
#' R6 class implementing the Program of Thought pattern: generate code,
#' execute it, repair on error, and extract answers.
#'
#' @keywords internal
#' @noRd
ProgramOfThoughtModule <- R6::R6Class(
  "ProgramOfThoughtModule",
  inherit = Module,
  public = list(
    #' @field runner Code runner for code execution
    runner = NULL,

    #' @field interpreter_factory Factory for an invocation-owned code runner
    interpreter_factory = NULL,

    #' @field max_iters Maximum iterations for code repair
    max_iters = NULL,

    #' @field extract_answer Whether to use LLM to extract final answer
    extract_answer = NULL,

    #' @description
    #' Initialize a ProgramOfThoughtModule
    #'
    #' @param signature Signature object defining inputs/outputs
    #' @param runner Code runner for code execution
    #' @param max_iters Maximum code repair iterations
    #' @param extract_answer Whether to extract answer via LLM
    #' @param config Optional configuration list
    #' @param chat Optional ellmer Chat object
    #' @param interpreter_factory Optional zero-argument invocation-owned runner
    #'   factory. Supply exactly one of this and `runner`.
    initialize = function(
      signature,
      runner = NULL,
      max_iters = 3L,
      extract_answer = TRUE,
      config = list(),
      chat = NULL,
      interpreter_factory = NULL
    ) {
      binding <- normalize_code_runner_binding(
        runner = runner,
        interpreter_factory = interpreter_factory,
        module_name = "ProgramOfThought"
      )
      max_iters <- normalize_pot_max_iters(max_iters)
      super$initialize(
        signature = signature,
        config = config,
        chat = chat
      )

      self$runner <- binding$runner
      self$interpreter_factory <- binding$interpreter_factory
      self$max_iters <- max_iters
      self$extract_answer <- extract_answer

      # Store execution history
      self$state$executions <- list()
    },

    #' @description
    #' Execute the Program of Thought workflow
    #'
    #' @param batch Named list or one-row data frame of inputs
    #' @param .llm Optional ellmer chat object
    #' @param trace Logical whether to record trace information
    #' @param .cache Logical or NULL for cache control of structured
    #'   generation and repair calls
    #' @param rollout_id Optional id inherited from an enclosing wrapper
    #' @param ... Additional arguments
    #' @return Tibble with output, chat, metadata columns
    forward = function(
      batch,
      .llm = NULL,
      trace = TRUE,
      .cache = NULL,
      rollout_id = NULL,
      ...
    ) {
      validate_cache_arg(.cache)
      inputs <- single_row_forward_inputs(batch, self)

      # Get LLM - need to clone for fresh conversation
      base_llm <- resolve_module_llm(self, .llm = .llm)

      # Clone the chat for a fresh conversation
      llm <- clone_ellmer_chat(base_llm, arg = ".llm", reset_turns = TRUE)

      with_code_runner_lease(
        self$runner,
        self$interpreter_factory,
        "ProgramOfThought",
        function(runner, lease) {
          start_time <- Sys.time()
          iterations <- list()
          final_result <- NULL
          final_code <- NULL
          success <- FALSE
          turns_before <- batch_chat_turns(llm)
          call_usage <- list()

          # Record the usage of each model call. Cached calls count as zero.
          track_call <- function(call, cache_status = "unknown") {
            call_turns_before <- batch_chat_turns(llm)
            value <- call(function(status, ...) {
              cache_status <<- status
            })
            usage <- extract_call_usage_metadata(
              llm,
              call_turns_before,
              cache_status
            )
            call_usage[[length(call_usage) + 1L]] <<- c(
              usage$token_info,
              usage[c("cost", "provider_calls")],
              cache = cache_status
            )
            value
          }

          # Build context for code generation
          input_context <- private$format_inputs(inputs)

          for (iter in seq_len(self$max_iters)) {
            # Generate or repair code
            if (iter == 1) {
              code_result <- track_call(function(observer) {
                private$generate_code(
                  input_context,
                  llm,
                  .cache = .cache,
                  rollout_id = compose_rollout_id(rollout_id, iter),
                  .observer = observer
                )
              })
            } else {
              # Repair with error context
              last_iter <- iterations[[iter - 1]]
              code_result <- track_call(function(observer) {
                private$repair_code(
                  input_context,
                  last_iter$code,
                  last_iter$execution,
                  llm,
                  .cache = .cache,
                  rollout_id = compose_rollout_id(rollout_id, iter),
                  .observer = observer
                )
              })
            }

            code <- code_result$code
            explanation <- code_result$explanation

            # Execute the code
            exec_result <- execute_code_runner(runner, code, context = inputs)

            # Record iteration
            iterations[[iter]] <- list(
              iteration = iter,
              code = code,
              explanation = explanation,
              execution = exec_result
            )

            if (exec_result$success) {
              success <- TRUE
              final_result <- exec_result$result
              final_code <- code
              break
            }

            # Log the error for debugging
            if (trace) {
              cli::cli_alert_warning(
                "Iteration {iter}: Code execution failed - {exec_result$error}"
              )
            }
          }

          # Store execution history
          if (trace) {
            self$state$executions <- c(
              self$state$executions,
              list(list(
                timestamp = start_time,
                inputs = inputs,
                iterations = iterations,
                success = success
              ))
            )
          }

          # If all iterations failed, return error
          if (!success) {
            last_error <- iterations[[length(iterations)]]$execution$error
            cli::cli_abort(c(
              "Program of Thought failed after {self$max_iters} iterations",
              "x" = "Last error: {last_error}",
              "i" = "Try increasing max_iters or simplifying the task"
            ))
          }

          # Extract or format final answer
          if (self$extract_answer && !is.null(final_result)) {
            answer <- private$extract_final_answer(
              inputs,
              final_code,
              final_result,
              llm,
              track_call
            )
          } else {
            answer <- private$format_result(final_result)
          }

          # Build output matching signature
          output <- private$build_output(answer)

          duration_ms <- as.numeric(
            difftime(Sys.time(), start_time, units = "secs")
          ) *
            1000

          # Build metadata
          usage <- aggregate_module_usage_metadata(call_usage)
          metadata <- list(
            model = "program_of_thought",
            iterations = length(iterations),
            success = success,
            final_code = final_code,
            duration_ms = round(duration_ms, 2),
            execution_result = final_result,
            runner_policy = lease$policy_summary,
            runner_lifecycle = if (lease$owned) {
              "invocation-owned"
            } else {
              "caller-owned"
            }
          )
          metadata[names(usage)] <- usage

          if (trace) {
            record_code_module_trace(
              self,
              inputs = inputs,
              output = output,
              llm = llm,
              turns_before = turns_before,
              usage = usage,
              latency_ms = duration_ms
            )
          }

          tibble::tibble(
            output = list(output),
            chat = list(llm),
            metadata = list(metadata)
          )
        }
      )
    },

    #' @description
    #' Get execution history
    #' @return List of execution records
    get_executions = function() {
      self$state$executions
    },

    #' @description
    #' Create a fresh copy of this module
    #' @return New ProgramOfThoughtModule with same settings
    reset_copy = function() {
      artifact_copy_runtime(
        self,
        ProgramOfThoughtModule$new(
          signature = self$signature,
          runner = self$runner,
          interpreter_factory = self$interpreter_factory,
          max_iters = self$max_iters,
          extract_answer = self$extract_answer,
          config = self$config,
          chat = self$chat
        )
      )
    },

    #' @description
    #' Create a deep copy while preserving the configured runtime source
    #' @return New ProgramOfThoughtModule with copied state
    deepcopy = function() {
      copied <- ProgramOfThoughtModule$new(
        signature = self$signature,
        runner = self$runner,
        max_iters = self$max_iters,
        extract_answer = self$extract_answer,
        config = lapply(self$config, identity),
        chat = self$chat,
        interpreter_factory = self$interpreter_factory
      )
      copied$state <- lapply(self$state, identity)
      artifact_copy_runtime(self, copied)
    },

    #' @description
    #' Print method for ProgramOfThoughtModule
    print = function() {
      # Format signature manually
      input_names <- vapply(
        self$signature@inputs,
        function(x) x$name,
        character(1)
      )
      sig_str <- paste0(
        paste(input_names, collapse = ", "),
        " -> ",
        private$get_output_names()
      )

      cli::cli_h3("ProgramOfThoughtModule")
      cli::cli_bullets(c(
        "*" = "Signature: {sig_str}",
        "*" = "Max iterations: {.val {self$max_iters}}",
        "*" = "Extract answer: {.val {self$extract_answer}}",
        "*" = "Runner: {code_runner_binding_label(self$runner, self$interpreter_factory)}"
      ))
      invisible(self)
    }
  ),

  private = list(
    #' Get output field names from signature
    get_output_names = function() {
      output_type <- self$signature@output_type
      if (S7::prop_exists(output_type, "properties")) {
        props <- output_type@properties
        if (length(props) > 0) {
          return(paste(names(props), collapse = ", "))
        }
      }
      "answer"
    },

    #' Format inputs for code generation prompt
    format_inputs = function(inputs) {
      parts <- vapply(
        names(inputs),
        function(name) {
          val <- inputs[[name]]
          if (is.character(val) && length(val) == 1) {
            paste0(name, ": ", val)
          } else {
            paste0(name, ": ", deparse(val, width.cutoff = 500)[1])
          }
        },
        character(1)
      )
      paste(parts, collapse = "\n")
    },

    #' Generate initial code
    generate_code = function(
      input_context,
      llm,
      .cache = NULL,
      rollout_id = NULL,
      .observer = NULL
    ) {
      prompt <- glue::glue(
        "
You are an expert R programmer. Generate R code to solve the following problem.

## Problem
{input_context}

## Instructions
1. Write clear, correct R code that solves the problem
2. The code should compute and return the final answer as the last expression
3. You can use base R and common packages (stats, utils)
4. Include brief comments explaining your approach
5. The inputs are available in the `.context` list (e.g., .context$question)

Return your response as JSON with two fields:
- \"code\": The R code to execute (as a string)
- \"explanation\": Brief explanation of your approach
"
      )

      # Use structured output
      output_type <- ellmer::type_object(
        code = ellmer::type_string(
          description = "R code to execute"
        ),
        explanation = ellmer::type_string(
          description = "Brief explanation of the approach"
        )
      )

      result <- tryCatch(
        cached_chat_structured(
          llm = llm,
          prompt = prompt,
          output_type = output_type,
          .cache = .cache,
          rollout_id = rollout_id,
          .observer = .observer
        ),
        error = function(e) {
          cli::cli_abort(c(
            "Failed to generate code from LLM",
            "x" = "Error: {e$message}",
            "i" = "The LLM may be unavailable or returned an invalid response"
          ))
        }
      )

      # Validate result structure
      if (is.null(result$code) || !is.character(result$code)) {
        cli::cli_abort(c(
          "LLM returned invalid code generation response",
          "i" = "Missing or invalid 'code' field in response"
        ))
      }

      list(
        code = result$code,
        explanation = result$explanation %||% ""
      )
    },

    #' Repair code after execution error
    repair_code = function(
      input_context,
      previous_code,
      execution,
      llm,
      .cache = NULL,
      rollout_id = NULL,
      .observer = NULL
    ) {
      error_context <- paste0(
        "Error: ",
        execution$error,
        "\n",
        if (nchar(execution$stdout) > 0) {
          paste0("Stdout: ", execution$stdout, "\n")
        } else {
          ""
        },
        if (nchar(execution$stderr) > 0) {
          paste0("Stderr: ", execution$stderr, "\n")
        } else {
          ""
        }
      )

      prompt <- glue::glue(
        "
You are an expert R programmer. Your previous code failed. Fix it.

## Original Problem
{input_context}

## Previous Code
```r
{previous_code}
```

## Execution Error
{error_context}

## Instructions
1. Analyze the error and fix the code
2. The code should compute and return the final answer as the last expression
3. The inputs are available in the `.context` list
4. Make sure to handle edge cases

Return your response as JSON with two fields:
- \"code\": The fixed R code to execute
- \"explanation\": What you changed and why
"
      )

      output_type <- ellmer::type_object(
        code = ellmer::type_string(
          description = "Fixed R code to execute"
        ),
        explanation = ellmer::type_string(
          description = "What was changed and why"
        )
      )

      result <- tryCatch(
        cached_chat_structured(
          llm = llm,
          prompt = prompt,
          output_type = output_type,
          .cache = .cache,
          rollout_id = rollout_id,
          .observer = .observer
        ),
        error = function(e) {
          cli::cli_abort(c(
            "Failed to repair code via LLM",
            "x" = "Error: {e$message}",
            "i" = "The LLM may be unavailable or returned an invalid response"
          ))
        }
      )

      # Validate result structure
      if (is.null(result$code) || !is.character(result$code)) {
        cli::cli_abort(c(
          "LLM returned invalid code repair response",
          "i" = "Missing or invalid 'code' field in response"
        ))
      }

      list(
        code = result$code,
        explanation = result$explanation %||% ""
      )
    },

    #' Extract final answer from execution result
    extract_final_answer = function(inputs, code, result, llm, track_call) {
      # If result is simple (number, string), return directly
      if (is.atomic(result) && length(result) == 1) {
        return(as.character(result))
      }

      # For complex results, ask LLM to format
      result_str <- tryCatch(
        {
          if (is.data.frame(result)) {
            paste(utils::capture.output(print(result)), collapse = "\n")
          } else {
            paste(utils::capture.output(utils::str(result)), collapse = "\n")
          }
        },
        error = function(e) deparse(result)
      )

      input_context <- private$format_inputs(inputs)

      prompt <- glue::glue(
        "
Given the following problem and code execution result, provide the final answer.

## Problem
{input_context}

## Code Executed
```r
{code}
```

## Execution Result
{result_str}

Provide a clear, concise answer to the original question.
"
      )

      track_call(function(observer) llm$chat(prompt), "bypass")
    },

    #' Format result for output
    format_result = function(result) {
      if (is.null(result)) {
        return("")
      }
      if (is.atomic(result) && length(result) == 1) {
        return(as.character(result))
      }
      # For complex objects, return as-is for structured handling
      result
    },

    #' Build output matching signature
    build_output = function(answer) {
      # Get output field names from signature
      output_type <- self$signature@output_type

      if (S7::prop_exists(output_type, "properties")) {
        props <- output_type@properties
        if (length(props) == 1) {
          # Single output field
          output <- list()
          output[[names(props)[1]]] <- answer
          return(output)
        }
      }

      # Default: use "answer" field
      list(answer = answer)
    }
  )
)

#' Record the trace of a module that runs model-written code
#'
#' One trace covers the whole invocation, including repairs and tool calls.
#' @noRd
record_code_module_trace <- function(
  module,
  inputs,
  output,
  llm,
  turns_before,
  usage,
  latency_ms
) {
  turns <- verified_chat_turn_delta(llm, turns_before) %||% list()
  user_turns <- Filter(\(turn) inherits(turn, "ellmer::UserTurn"), turns)
  trace <- list(
    timestamp = Sys.time(),
    inputs = inputs,
    # Chat replies are a classed string that cannot be written as JSON.
    output = lapply(output, function(value) {
      if (inherits(value, "ellmer_output")) as.character(value) else value
    }),
    user_turn = if (length(user_turns) > 0L) user_turns[[1L]],
    turns = turns,
    tokens = usage[token_usage_fields],
    cost = usage$cost,
    latency_ms = latency_ms,
    model = tryCatch(llm$get_model(), error = function(e) NA_character_),
    metadata = c(usage, latency_ms = latency_ms)
  )
  module$state$traces <- append(module$state$traces, list(trace))
  add_to_global_history(trace, source = class(module)[[1L]])
  invisible(module)
}
