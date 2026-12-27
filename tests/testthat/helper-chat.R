TestChat <- R6::R6Class(
  "Chat",
  public = list(
    turns = NULL,
    system_prompt = NULL,
    parity_state = NULL,
    chat_impl = NULL,
    chat_structured_impl = NULL,
    stream_impl = NULL,

    initialize = function(
      chat = function(...) "mock response",
      chat_structured = function(...) list(answer = "mock response"),
      stream = function(...) character(),
      turns = list(),
      system_prompt = NULL,
      model = "test-model",
      provider = NULL,
      extra_args = list()
    ) {
      self$chat_impl <- chat
      self$chat_structured_impl <- chat_structured
      self$stream_impl <- stream
      self$turns <- turns
      self$system_prompt <- system_prompt
      # ellmer >= 0.5.0 keeps model details and request args on a Model.
      private$model <- ellmer::Model(name = model, extra_args = extra_args)
      private$provider <- if (is.null(provider)) {
        ellmer::Provider(name = "test", base_url = "")
      } else {
        provider
      }
    },

    chat = function(...) {
      self$chat_impl(...)
    },

    chat_structured = function(...) {
      self$chat_structured_impl(...)
    },

    stream = function(...) {
      self$stream_impl(...)
    },

    get_turns = function() {
      self$turns
    },

    set_turns = function(turns) {
      self$turns <- turns
      invisible(self)
    },

    last_turn = function(role = NULL) {
      if (length(self$turns) == 0L) {
        return(NULL)
      }
      self$turns[[length(self$turns)]]
    },

    get_model = function() {
      private$model@name
    },

    get_provider = function() {
      private$provider
    },

    get_model_object = function() {
      private$model
    },

    get_system_prompt = function() {
      self$system_prompt
    },

    set_system_prompt = function(value) {
      self$system_prompt <- value
      invisible(self)
    }
  ),
  private = list(
    provider = NULL,
    model = NULL
  ),
  lock_objects = FALSE,
  parent_env = globalenv()
)

new_test_chat <- function(
  ...,
  clone = NULL,
  get_turns = NULL,
  set_turns = NULL,
  last_turn = NULL,
  get_model = NULL
) {
  chat <- TestChat$new(...)
  methods <- list(
    clone = clone,
    get_turns = get_turns,
    set_turns = set_turns,
    last_turn = last_turn,
    get_model = get_model
  )
  for (name in names(methods)) {
    if (is.function(methods[[name]])) {
      override_test_chat_method(chat, name, methods[[name]])
    }
  }
  chat
}

override_test_chat_method <- function(chat, name, method) {
  if (bindingIsLocked(name, chat)) {
    unlockBinding(name, chat)
  }
  assign(name, method, envir = chat)
  lockBinding(name, chat)
  invisible(chat)
}

as_test_chat <- function(chat) {
  if (inherits(chat, "Chat") && R6::is.R6(chat)) {
    return(chat)
  }
  method_or <- function(name, default) {
    method <- tryCatch(chat[[name]], error = function(e) NULL)
    if (is.function(method)) method else default
  }
  converted <- new_test_chat(
    chat = method_or("chat", function(...) "mock response"),
    chat_structured = method_or(
      "chat_structured",
      function(...) list(answer = "mock response")
    ),
    stream = method_or("stream", function(...) character()),
    get_turns = method_or("get_turns", NULL),
    set_turns = method_or("set_turns", NULL),
    last_turn = method_or("last_turn", NULL),
    get_model = method_or("get_model", NULL)
  )
  clone <- tryCatch(chat[["clone"]], error = function(e) NULL)
  if (is.function(clone)) {
    override_test_chat_method(converted, "clone", function(deep = TRUE) {
      args <- names(formals(clone))
      cloned <- if (any(c("deep", "...") %in% args)) {
        clone(deep = deep)
      } else {
        clone()
      }
      as_test_chat(cloned)
    })
  }
  converted
}

local_chat_temperatures <- function(.env = parent.frame()) {
  observed <- new.env(parent = emptyenv())
  observed$temperatures <- numeric()
  send <- chat_structured_parts
  testthat::local_mocked_bindings(
    chat_structured_parts = function(chat, ...) {
      temperature <- chat$get_model_object()@params$temperature
      observed$temperatures <- c(
        observed$temperatures,
        temperature %||% NA_real_
      )
      send(chat, ...)
    },
    .package = "dsprrr",
    .env = .env
  )
  observed
}
