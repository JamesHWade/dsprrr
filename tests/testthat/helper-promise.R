settle_promise <- function(promise, timeout = 10) {
  state <- new.env(parent = emptyenv())
  state$done <- FALSE
  state$value <- NULL
  state$error <- NULL
  observer <- promises::then(
    promise,
    onFulfilled = function(value) {
      state$value <- value
      state$done <- TRUE
      NULL
    },
    onRejected = function(error) {
      state$error <- error
      state$done <- TRUE
      NULL
    }
  )
  deadline <- Sys.time() + timeout
  while (!state$done && Sys.time() < deadline) {
    later::run_now(0.05)
  }
  invisible(observer)
  if (!state$done) {
    stop("async test promise did not settle", call. = FALSE)
  }
  list(value = state$value, error = state$error)
}

promise_value <- function(promise) {
  outcome <- settle_promise(promise)
  if (!is.null(outcome$error)) {
    stop(outcome$error)
  }
  outcome$value
}
