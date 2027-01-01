# This file is part of the standard setup for testthat.
# It is recommended that you do not modify it.
#
# Where should you do additional test configuration?
# Learn more about the roles of various files in:
# * https://r-pkgs.org/testing-design.html#sec-tests-files-overview
# * https://testthat.r-lib.org/articles/special-files.html

library(testthat)
library(dsprrr)

# Keep CRAN checks within the Windows time budget. Core contracts and
# representative integration checks run here; developer checks (including
# CI) run every file with NOT_CRAN=true.
cran_files <- c(
  "accessors",
  "artifact-phases",
  "assertion",
  "async-result-contract",
  "compile",
  "decision",
  "ellmer-compat",
  "file-identity",
  "history",
  "input",
  "inspect",
  "interpolate",
  "metric-feedback",
  "metrics",
  "module-fn",
  "optimization-result",
  "optimizer-accessors",
  "optimizer-evaluation-phases",
  "parallel-batch-phases",
  "pipeline",
  "predict",
  "react-submit",
  "reasoning-mode",
  "rlm-phases",
  "rlm-predictor-contract",
  "signature",
  "signature-parser",
  "signature-transforms",
  "storage-contract",
  "streaming",
  "teleprompter",
  "trace-context",
  "traces",
  "utils"
)

# Test files run in parallel (see Config/testthat/parallel in DESCRIPTION), and
# the check reporter prints nothing until every file is done. Log each file as
# it starts and finishes, so a run stopped by a timeout shows which files were
# still running: those with a "start" line and no "done" line. At the end, log
# the most files that ran at once, which is the number of workers really used.
FileLogReporter <- R6::R6Class(
  "FileLogReporter",
  inherit = testthat::CheckReporter,
  public = list(
    current = NULL,
    started = list(),
    running = 0L,
    peak = 0L,
    initialize = function(...) {
      super$initialize(...)
      # Ask testthat to send events as they happen, not when a file ends.
      self$capabilities$parallel_updates <- TRUE
    },
    # With live events, testthat calls this before every event to say which
    # file the event belongs to, so only the first call is a real start.
    start_file = function(filename) {
      self$current <- filename
      if (is.null(self$started[[filename]])) {
        self$started[[filename]] <- Sys.time()
        self$running <- self$running + 1L
        self$peak <- max(self$peak, self$running)
        private$log("start", filename)
      }
    },
    end_file = function() {
      self$running <- self$running - 1L
      elapsed <- difftime(
        Sys.time(),
        self$started[[self$current]],
        units = "secs"
      )
      private$log("done ", self$current, sprintf(" (%.0fs)", elapsed))
    },
    end_reporter = function() {
      self$cat_line("Test workers used: ", self$peak)
      super$end_reporter()
    }
  ),
  private = list(
    log = function(event, filename, suffix = "") {
      time <- format(Sys.time(), "%H:%M:%S")
      self$cat_line("[", time, "] ", event, " ", filename, suffix)
    }
  )
)

if (isTRUE(as.logical(Sys.getenv("NOT_CRAN")))) {
  test_check("dsprrr", reporter = FileLogReporter$new())
} else {
  # Anchor both ends so an integration suite with a related name does not
  # accidentally become part of the time-bounded tier.
  filter <- paste0("^(", paste(cran_files, collapse = "|"), ")$")
  test_check("dsprrr", filter = filter)
}
