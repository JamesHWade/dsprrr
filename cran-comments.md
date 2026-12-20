## Resubmission

Thank you for the review. In response to the feedback on the previous 0.1.0
submission:

* **Examples (`\dontrun{}` -> unwrapped / `\donttest{}`):** Removed all
  `\dontrun{}` blocks across `man/*.Rd`. Fast offline examples (< 5 seconds)
  are now unwrapped and execute during `R CMD check`. Examples that require
  external LLM API credentials or the optional external `mcp-repl` executable
  now use `\donttest{}` guarded by runtime checks (e.g.,
  `nzchar(Sys.getenv("OPENAI_API_KEY"))`) so both standard checks and
  `--run-donttest` pass cleanly without credentials. Examples that adjust cache
  settings or the default chat restore the previous state and write only to
  `tempdir()`.
* **Resetting working directory / options in vignettes (`inst/doc/llms-txt.R`):**
  Updated `vignettes/llms-txt.Rmd` to restore the working directory immediately
  with `oldwd <- setwd(tempdir()); on.exit(setwd(oldwd), add = TRUE)`. Audited
  all other vignettes to ensure modified options, working directories, and
  package cache settings are restored cleanly.

This resubmission keeps version `0.1.0` because no previous submission was
published, and incorporates recent improvements from `main` (heterogeneous
parallel module execution, unified lifecycle events, OpenTelemetry tracing,
task-local execution contexts, and module-graph optimizer support).

This is the first release of dsprrr on CRAN. The spelling flags for
"Khattab et al.", "LLMs", "composable", and "optimizable" are intentional.

## Test environments

* Local macOS (arm64), R 4.6.1 (`R CMD check --as-cran --run-donttest`, `NOT_CRAN=false`)
* GitHub Actions (`ubuntu-latest` R release and oldrel-1, `macos-latest` R release, `windows-latest` R release)

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new release.

## Bundled files

The Shiny demo includes rebuilt JavaScript and CSS assets. Complete
third-party notices are in `inst/THIRD-PARTY-NOTICES.md`; a generated manifest
records the locked dependency versions and source/output hashes. Locally
copied UI components and source excerpts in recorded traces are attributed
separately, including the limits of their historical revision metadata.

## Method references

The DESCRIPTION cites the 'DSPy' framework that motivates the package's
declarative language-model programming and optimization interfaces.

## Downstream dependencies

There are currently no downstream CRAN dependencies.
