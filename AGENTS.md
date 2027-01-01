## This package

dsprrr is an R package. Use a feature branch, preserve existing edits, and
keep each PR focused on one change. Leave merging to the maintainer.

Use GitHub Stacks for dependent PRs. Run `gh stack submit` for a new stack or
`gh stack link` with existing PR numbers from bottom to top. Verify the order
with `gh stack view` in a stack checkout and review each diff against its base.

### R style and tests

- Follow the [tidyverse style guide](https://style.tidyverse.org/) and nearby
  code. Use `snake_case`, `<-`, the base pipe `|>` and two-space indentation.
  Use `\(x) ...` for short anonymous functions and `function(x) { ... }` for
  multiline bodies. Check the minimum R version in `DESCRIPTION`.
- Keep cleanup local and reuse existing files. Preserve public arguments,
  defaults, return types and condition classes during refactors. Use `cli`
  for user-facing diagnostics.
- Add a focused regression test next to related cases in
  `tests/testthat/test-<name>.R`. Prefer specific testthat expectations.
  Use `new_test_chat()` for offline model calls and `.cache = FALSE` when
  counting calls. Review snapshot changes individually.
- Edit roxygen in `R/` and run `devtools::document()` to update `man/` and
  `NAMESPACE`. Index new public topics in `_pkgdown.yml`. Describe user-facing
  changes in `NEWS.md` with the issue number.

For input validation and deprecations, consult
`usethis::learn_tidy_skill("arg-checking")` or
`usethis::learn_tidy_skill("deprecate")`, respectively.

### Checks

From the package root, use `devtools::load_all()` to explore a change and
`devtools::test(filter = "^module-rag$", stop_on_failure = TRUE)` to run one
test file. Replace `module-rag` with the relevant test name.

Test files run in parallel, each in one of several worker processes. testthat
starts 2 workers by default. Set `TESTTHAT_CPUS` to use more, or
`TESTTHAT_PARALLEL=false` to run one file at a time when debugging. An `Ncpus`
option in your `.Rprofile` overrides `TESTTHAT_CPUS`. Files finish in any
order, so each one must pass alone: don't rely on state left by another file,
fixed ports, or paths outside `tempdir()`. When a new file takes more than about
15 seconds, add it to `Config/testthat/start-first` in `DESCRIPTION`.

Format edited files with Air. In a clean, isolated checkout
you can run `air format .`. Before submitting package changes, run the checks
below. Match the Jarl version pinned in `.github/workflows/jarl.yaml`
(currently 0.6.0). Version 0.5.0 cannot read this project's per-file ignores.

```sh
air format --check .
jarl check R tests/testthat
TESTTHAT_CPUS=4 Rscript -e 'devtools::test(stop_on_failure = TRUE)'
TESTTHAT_CPUS=4 Rscript -e 'devtools::check(error_on = "warning")'
Rscript -e 'pkgdown::check_pkgdown()'
Rscript -e 'pkgdown::build_site(preview = FALSE)'
git diff --check
git diff --cached --check
```

Inspect check notes and report failures, skips and any checks left pending.
The full suite needs local mirai workers. Keep the developer test suite
enabled when checking the package (`NOT_CRAN=true`, the devtools default).
Review `git status --short` and the staged diff. Keep caches, logs, local
settings, generated sites and unrelated formatting out of the PR.
