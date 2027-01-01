# Process-level lookups that keep checkpoint, trial log and artifact writes fast

local_clear_owner_ids <- function(frame = parent.frame()) {
  clear <- function() {
    rm(
      list = ls(.effective_owner_ids, all.names = TRUE),
      envir = .effective_owner_ids
    )
  }
  clear()
  withr::defer(clear(), envir = frame)
}

test_that("the effective owner is looked up once per account name", {
  skip_on_os("windows")
  local_clear_owner_ids()
  effective_user <- Sys.info()[["effective_user"]]
  lookups <- 0L
  local_mocked_bindings(
    user_ids = function() {
      lookups <<- lookups + 1L
      data.frame(
        user_id = c(4321L, 1L),
        user_name = c(effective_user, "another-account")
      )
    },
    .package = "fs"
  )

  expect_identical(cache_effective_owner_id(), 4321L)
  expect_identical(cache_effective_owner_id(), 4321L)
  expect_identical(lookups, 1L)
  expect_identical(ls(.effective_owner_ids), effective_user)
})

test_that("failed and ambiguous owner lookups are retried, not remembered", {
  skip_on_os("windows")
  local_clear_owner_ids()
  effective_user <- Sys.info()[["effective_user"]]
  users <- NULL
  local_mocked_bindings(
    user_ids = function() users %||% stop("directory unavailable"),
    .package = "fs"
  )

  expect_identical(cache_effective_owner_id(), NA_integer_)
  users <- data.frame(user_id = c(1L, 2L), user_name = effective_user)
  expect_identical(cache_effective_owner_id(), NA_integer_)
  users <- data.frame(user_id = 7L, user_name = effective_user)
  expect_identical(cache_effective_owner_id(), 7L)
})

test_that("path ownership and modes are read again after an owner lookup", {
  skip_on_os("windows")
  directory <- local_private_storage_dir()
  file <- file.path(directory, "entry.rds")
  saveRDS(1, file)
  Sys.chmod(file, "0600", use_umask = FALSE)
  trust <- cache_directory_identity(directory)
  expect_true(cache_private_file_identity(file, trust)$ok)

  Sys.chmod(file, "0644", use_umask = FALSE)
  expect_false(cache_private_file_identity(file, trust)$ok)
})

test_that("private file checks still reject a symbolic link to a good file", {
  skip_on_os("windows")
  directory <- local_private_storage_dir()
  target <- file.path(directory, "target.rds")
  link <- file.path(directory, "link.rds")
  saveRDS(1, target)
  Sys.chmod(target, "0600", use_umask = FALSE)
  file.symlink(target, link)

  trust <- cache_directory_identity(directory)
  expect_true(cache_private_file_identity(target, trust)$ok)
  checked <- cache_private_file_identity(link, trust)
  expect_false(checked$ok)
  expect_match(checked$reason, "not a regular file")

  linked_directory <- file.path(directory, "linked")
  real_directory <- file.path(directory, "real")
  dir.create(real_directory, mode = "0700")
  file.symlink(real_directory, linked_directory)
  expect_type(trial_log_directory_identity(real_directory), "list")
  expect_null(trial_log_directory_identity(linked_directory))
})

test_that("remembered credential verdicts match the patterns they came from", {
  names <- c(
    "score",
    "openaiAPIKey",
    "apiKeyboard",
    "token",
    "Token",
    "tokens",
    "client_secret",
    "secretary",
    NA,
    "",
    "caf\u00e9_token",
    "caf\u00e9",
    strrep("token_", 40),
    "line\ntoken",
    "token"
  )
  expected <- artifact_match_secret_name(names)
  expect_true(any(expected) && !all(expected))

  expect_identical(artifact_is_secret_name(names), expected)
  expect_identical(artifact_is_secret_name(names), expected)
  expect_identical(artifact_is_secret_name(rev(names)), rev(expected))
  expect_identical(
    vapply(names, artifact_is_secret_name, logical(1), USE.NAMES = FALSE),
    expected
  )
})

test_that("the table of credential verdicts stays bounded", {
  artifact_is_secret_name(sprintf("field_%d", 1:5100))
  artifact_is_secret_name("score")
  expect_lt(length(.secret_name_verdicts$known), 10L)
  expect_true(artifact_is_secret_name("api_key"))
})

test_that("a name seen as safe does not hide a credential beside it", {
  expect_identical(
    optimizer_checkpoint_sanitize(list(score = 1)),
    list(score = 1)
  )
  for (attempt in 1:2) {
    expect_error(
      optimizer_checkpoint_sanitize(list(score = 1, api_key = "x")),
      class = "dsprrr_optimizer_checkpoint_unsafe_value"
    )
  }
})

test_that("loaded package versions match the installed metadata", {
  for (package in c("base", "dsprrr", "ellmer", "R6", "S7")) {
    expect_identical(
      as.character(loaded_package_version(package)),
      as.character(utils::packageVersion(package))
    )
  }
  expect_error(
    loaded_package_version("dsprrrMissingPackage"),
    class = "packageNotFoundError"
  )
})

test_that("a journal altered after publication is rejected", {
  directory <- local_private_storage_dir()
  log <- TrialLog$new("search", log_dir = directory)
  log$add_trial(create_trial("search", trial_id = "first"))
  withr::local_options(
    dsprrr.trial_log_publication_hook = function(phase, path, ...) {
      if (phase == "after_publish" && basename(path) == "trials.jsonl") {
        size <- file.size(path)
        writeBin(as.raw(rep(0x20, size)), path)
      }
    }
  )
  expect_error(
    log$add_trial(create_trial("search", trial_id = "second")),
    class = "dsprrr_trial_log_append_error"
  )
})

test_that("installed journal bytes are compared after the staged file parsed", {
  path <- file.path(local_private_storage_dir(), "trials.jsonl")
  original <- trial_log_read_raw
  reads <- 0L
  local_mocked_bindings(
    trial_log_read_raw = function(path, guard, ...) {
      reads <<- reads + 1L
      bytes <- original(path, guard, ...)
      if (reads == 2L) {
        # Still a valid journal, but not the one that was written.
        bytes <- charToRaw(sub("third", "other", rawToChar(bytes)))
      }
      bytes
    }
  )
  expect_error(
    write_trials_jsonl(list(create_trial("search", trial_id = "third")), path),
    class = "dsprrr_trial_log_verification_error"
  )
  expect_identical(reads, 2L)
})
