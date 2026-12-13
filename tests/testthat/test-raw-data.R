# lock_raw_data() and create_project_skeleton(git = TRUE): detecting changes
# to raw data

raw_file <- function(root, name = "task-a_stage-raw_data.csv", rt = c(1, 2)) {
  path <- file.path(root, "data", "raw", name)
  write.csv(data.frame(id = seq_along(rt), rt = rt), path, row.names = FALSE)
  path
}

test_that("lock_raw_data records checksums and validator checks them", {
  root <- file.path(tempdir(), paste0("psychdsish_lock_", sample.int(1e6, 1)))
  create_project_skeleton(root, quiet = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  test <- "Raw data match their recorded checksums"

  # without git or checksums, the check is skipped with a pointer
  raw_file(root)
  res <- validator(project_root = root)
  if (!"Raw data unchanged since first committed (git)" %in% res$Test[as.character(res$Status) == "PASS"]) {
    expect_match(res$`Details / Guidance`[res$Test == test], "lock_raw_data", fixed = TRUE)
  }

  expect_message(out <- lock_raw_data(root), "1 raw data file")
  expect_equal(out$status, "added")
  expect_equal(out$path, "data/raw/task-a_stage-raw_data.csv")
  manifest <- readLines(file.path(root, "raw_data_checksums.md5"))
  expect_match(manifest, "^[0-9a-f]{32}  data/raw/task-a_stage-raw_data\\.csv$")

  res <- validator(project_root = root)
  expect_equal(as.character(res$Status[res$Test == test]), "PASS")
  expect_false("All raw data files have recorded checksums" %in% warned_tests(res))

  # a new raw file is warned about until it is recorded
  raw_file(root, "task-b_stage-raw_data.csv")
  res <- validator(project_root = root)
  expect_true("All raw data files have recorded checksums" %in% warned_tests(res))
  out <- lock_raw_data(root, quiet = TRUE)
  expect_equal(out$status[out$path == "data/raw/task-b_stage-raw_data.csv"], "added")
  expect_equal(out$status[out$path == "data/raw/task-a_stage-raw_data.csv"], "unchanged")

  # a modified raw file fails, and cannot be re-recorded by accident
  raw_file(root, rt = c(1, 99))
  res <- validator(project_root = root)
  expect_true(test %in% failed_tests(res))
  expect_match(res$`Details / Guidance`[res$Test == test], "Modified: data/raw/task-a", fixed = TRUE)
  expect_error(lock_raw_data(root), "Modified: data/raw/task-a")

  # unless that is intended
  file.remove(file.path(root, "data", "raw", "task-b_stage-raw_data.csv"))
  out <- lock_raw_data(root, update = TRUE, quiet = TRUE)
  expect_equal(out$status[out$path == "data/raw/task-a_stage-raw_data.csv"], "updated")
  expect_equal(out$status[out$path == "data/raw/task-b_stage-raw_data.csv"], "removed")
  expect_length(readLines(file.path(root, "raw_data_checksums.md5")), 1)
  expect_false(test %in% failed_tests(validator(project_root = root)))

  expect_error(lock_raw_data(file.path(root, "missing")), "not found")
})

test_that("lock_raw_data works in multi-study projects", {
  root <- file.path(tempdir(), paste0("psychdsish_lock_multi_", sample.int(1e6, 1)))
  create_project_skeleton(root, studies = 2, layout = "by_type", quiet = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  write.csv(data.frame(a = 1), file.path(root, "data", "raw", "study_2", "study-2_stage-raw_data.csv"), row.names = FALSE)
  out <- lock_raw_data(root, quiet = TRUE)
  expect_equal(out$path, "data/raw/study_2/study-2_stage-raw_data.csv")
})

test_that("git = TRUE creates a repository with the files committed", {
  skip_if(!nzchar(Sys.which("git")), "Git is not installed")
  root <- file.path(tempdir(), paste0("psychdsish_git_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  withr_env <- Sys.getenv(c("GIT_AUTHOR_NAME", "GIT_AUTHOR_EMAIL", "GIT_COMMITTER_NAME", "GIT_COMMITTER_EMAIL"), unset = NA)
  Sys.setenv(
    GIT_AUTHOR_NAME = "Test", GIT_AUTHOR_EMAIL = "test@example.com",
    GIT_COMMITTER_NAME = "Test", GIT_COMMITTER_EMAIL = "test@example.com"
  )
  on.exit(
    for (v in names(withr_env)) {
      if (is.na(withr_env[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(withr_env[v]))
    },
    add = TRUE
  )

  expect_message(create_project_skeleton(root, git = TRUE), "committed the files")
  expect_true(dir.exists(file.path(root, ".git")))
  log <- system2("git", c("-C", shQuote(root), "log", "--oneline"), stdout = TRUE)
  expect_length(log, 1)

  # the raw data check runs from the start
  raw_file(root)
  res <- validator(project_root = root)
  expect_equal(as.character(res$Status[res$Test == "Raw data unchanged since first committed (git)"]), "PASS")

  # running it again does not create a second repository
  expect_message(create_project_skeleton(root, git = TRUE), "already in a Git repository")
})

test_that("validator warns about files too large for GitHub", {
  root <- file.path(tempdir(), paste0("psychdsish_large_", sample.int(1e6, 1)))
  create_project_skeleton(root, quiet = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  test <- "No files too large for GitHub (50 MB)"
  expect_false(test %in% warned_tests(validator(project_root = root)))

  # a small threshold, so the test does not need a 50 MB file
  old <- options(psychdsish.large_file_mb = 0.05)
  on.exit(options(old), add = TRUE)
  writeLines(strrep("x", 60000), file.path(root, "data", "outputs", "fitted_models", "fit.rds"))
  res <- validator(project_root = root)
  expect_true(test %in% warned_tests(res))
  expect_match(res$`Details / Guidance`[res$Test == test], "data/outputs/fitted_models/fit.rds", fixed = TRUE)

  # ignored by git: not committed, so not a problem
  skip_if(!nzchar(Sys.which("git")), "Git is not installed")
  system2("git", c("-C", shQuote(root), "init", "-q"))
  res <- validator(project_root = root)
  expect_false(test %in% warned_tests(res))
})
