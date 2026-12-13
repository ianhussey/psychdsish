# Argument conventions shared by the exported functions

test_that("the old `root` argument still works, with a deprecation warning", {
  root <- file.path(tempdir(), paste0("psychdsish_api_", sample.int(1e6, 1)))
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  writeLines("x <- 1\nprint(x)", file.path(root, "a.R"))

  expect_warning(res <- check_unused_objects(root = root), "use `project_root`")
  expect_equal(nrow(res), 0)
  expect_warning(files <- style_all_files(root = root, dry_run = TRUE), "use `project_root`")
  expect_equal(basename(files), "a.R")
  expect_warning(check_unused_dependencies(root = root), "use `project_root`")

  expect_error(style_all_files(), "`project_root` is missing")
})

test_that("arguments are checked with clear errors", {
  missing_dir <- file.path(tempdir(), "psychdsish_does_not_exist")
  expect_error(validator(missing_dir), "Directory not found")
  expect_error(write_dataset_description(missing_dir), "Directory not found")
  expect_error(lock_raw_data(missing_dir), "Directory not found")
  expect_error(style_all_files(missing_dir), "Directory not found")
  expect_error(validator(c("a", "b")), "single path")

  root <- file.path(tempdir(), paste0("psychdsish_api2_", sample.int(1e6, 1)))
  create_project_skeleton(root, quiet = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  expect_error(validator(root, strict = "yes"), "`strict` must be TRUE or FALSE")
  expect_error(validator(root, psychds = NA), "`psychds` must be TRUE or FALSE")
  expect_error(create_project_skeleton(root, overwrite = 1), "`overwrite` must be TRUE or FALSE")
  expect_error(create_project_skeleton(c(root, root)), "single path")
  expect_error(write_dataset_description(root, name = 1), "`name` must be a single string")
  expect_error(lock_raw_data(root, update = "no"), "`update` must be TRUE or FALSE")
  expect_error(delete_project_skeleton(root, confirm = NULL), "`confirm` must be TRUE or FALSE")
})

test_that("validator() defaults to the working directory", {
  root <- file.path(tempdir(), paste0("psychdsish_api3_", sample.int(1e6, 1)))
  create_project_skeleton(root, quiet = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  old <- setwd(root)
  on.exit(setwd(old), add = TRUE)
  # macOS's /var is a link to /private/var, so compare resolved paths
  expect_equal(
    normalizePath(summary(validator())$project_root),
    normalizePath(summary(validator(root))$project_root)
  )
})

test_that("searches skip hidden directories and generated ones", {
  root <- file.path(tempdir(), paste0("psychdsish_api4_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  for (d in c("code", ".hidden", "renv", "tools", "code/_freeze")) {
    dir.create(file.path(root, d), recursive = TRUE)
    writeLines("x<-1", file.path(root, d, "f.R"))
  }
  files <- style_all_files(root, dry_run = TRUE)
  expect_equal(files, file.path(root, "code", "f.R"))
})
