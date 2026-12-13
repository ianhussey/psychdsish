# Round-trip tests entirely inside tempdir(): build a skeleton, check the
# validator's results, and exercise the safety guards of the deleter.

make_skeleton <- function() {
  root <- file.path(
    tempdir(),
    paste0("psychdsish_test_", as.integer(Sys.time()), "_", sample.int(1e6, 1))
  )
  dir.create(root, showWarnings = FALSE, recursive = TRUE)
  create_project_skeleton(project_root = root, overwrite = TRUE, quiet = TRUE)
  root
}

# replace the template README so the placeholder check passes
customise_readme <- function(root) {
  writeLines(
    c("# My study", "", "Aims, data sources, and reproduction steps."),
    file.path(root, "README.md")
  )
}

git_run <- function(root, ...) {
  system2("git", c("-C", shQuote(root), ...), stdout = FALSE, stderr = FALSE)
}

git_init <- function(root) {
  git_run(root, "init", "-q")
  git_run(root, "config", "user.email", "test@example.com")
  git_run(root, "config", "user.name", "test")
}

test_that("create_project_skeleton builds the expected directories and files", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  expected_dirs <- c(
    "code",
    "data",
    "data/raw",
    "data/processed",
    "data/outputs",
    "data/outputs/plots",
    "data/outputs/fitted_models",
    "data/outputs/results",
    "methods",
    "reports",
    "preregistration"
  )
  for (d in expected_dirs) {
    expect_true(dir.exists(file.path(root, d)), info = d)
  }

  expect_true(file.exists(file.path(root, ".gitignore")))
  expect_true(file.exists(file.path(root, "LICENSE")))
  expect_true(file.exists(file.path(root, "_quarto.yml")))
  expect_true(file.exists(file.path(root, "CITATION.cff")))
  expect_true(file.exists(file.path(root, paste0(basename(root), ".Rproj"))))
  for (f in c("project_creator.qmd", "project_validator.qmd", "style_all_files.qmd")) {
    expect_true(file.exists(file.path(root, "tools", f)), info = f)
  }
  expect_true(any(tolower(list.files(root)) == "readme.md"))
})

test_that("a fresh skeleton fails only the README placeholder check", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  res <- validator(project_root = root)

  expect_s3_class(res, "data.frame")
  expect_true(all(c("Test", "Status") %in% names(res)))
  expect_equal(
    failed_tests(res),
    "README has been customised (no template placeholders)"
  )
  # not a git repository (nor raw data checksums), nothing rendered, and no
  # data files yet
  expect_equal(summary(res)$n_skip, 7L)
  expect_equal(summary(res)$n_warn, 0L)

  customise_readme(root)
  expect_true(summary(validator(project_root = root))$passed)
})

test_that("delete_project_skeleton enforces the sentinel safety check", {
  bare <- file.path(tempdir(), paste0("psychdsish_bare_", sample.int(1e6, 1)))
  dir.create(bare, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(bare, recursive = TRUE, force = TRUE), add = TRUE)

  # No sentinel file present -> refuse before doing anything.
  expect_error(
    delete_project_skeleton(project_root = bare, confirm = FALSE),
    "sentinel"
  )
  expect_true(dir.exists(bare))
})

test_that("delete_project_skeleton aborts when the current file cannot be detected", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  # The deleter refuses to run unless it can identify its calling file, so that
  # it never removes the running script. Under test_check() no current file is
  # detectable, so it must abort and leave the skeleton untouched.
  expect_error(
    delete_project_skeleton(project_root = root, confirm = FALSE),
    "Could not detect the current file"
  )
  expect_true(dir.exists(root))
})

test_that("create_project_skeleton respects rproj = FALSE and existing .Rproj files", {
  root <- file.path(tempdir(), paste0("psychdsish_rproj_", sample.int(1e6, 1)))
  dir.create(root, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  create_project_skeleton(project_root = root, rproj = FALSE, quiet = TRUE)
  expect_length(list.files(root, pattern = "\\.Rproj$"), 0)

  file.create(file.path(root, "existing.Rproj"))
  create_project_skeleton(project_root = root, quiet = TRUE)
  expect_equal(list.files(root, pattern = "\\.Rproj$"), "existing.Rproj")
})

test_that("create_project_skeleton reports created, skipped, and overwritten files", {
  root <- file.path(tempdir(), paste0("psychdsish_status_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  expect_message(
    first <- create_project_skeleton(project_root = root),
    "skipped 0 existing files"
  )
  expect_true(all(first$status == "created"))
  expect_true(all(c(".gitignore", ".gitattributes", "LICENSE") %in% first$path))
  # paths are relative to the project root, on every platform
  expect_false(any(startsWith(first$path, "/")))
  expect_true(file.exists(file.path(root, "data", "raw", ".gitkeep")))

  expect_message(
    second <- create_project_skeleton(project_root = root),
    "use overwrite = TRUE"
  )
  expect_true(all(second$status[second$type == "file"] == "skipped"))
  expect_true(all(second$status[second$type == "dir"] == "exists"))

  third <- create_project_skeleton(
    project_root = root,
    overwrite = TRUE,
    quiet = TRUE
  )
  expect_true(all(third$status[third$type == "file"] == "overwritten"))
  expect_silent(create_project_skeleton(project_root = root, quiet = TRUE))
})

test_that("create_project_skeleton respects quarto_yml = FALSE", {
  root <- file.path(tempdir(), paste0("psychdsish_noquarto_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  create_project_skeleton(project_root = root, quarto_yml = FALSE, quiet = TRUE)
  expect_false(file.exists(file.path(root, "_quarto.yml")))

  readme <- readLines(file.path(root, "README.md"), warn = FALSE)
  expect_false(any(grepl("_quarto.yml", readme, fixed = TRUE)))
})

test_that("validator print, summary, and strict mode work", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)

  res <- validator(project_root = root)
  expect_s3_class(res, "psychdsish_validation")
  expect_true(summary(res)$passed)
  expect_equal(summary(res)$n_fail, 0L)
  expect_output(print(res), "All [0-9]+ checks passed")
  expect_no_error(validator(project_root = root, strict = TRUE))

  # introduce a failure: a filename containing a space
  file.create(file.path(root, "methods", "bad name.docx"))
  res <- validator(project_root = root)
  expect_false(summary(res)$passed)
  expect_equal(summary(res)$n_fail, 1L)
  expect_output(print(res), "1 of [0-9]+ checks failed")
  expect_output(print(res), "bad name.docx")
  expect_error(
    validator(project_root = root, strict = TRUE),
    "No spaces in filenames"
  )
})

test_that("RStudio project template binding creates a valid skeleton", {
  root <- file.path(tempdir(), paste0("psychdsish_template_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  dcf <- system.file(
    "rstudio", "templates", "project", "psychdsish.dcf",
    package = "psychdsish"
  )
  expect_true(nzchar(dcf))
  expect_equal(unname(read.dcf(dcf)[1, "Binding"]), "create_psychdsish_project")

  create_psychdsish_project(root, quarto_yml = FALSE)
  expect_true(file.exists(file.path(root, paste0(basename(root), ".Rproj"))))
  expect_false(file.exists(file.path(root, "_quarto.yml")))
  expect_equal(
    failed_tests(validator(project_root = root)),
    "README has been customised (no template placeholders)"
  )
})

test_that("validator flags setwd() and absolute paths only in R code", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)

  qmd <- file.path(root, "code", "analysis.qmd")
  # prose, comments, and URLs are not flagged
  cat(
    "\nSee `setwd(\"~/x\")` in prose.\n",
    "```{r}",
    "# setwd(\"~/in/a/comment\")",
    "url <- \"https://example.com/data\"",
    "```\n",
    file = qmd, append = TRUE, sep = "\n"
  )
  expect_true(summary(validator(project_root = root))$passed)

  cat(
    "```{r}",
    "setwd(\"~/project\")",
    "d <- read.csv(\"C:/Users/me/data.csv\")",
    "```\n",
    file = qmd, append = TRUE, sep = "\n"
  )
  writeLines("x <- read.csv('/Users/me/x.csv')", file.path(root, "code", "helpers.R"))
  res <- validator(project_root = root)
  expect_setequal(
    failed_tests(res),
    c("No setwd() calls in code", "No absolute file paths in code")
  )
  details <- res$`Details / Guidance`[res$Test == "No absolute file paths in code"]
  expect_match(details, "code/helpers.R:1", fixed = TRUE)
  expect_match(details, "code/analysis.qmd:", fixed = TRUE)
})

test_that("validator flags stale .html files", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)

  qmd <- file.path(root, "code", "analysis.qmd")
  html <- file.path(root, "code", "analysis.html")
  writeLines("<html></html>", html)
  Sys.setFileTime(qmd, Sys.time() - 60)
  expect_true(summary(validator(project_root = root))$passed)

  Sys.setFileTime(html, Sys.time() - 120)
  expect_equal(
    failed_tests(validator(project_root = root)),
    "Rendered .html files are up to date with their .qmd"
  )
})

test_that("validator flags raw data changed since first committed", {
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)
  git_init(root)

  writeLines("a,b", file.path(root, "data", "raw", "raw.csv"))
  git_run(root, "add", "-A")
  git_run(root, "commit", "-q", "-m", "initial")
  res <- validator(project_root = root)
  expect_true(summary(res)$passed)
  expect_equal(
    as.character(res$Status[res$Test == "Raw data unchanged since first committed (git)"]),
    "PASS"
  )

  # adding new raw files is fine
  writeLines("c,d", file.path(root, "data", "raw", "raw_2.csv"))
  expect_true(summary(validator(project_root = root))$passed)

  # modifying a committed raw file is not (even before committing)
  writeLines("a,b,c", file.path(root, "data", "raw", "raw.csv"))
  res <- validator(project_root = root)
  expect_equal(failed_tests(res), "Raw data unchanged since first committed (git)")
  details <- res$`Details / Guidance`[res$Status == "FAIL"]
  expect_match(details, "data/raw/raw.csv", fixed = TRUE)
  expect_match(details, "git history", fixed = TRUE)

  # still flagged once committed
  git_run(root, "commit", "-q", "-a", "-m", "modify raw")
  expect_equal(
    failed_tests(validator(project_root = root)),
    "Raw data unchanged since first committed (git)"
  )
})

test_that("validator addin prints results and builds the Viewer table", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  addins <- system.file("rstudio", "addins.dcf", package = "psychdsish")
  expect_true(nzchar(addins))
  expect_equal(unname(read.dcf(addins)[1, "Binding"]), "validator_addin")

  expect_output(
    res <- validator_addin(project_root = root, viewer = FALSE),
    "1 of [0-9]+ checks failed"
  )
  expect_s3_class(res, "psychdsish_validation")

  html <- paste(validation_html(res), collapse = "\n")
  expect_match(html, "<tr class=\"fail\">", fixed = TRUE)
  expect_match(html, "<tr class=\"skip\">", fixed = TRUE)
  expect_match(html, "README has been customised", fixed = TRUE)
  expect_match(html, "&#39;|'# Project Title'")
})

test_that("validator checks processed data files have completed codebooks", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)
  processed <- file.path(root, "data", "processed")

  write.csv(data.frame(x = 1:3), file.path(processed, "study_1_data.csv"))
  saveRDS(data.frame(x = 1:3), file.path(processed, "study_2.rds"))
  res <- validator(project_root = root)
  expect_equal(failed_tests(res), "Every data file has a codebook")
  details <- res$`Details / Guidance`[res$Status == "FAIL"]
  expect_match(details, "study_1_data.csv", fixed = TRUE)
  expect_match(details, "study_2.rds", fixed = TRUE)

  # codebooks matched by name, with any extension; placeholders flagged
  write.csv(
    data.frame(
      variable = "x",
      description = "TO BE COMPLETED MANUALLY",
      units = "none",
      coding = "TO BE COMPLETED MANUALLY"
    ),
    file.path(processed, "study_1_codebook.csv"),
    row.names = FALSE
  )
  file.create(file.path(processed, "study_2_codebook.xlsx"))
  res <- validator(project_root = root)
  expect_equal(
    failed_tests(res),
    "Codebooks are completed (no 'TO BE COMPLETED MANUALLY')"
  )
  expect_match(
    res$`Details / Guidance`[res$Status == "FAIL"],
    "description: 1, coding: 1",
    fixed = TRUE
  )

  write.csv(
    data.frame(variable = "x", description = "Score", units = "none", coding = "none"),
    file.path(processed, "study_1_codebook.csv"),
    row.names = FALSE
  )
  expect_true(summary(validator(project_root = root))$passed)
})

test_that("processing.qmd codebook chunk creates and updates a codebook", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  # extract the codebook chunk from the template and run it in code/
  lines <- readLines(file.path(root, "code", "processing.qmd"))
  start <- grep("#| label: codebook", lines, fixed = TRUE)
  end <- start + which(lines[(start + 1):length(lines)] == "```")[1]
  chunk <- lines[(start + 1):(end - 1)]
  old_wd <- setwd(file.path(root, "code"))
  on.exit(setwd(old_wd), add = TRUE)
  run_chunk <- function(data_processed) {
    eval(parse(text = chunk), envir = environment())
  }

  run_chunk(data.frame(id = 1:3, age = c(20, NA, 30)))
  path <- file.path(root, "data", "processed", "stage-processed_codebook.csv")
  cb <- read.csv(path, colClasses = "character")
  expect_equal(cb$variable, c("id", "age"))
  expect_equal(cb$values, c("1 to 3", "20 to 30"))
  expect_true(all(cb$description == "TO BE COMPLETED MANUALLY"))

  # manual entries are kept; new variables added; removed ones dropped
  cb$description[cb$variable == "age"] <- "Age in years"
  write.csv(cb, path, row.names = FALSE)
  expect_message(
    run_chunk(data.frame(age = c(20, NA, 30), group = c("a", "b", "a"))),
    "id"
  )
  cb <- read.csv(path, colClasses = "character")
  expect_equal(cb$variable, c("age", "group"))
  expect_equal(cb$description, c("Age in years", "TO BE COMPLETED MANUALLY"))
  expect_equal(cb$values[cb$variable == "group"], "a; b")
})

make_multi <- function(layout, studies = 2) {
  root <- file.path(
    tempdir(),
    paste0("psychdsish_", layout, "_", sample.int(1e6, 1))
  )
  create_project_skeleton(
    project_root = root,
    studies = studies,
    layout = layout,
    quiet = TRUE
  )
  root
}

test_that("layout helpers map folders and relative paths", {
  expect_equal(psychdsish:::layout_path("data/raw", "study_2", "by_study"), "study_2/data/raw")
  expect_equal(psychdsish:::layout_path("data/raw", "study_2", "by_type"), "data/raw/study_2")
  expect_equal(psychdsish:::layout_path("reports", "study_2", "by_type"), "reports")
  expect_equal(psychdsish:::layout_path("data", "study_2", "by_type"), "data")
  expect_equal(psychdsish:::rel_path("study_1/code", "study_1/data/raw"), "../data/raw")
  expect_equal(
    psychdsish:::rel_path("code/study_1", "data/processed/study_1"),
    "../../data/processed/study_1"
  )
  expect_equal(
    psychdsish:::sort_studies(c("study_10", "study_2", "study_1")),
    c("study_1", "study_2", "study_10")
  )
  expect_error(create_project_skeleton(tempdir(), studies = 0), "studies")
})

test_that("multi-study by_study skeleton is created and validated", {
  root <- make_multi("by_study")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  for (s in c("study_1", "study_2")) {
    expect_true(file.exists(file.path(root, s, "code", "processing.qmd")))
    expect_true(file.exists(file.path(root, s, "data", "raw", ".gitkeep")))
    expect_true(dir.exists(file.path(root, s, "data", "outputs", "plots")))
    expect_true(dir.exists(file.path(root, s, "methods")))
  }
  expect_true(dir.exists(file.path(root, "reports")))
  expect_false(dir.exists(file.path(root, "code")))
  expect_false(dir.exists(file.path(root, "data")))

  yml <- readLines(file.path(root, "_quarto.yml"))
  expect_equal(
    trimws(sub("^\\s*- ", "", grep("^\\s*- ", yml, value = TRUE))),
    c(
      "study_1/code/processing.qmd",
      "study_1/code/analysis.qmd",
      "study_2/code/processing.qmd",
      "study_2/code/analysis.qmd"
    )
  )
  creator <- readLines(file.path(root, "tools", "project_creator.qmd"))
  expect_true(any(grepl('studies = 2, layout = "by_study"', creator, fixed = TRUE)))
  processing <- readLines(file.path(root, "study_1", "code", "processing.qmd"))
  expect_true(any(grepl(
    '"../data/processed/study-1_stage-processed_codebook.csv"',
    processing,
    fixed = TRUE
  )))
  expect_true(any(grepl("study_*/data/outputs/plots/*", readLines(file.path(root, ".gitignore")), fixed = TRUE)))

  res <- validator(project_root = root)
  expect_equal(summary(res)$layout, "by_study")
  expect_equal(summary(res)$studies, c("study_1", "study_2"))
  expect_equal(
    failed_tests(res),
    "README has been customised (no template placeholders)"
  )
  expect_output(print(res), "by study", fixed = TRUE)

  # data files belong in each study's data/; combined analyses may use code/
  customise_readme(root)
  dir.create(file.path(root, "code"))
  writeLines("x <- 1", file.path(root, "code", "combined.qmd"))
  # ... once it is added to the render list
  expect_true("Every .qmd in code/ is listed in _quarto.yml" %in% failed_tests(validator(project_root = root)))
  yml <- readLines(file.path(root, "_quarto.yml"))
  last <- max(grep("^    - ", yml))
  writeLines(append(yml, "    - code/combined.qmd", after = last), file.path(root, "_quarto.yml"))
  expect_true(summary(validator(project_root = root))$passed)
  writeLines("a", file.path(root, "study_1", "code", "oops.csv"))
  expect_true("No data files stored under study_*/code or code" %in% failed_tests(validator(project_root = root)))
})

test_that("multi-study by_type skeleton is created and validated", {
  root <- make_multi("by_type")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  for (s in c("study_1", "study_2")) {
    expect_true(file.exists(file.path(root, "code", s, "analysis.qmd")))
    expect_true(file.exists(file.path(root, "data", "raw", s, ".gitkeep")))
    expect_true(dir.exists(file.path(root, "data", "outputs", "results", s)))
    expect_true(dir.exists(file.path(root, "preregistration", s)))
  }
  expect_false(dir.exists(file.path(root, "study_1")))
  processing <- readLines(file.path(root, "code", "study_2", "processing.qmd"))
  expect_true(any(grepl(
    '"../../data/processed/study_2/study-2_stage-processed_codebook.csv"',
    processing,
    fixed = TRUE
  )))
  expect_true(any(grepl("Study 2: processing", processing, fixed = TRUE)))
  readme <- readLines(file.path(root, "README.md"))
  expect_true(any(grepl("`code/study_1/processing.qmd`", readme, fixed = TRUE)))
  expect_false(any(grepl("@@", readme, fixed = TRUE)))

  res <- validator(project_root = root)
  expect_equal(summary(res)$layout, "by_type")
  expect_equal(
    failed_tests(res),
    "README has been customised (no template placeholders)"
  )

  # correctly placed data files pass; data under code/ fails
  customise_readme(root)
  writeLines("a", file.path(root, "data", "raw", "study_2", "raw.csv"))
  writeLines("a", file.path(root, "data", "outputs", "results", "study_1", "table.csv"))
  expect_true(summary(validator(project_root = root))$passed)
  writeLines("a", file.path(root, "code", "study_1", "oops.csv"))
  expect_setequal(
    failed_tests(validator(project_root = root)),
    c("All .csv files reside in data", "No data files stored under code")
  )
})

test_that("re-running with more studies adds studies without changing others", {
  root <- make_multi("by_study")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  res <- create_project_skeleton(
    project_root = root,
    studies = 3,
    layout = "by_study",
    quiet = TRUE
  )
  expect_true(file.exists(file.path(root, "study_3", "code", "analysis.qmd")))
  expect_equal(
    res$status[res$path == "study_3/code/analysis.qmd"],
    "created"
  )
  expect_equal(res$status[res$path == "study_1/code/analysis.qmd"], "skipped")
  expect_equal(summary(validator(project_root = root))$studies, paste0("study_", 1:3))
})

test_that("RStudio template binding passes the number of studies and layout", {
  root <- file.path(tempdir(), paste0("psychdsish_template_multi_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)

  create_psychdsish_project(root, studies = "2", layout = "by_type")
  expect_true(dir.exists(file.path(root, "code", "study_2")))
  expect_error(create_psychdsish_project(root, studies = "two"), "whole number")
})

test_that("validator ignores hidden and tool-generated directories (#4)", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)

  # files generated by RStudio, Quarto, renv, and git
  generated <- file.path(
    root,
    c(
      ".Rproj.user/shared/notebooks/x/1/s/abc",
      ".quarto/idx",
      "renv/library",
      "_freeze/analysis"
    )
  )
  for (d in generated) dir.create(d, recursive = TRUE)
  writeLines("a", file.path(generated[1], "00000f.csv"))
  writeLines("a", file.path(root, ".Rproj.user", "notebook.R"))
  writeLines("a", file.path(generated[3], "pkg.rds"))
  writeLines("a", file.path(generated[4], "plot.png"))

  expect_true(summary(validator(project_root = root))$passed)

  # the project's own hidden files are still checked
  expect_equal(
    as.character(
      validator(project_root = root)$Status[
        validator(project_root = root)$Test == "Has .gitignore"
      ]
    ),
    "PASS"
  )
  file.remove(file.path(root, ".gitignore"))
  expect_true("Has .gitignore" %in% failed_tests(validator(project_root = root)))

  # exclude_dirs can be extended
  dir.create(file.path(root, "scratch"))
  writeLines("a", file.path(root, "scratch", "tmp.csv"))
  expect_true("All .csv files reside in data" %in% failed_tests(validator(project_root = root)))
  expect_false(
    "All .csv files reside in data" %in%
      failed_tests(validator(project_root = root, exclude_dirs = "scratch"))
  )
})

test_that("title, authors, and license replace the placeholders", {
  root <- file.path(tempdir(), paste0("psychdsish_meta_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  create_project_skeleton(
    root,
    title = "Stroop \"replication\"",
    authors = c(
      person("Ian", "Hussey", comment = c(ORCID = "0000-0001-8906-7559")),
      person("Jane", "Doe")
    ),
    license = "MIT",
    quiet = TRUE
  )

  cff <- yaml::read_yaml(file.path(root, "CITATION.cff"))
  expect_equal(cff$title, "Stroop \"replication\"")
  expect_equal(cff$authors[[1]]$`family-names`, "Hussey")
  expect_equal(cff$authors[[1]]$orcid, "https://orcid.org/0000-0001-8906-7559")
  expect_equal(cff$authors[[2]]$`given-names`, "Jane")
  expect_null(cff$authors[[2]]$orcid)
  expect_equal(cff$license, "MIT")

  expect_match(readLines(file.path(root, "LICENSE"))[1], "MIT License")
  expect_match(paste(readLines(file.path(root, "LICENSE")), collapse = "\n"), "Ian Hussey, Jane Doe")
  readme <- readLines(file.path(root, "README.md"))
  expect_equal(readme[1], "# Stroop \"replication\"")
  expect_true(any(grepl("^Hussey, I\\., & Doe, J\\. \\([0-9]{4}\\)\\. Stroop", readme)))
  expect_true("MIT (see `LICENSE`)." %in% readme)
  processing <- readLines(file.path(root, "code", "processing.qmd"))
  expect_true("author: \"Ian Hussey, Jane Doe\"" %in% processing)
  expect_true("  name = \"Stroop \\\"replication\\\"\"," %in% processing)

  # the README placeholders that remain are still reported
  res <- validator(project_root = root)
  expect_match(
    res$`Details / Guidance`[res$Test == "README has been customised (no template placeholders)"],
    "Add aims",
    fixed = TRUE
  )

  # metadata flows on into dataset_description.json
  write.csv(data.frame(variable = "id", description = "Id", units = "none", coding = "none"),
    file.path(root, "data", "processed", "stage-processed_codebook.csv"), row.names = FALSE)
  write_dataset_description(root, quiet = TRUE)
  json <- jsonlite::read_json(file.path(root, "dataset_description.json"))
  expect_equal(json$name, "Stroop \"replication\"")
  expect_equal(json$license, "https://opensource.org/licenses/MIT")
  expect_equal(json$author[[2]]$familyName, "Doe")
})

test_that("authors can be plain names or come from an option, and bad input is refused", {
  root <- file.path(tempdir(), paste0("psychdsish_meta2_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  withr_opts <- options(psychdsish.authors = c("Ada Lovelace", "Plato"), psychdsish.license = "CC0-1.0")
  on.exit(options(withr_opts), add = TRUE)
  create_project_skeleton(root, quiet = TRUE)
  cff <- yaml::read_yaml(file.path(root, "CITATION.cff"))
  expect_equal(cff$authors[[1]]$`given-names`, "Ada")
  expect_equal(cff$authors[[2]]$`family-names`, "Plato")
  expect_equal(cff$license, "CC0-1.0")
  expect_match(readLines(file.path(root, "LICENSE"))[1], "CC0")

  expect_error(create_project_skeleton(root, license = "GPL-3.0"), "`license` must be one of")
  expect_error(create_project_skeleton(root, title = c("a", "b")), "`title`")
  expect_error(create_project_skeleton(root, authors = 1), "`authors`")
})

test_that("the New Project wizard passes title, authors, and licence on", {
  root <- file.path(tempdir(), paste0("psychdsish_wizard_meta_", sample.int(1e6, 1)))
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  create_psychdsish_project(root, title = " My study ", authors = "Ian Hussey, Jane Doe", license = "CC0-1.0")
  cff <- yaml::read_yaml(file.path(root, "CITATION.cff"))
  expect_equal(cff$title, "My study")
  expect_length(cff$authors, 2)
  expect_equal(cff$license, "CC0-1.0")
})

test_that("validator checks that _quarto.yml renders every .qmd in code/, in order", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  test <- "Every .qmd in code/ is listed in _quarto.yml"
  order_test <- "_quarto.yml renders processing before analysis"
  status <- function(res, t) as.character(res$Status[res$Test == t])

  res <- validator(project_root = root)
  expect_equal(status(res, test), "PASS")
  expect_equal(status(res, order_test), "PASS")

  # a new file that was not added to the render list
  writeLines("# extra", file.path(root, "code", "processing_part_2.qmd"))
  # files starting with "_" are never rendered by Quarto
  writeLines("# helper", file.path(root, "code", "_helpers.qmd"))
  res <- validator(project_root = root)
  expect_equal(status(res, test), "FAIL")
  expect_match(res$`Details / Guidance`[res$Test == test], "code/processing_part_2.qmd", fixed = TRUE)
  expect_no_match(res$`Details / Guidance`[res$Test == test], "_helpers", fixed = TRUE)

  # globs count, and a listed file that does not exist fails
  yml <- file.path(root, "_quarto.yml")
  writeLines(
    c("project:", "  render:", "    - code/analysis.qmd", "    - code/processing*.qmd", "    - code/missing.qmd"),
    yml
  )
  res <- validator(project_root = root)
  expect_equal(status(res, test), "FAIL")
  expect_match(res$`Details / Guidance`[res$Test == test], "code/missing.qmd", fixed = TRUE)
  expect_no_match(res$`Details / Guidance`[res$Test == test], "Not rendered", fixed = TRUE)

  # analysis listed before processing
  writeLines(
    c("project:", "  render:", "    - code/analysis.qmd", "    - code/processing.qmd", "    - code/processing_part_2.qmd"),
    yml
  )
  res <- validator(project_root = root)
  expect_equal(status(res, test), "PASS")
  expect_equal(status(res, order_test), "WARN")

  # no render list: everything renders, alphabetically
  writeLines(c("project:", "  type: default"), yml)
  expect_equal(status(validator(project_root = root), test), "WARN")

  # no _quarto.yml
  file.remove(yml)
  expect_equal(status(validator(project_root = root), test), "SKIP")
})

test_that("the _quarto.yml check follows multi-study layouts", {
  for (layout in c("by_study", "by_type")) {
    root <- file.path(tempdir(), paste0("psychdsish_qyml_", layout, sample.int(1e6, 1)))
    create_project_skeleton(root, studies = 2, layout = layout, quiet = TRUE)
    res <- validator(project_root = root)
    expect_equal(as.character(res$Status[res$Test == "Every .qmd in code/ is listed in _quarto.yml"]), "PASS")
    expect_equal(as.character(res$Status[res$Test == "_quarto.yml renders processing before analysis"]), "PASS")
    unlink(root, recursive = TRUE, force = TRUE)
  }
})

test_that("validator checks further file types and files at the project root", {
  root <- make_skeleton()
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  customise_readme(root)
  touch <- function(...) writeLines("x", file.path(root, ...))

  # nothing to report when there are no such files
  res <- validator(project_root = root)
  expect_false(any(grepl("^All image files", res$Test)))
  expect_equal(as.character(res$Status[res$Test == "No unrecognised files at the project root"]), "PASS")

  # allowed places
  touch("methods", "stimulus_1.jpg")
  touch("data", "outputs", "plots", "figure_1.svg")
  touch("code", "simulation.py")
  touch("reports", "talk.pptx")
  touch("data", "raw", "old_format.sav")
  touch("methods", "stimulus_2.png")
  touch("CHANGES.md")
  touch(".Rprofile")
  res <- validator(project_root = root)
  expect_length(failed_tests(res), 0)
  expect_true("All image files (.jpg, .jpeg, .svg, .tif, .tiff, .gif, .bmp, .webp) reside in data/outputs/plots, data/raw, methods" %in% res$Test)

  # misplaced
  touch("reports", "figure_2.jpg")
  touch("tools", "analysis.ipynb")
  touch("data", "raw", "slides.key")
  touch("notes.txt")
  touch("results.xls")
  res <- validator(project_root = root)
  failed <- failed_tests(res)
  expect_true(any(grepl("^All image files", failed)))
  expect_false(any(grepl("^All code files", failed)))
  expect_true(any(grepl("^All presentation files", failed)))
  expect_true(any(grepl("^All data files", failed)))
  expect_match(
    res$`Details / Guidance`[res$Test == "No unrecognised files at the project root"],
    "notes.txt; results.xls",
    fixed = TRUE
  )
})
