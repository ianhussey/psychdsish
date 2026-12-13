# Validate the current project from the RStudio Addins menu

Binding for the RStudio addin *Addins \> Validate psych-DS-ish project*.
It runs
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
on the open RStudio project (or, if no project is open, the working
directory), prints the results to the console, and shows them as a
colour-coded table in the Viewer pane.

## Usage

``` r
validator_addin(project_root = NULL, viewer = TRUE)
```

## Arguments

- project_root:

  Character scalar or `NULL`. Path to the project root. If `NULL`
  (default), the open RStudio project is used, or the working directory
  if no project is open.

- viewer:

  Logical. If `TRUE` (default), show the results table in the RStudio
  Viewer pane when running inside RStudio.

## Value

(Invisibly) the `psychdsish_validation` results from
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md).

## Examples

``` r
project <- file.path(tempdir(), "my_project")
create_project_skeleton(project, quiet = TRUE)
validator_addin(project, viewer = FALSE)
#> ── psych-DS-ish validation ─────────────────────────────────────────────────────
#> /tmp/Rtmps5QLqT/my_project
#> Layout: single study
#> ✖ FAIL README has been customised (no template placeholders)
#>        Replace the template text in README.md: '# Project Title'; 'Add aims, data sources, and reproduction steps.'; 'Authors (Year). Title. URL.'
#> ◯ SKIP Codebooks are completed (no 'TO BE COMPLETED MANUALLY')
#>        No data files under data/.
#> ◯ SKIP Data files are documented in dataset_description.json (psych-DS)
#>        No data files under data/.
#> ◯ SKIP Every data file has a codebook
#>        No data files under data/.
#> ◯ SKIP Processed data file names follow the psych-DS convention
#>        No data files under data/.
#> ◯ SKIP Raw data unchanged since first committed (git)
#>        Not a git repository (or git is not installed), so the history of data/raw/ cannot be checked.
#> ◯ SKIP Rendered .html files are up to date with their .qmd
#>        No rendered .html files found next to .qmd files.
#> ✔ PASS All .qmd files reside in code, tools
#> ✔ PASS Directory exists: code
#> ✔ PASS Directory exists: data
#> ✔ PASS Directory exists: data/outputs
#> ✔ PASS Directory exists: data/outputs/fitted_models
#> ✔ PASS Directory exists: data/outputs/plots
#> ✔ PASS Directory exists: data/outputs/results
#> ✔ PASS Directory exists: data/processed
#> ✔ PASS Directory exists: data/raw
#> ✔ PASS Directory exists: methods
#> ✔ PASS Directory exists: preregistration
#> ✔ PASS Directory exists: reports
#> ✔ PASS File exists: licence/license
#> ✔ PASS File exists: readme.md
#> ✔ PASS Has .gitignore
#> ✔ PASS License name is canonical (LICENSE)
#> ✔ PASS No .R files present (as expected)
#> ✔ PASS No .Rmd files present (as expected)
#> ✔ PASS No .csv files present (as expected)
#> ✔ PASS No .docx files present (as expected)
#> ✔ PASS No .dta files present (as expected)
#> ✔ PASS No .feather files present (as expected)
#> ✔ PASS No .pdf files present (as expected)
#> ✔ PASS No .png files present (as expected)
#> ✔ PASS No .rds files present (as expected)
#> ✔ PASS No .sav files present (as expected)
#> ✔ PASS No .tsv files present (as expected)
#> ✔ PASS No .xlsx files present (as expected)
#> ✔ PASS No absolute file paths in code
#> ✔ PASS No data files stored under code
#> ✔ PASS No setwd() calls in code
#> ✔ PASS No spaces in filenames
#> ────────────────────────────────────────────────────────────────────────────────
#> 1 of 33 checks failed. (6 skipped)
unlink(project, recursive = TRUE)
```
