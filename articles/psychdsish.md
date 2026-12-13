# Get started with psychdsish

`psychdsish` helps you set up and check research projects that follow a
standardised, reproducibility-friendly layout. The layout is loosely
inspired by the [psych-DS](https://psych-ds.github.io/) data standard,
but is deliberately *not* fully psych-DS compliant – most notably the
`dataset_description.json` metadata file is optional rather than
required, and can be generated from the codebooks you fill in anyway.
Hence *psych-DS-ish*.

There are three things you will usually do:

1.  **Create** a project skeleton with
    [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md).
2.  **Validate** an existing project against the conventions with
    [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md).
3.  Optionally, **describe** the data in a psych-DS
    `dataset_description.json` with
    [`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md).

[`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
removes a skeleton again, mainly for testing.

In RStudio, the first two have point-and-click versions: *File \> New
Project \> New Directory \> psych-DS-ish Project* creates a project, and
*Addins \> Validate psych-DS-ish project* validates the open one.
Restart RStudio after installing the package so that they appear.

## Creating a project skeleton

[`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
writes an opinionated directory tree together with a `README`, a
licence, a `CITATION.cff`, a `.gitignore` with sensible defaults, an
RStudio project file, Quarto templates for processing and analysis code,
and a `_quarto.yml` that renders them in order
([`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html),
or *Build \> Render Project* in RStudio).

If you know the path to your project you can call it directly from the
console:

``` r

create_project_skeleton(project_root = "~/git/my_project")
```

There is no default `project_root`, so files are only written where you
say. From the `tools/project_creator.qmd` file that the skeleton
creates, use `project_root = "../"` to write to the project root one
level up.

Here is a complete, self-contained round-trip inside a temporary
directory:

``` r

project <- file.path(tempdir(), "demo_project")

create_project_skeleton(project_root = project, overwrite = TRUE)
#> Created 20, overwrote 0, and skipped 0 existing files in /tmp/Rtmp5QQD6Q/demo_project.

# the top-level files and folders that were created
list.files(project, all.files = TRUE, no.. = TRUE)
#>  [1] "_quarto.yml"        ".gitattributes"     ".gitignore"        
#>  [4] "CITATION.cff"       "code"               "data"              
#>  [7] "demo_project.Rproj" "LICENSE"            "methods"           
#> [10] "preregistration"    "README.md"          "reports"           
#> [13] "tools"
```

The skeleton separates raw data, processed data, analysis code, outputs,
and documentation:

``` text
my_project/
├── .gitattributes
├── .gitignore
├── _quarto.yml
├── CITATION.cff
├── LICENSE
├── my_project.Rproj
├── README.md
├── code/
│   ├── analysis.qmd
│   └── processing.qmd
├── data/
│   ├── outputs/
│   │   ├── fitted_models/
│   │   ├── plots/
│   │   └── results/
│   ├── processed/
│   └── raw/
├── methods/
├── preregistration/
├── reports/
└── tools/
    ├── project_creator.qmd
    ├── project_validator.qmd
    └── style_all_files.qmd
```

The `code/processing.qmd` template includes a chunk that writes a
codebook (data dictionary) for the processed data, with each variable’s
type, missing values and range filled in, and its description, units and
coding left for you to complete.

### Multi-study projects

For more than one study, set `studies` and choose a `layout`:
`"by_study"` (the default) gives each study its own copy of the
single-study structure, and `"by_type"` keeps one `code/`, `data/`, etc.
with a subfolder per study inside each.
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
detects the layout automatically.

``` r

create_project_skeleton("~/git/my_project", studies = 2, layout = "by_type")
```

## Validating a project

[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
checks a project against the psych-DS-ish conventions and returns a
table of tests, each marked `PASS`, `FAIL`, `WARN`, or `SKIP`, with
guidance on how to fix anything that does not pass. `WARN` is used for
checks that concern full psych-DS compliance rather than the project
being broken, such as data file names that do not follow the psych-DS
`key-value` convention. `SKIP` means the check could not be run.

A freshly created skeleton fails only one test, as a reminder to replace
the template text in its `README.md`. Several are skipped: the raw data
check, because the project is not yet a git repository; the rendered
`.html` check, because nothing has been rendered; and the codebook and
data file name checks, because there are no data yet:

``` r

res <- validator(project_root = project)
res
#> ── psych-DS-ish validation ─────────────────────────────────────────────────────
#> /tmp/Rtmp5QQD6Q/demo_project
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
```

The rules cover, among other things, which directories must exist, where
each file type is allowed to live (for example, data files under
`data/`, scripts under `code/` or `tools/`), that filenames contain no
spaces, that raw data have not changed since they were first committed
to git, that rendered `.html` files are up to date, that code contains
no [`setwd()`](https://rdrr.io/r/base/getwd.html) calls or absolute
paths, and that every data file has a completed codebook. See
[`?validator`](https://ianhussey.github.io/psychdsish/reference/validator.md)
for the full set of rules.

To fail a continuous integration job (e.g., GitHub Actions) when any
check fails, use `validator(strict = TRUE)`.

## Describing the data for psych-DS

A completed codebook `.csv` is all
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
requires. If you also want the more psych-DS compliant
`dataset_description.json`,
[`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
creates it in the project root from the project’s codebooks, so each
variable is still described only once:

``` r

write_dataset_description(
  project_root = ".",
  name = "My study",
  description = "What the dataset contains"
)
```

psychdsish does not check full psych-DS compliance itself: use the
[psych-DS validator](https://psych-ds.github.io/validator/) for that.

## Deleting a skeleton

[`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
exists mainly for testing. It is deliberately cautious: by default it
requires interactive confirmation and the presence of a “sentinel” file
(such as `.gitignore`) so that you cannot point it at an arbitrary
directory by accident. Always preview with `dry_run = TRUE` first.

``` r

# preview only -- nothing is removed
invisible(delete_project_skeleton(project_root = project, confirm = FALSE, dry_run = TRUE))
#> Dry run: would delete 32 items: _quarto.yml, .gitattributes, .gitignore, CITATION.cff, code, data, demo_project.Rproj, LICENSE, methods, preregistration, README.md, reports, tools
#> No files deleted. Set `dry_run = FALSE` to execute.

# actually remove the demo project (non-interactive)
delete_project_skeleton(project_root = project, confirm = FALSE)
#> Deleted: _quarto.yml, .gitattributes, .gitignore, CITATION.cff, code, data, demo_project.Rproj, LICENSE, methods, preregistration, README.md, reports, tools
#> Protected file: /home/runner/work/psychdsish/psychdsish/vignettes/psychdsish.Rmd

dir.exists(project)
#> [1] TRUE
```

## Where to go next

- [`?create_project_skeleton`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  for every directory and template that is created.
- [`?validator`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  for the complete list of validation rules.
- [`?write_dataset_description`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
  for how codebook columns map onto psych-DS metadata.
- The package also ships small helpers for tidying code style
  ([`style_all_files()`](https://ianhussey.github.io/psychdsish/reference/style_all_files.md),
  [`poorly_styled_code()`](https://ianhussey.github.io/psychdsish/reference/poorly_styled_code.md))
  and for spotting unused dependencies and objects
  ([`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md),
  [`check_unused_objects()`](https://ianhussey.github.io/psychdsish/reference/check_unused_objects.md)).
