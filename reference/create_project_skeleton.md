# Create a psych-DS-ish project skeleton

This function creates a standardised-ish directory and file structure
for a research project. The layout is loosely inspired by the
[psych-DS](https://psych-ds.github.io/) specification, but is **not**
fully psych-DS compliant. It adds extra conventions for reproducibility
and common analysis workflows, including Quarto file templates and a
`.gitignore` file. psych-DS's `dataset_description.json` is optional
rather than required:
[`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
generates it from the codebooks.

## Usage

``` r
create_project_skeleton(
  project_root,
  overwrite = FALSE,
  rproj = TRUE,
  quarto_yml = TRUE,
  studies = 1,
  layout = c("by_study", "by_type"),
  title = NULL,
  authors = getOption("psychdsish.authors"),
  license = getOption("psychdsish.license", "CC-BY-4.0"),
  git = FALSE,
  quiet = FALSE
)
```

## Arguments

- project_root:

  Character scalar. Path to the root directory where the project
  skeleton should be created, e.g., `"~/git/my_project"` from the
  console, or `"../"` from `tools/project_creator.qmd` in the project.
  There is no default, so that files are only written where you say.

- overwrite:

  Logical. If `TRUE`, existing files will be overwritten. Defaults to
  `FALSE`.

- rproj:

  Logical. If `TRUE` (default), an RStudio project file named after the
  project root directory (e.g., `my_project.Rproj`) is created, unless
  the project root already contains an `.Rproj` file.

- quarto_yml:

  Logical. If `TRUE` (default), a `_quarto.yml` file is created that
  makes the project a Quarto project, so that rendering the project
  renders `code/processing.qmd` and then `code/analysis.qmd`.

- studies:

  Whole number. The number of studies in the project. Defaults to `1`, a
  single-study project. With more than one study, each study gets its
  own `code/`, `data/`, `methods/`, and `preregistration/` folders,
  arranged according to `layout`.

- layout:

  Character. How a multi-study project is arranged (ignored if
  `studies = 1`):

  - `"by_study"` (default): one folder per study at the project root,
    each with the single-study structure, e.g.,
    `study_1/code/processing.qmd` and `study_1/data/raw/`. Paths in the
    code are the same as in a single-study project (e.g.,
    `../data/raw/`).

  - `"by_type"`: one subfolder per study inside each folder, e.g.,
    `code/study_1/processing.qmd` and `data/raw/study_1/`. Paths in the
    code gain a level (e.g., `../../data/raw/study_1/`).

  psych-DS expects a single `data/` folder at the project root, so only
  the `"by_type"` layout can be fully psych-DS compliant.

  In both layouts, `reports/` and `tools/` are shared by all studies at
  the project root. Re-running with a larger `studies` adds the new
  studies' folders and `.qmd` files without changing existing files.

- title:

  Character scalar or `NULL` (default). The project's title, written
  into the README heading, `CITATION.cff`, and the
  [`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
  call in `processing.qmd`. If `NULL`, these keep a placeholder to
  replace by hand.

- authors:

  The project's authors, in order: a character vector of names (e.g.,
  `c("Ian Hussey", "Jane Doe")`, with the last word taken as the family
  name), or a [`utils::person()`](https://rdrr.io/r/utils/person.html)
  object, which can include an ORCID as
  `comment = c(ORCID = "0000-0001-8906-7559")`. Written into
  `CITATION.cff`, the `author` field of each `.qmd` file, and the
  README's suggested citation. Defaults to the `psychdsish.authors`
  option, so a lab can set it once in `.Rprofile`; if that is not set,
  placeholders are written.

- license:

  Character. The licence for the project, as an SPDX identifier:
  `"CC-BY-4.0"` (default), `"CC0-1.0"` (common for data), or `"MIT"`
  (common for code). Written to `LICENSE`, `CITATION.cff`, and the
  README. Defaults to the `psychdsish.license` option if set.

- git:

  Logical. If `TRUE`, the project is made a Git repository and its files
  are committed, so that
  [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  can check from the start that raw data are not changed after they are
  committed. Nothing is done if the project is already inside a Git
  repository. Requires Git (<https://git-scm.com>); if the commit fails,
  e.g., because Git does not yet know your name and email, the
  repository is still created and the message says how to commit.
  Defaults to `FALSE`. Without Git, use
  [`lock_raw_data()`](https://ianhussey.github.io/psychdsish/reference/lock_raw_data.md)
  to detect changes to the raw data.

- quiet:

  Logical. If `FALSE` (default), a one-line summary of what was created,
  overwritten, or skipped is printed as a message.

## Value

(Invisibly) a `data.frame` with one row per directory or file the
function handled, containing:

- path:

  Path relative to `project_root`.

- type:

  Either `"dir"` or `"file"`.

- status:

  `"created"` if it did not exist, `"overwritten"` if it existed and
  `overwrite = TRUE`, `"skipped"` if a file existed and
  `overwrite = FALSE`, or `"exists"` if a directory already existed.

## Details

The created structure is designed to separate raw data, processed data,
analysis code, outputs, and documentation, while including sensible
defaults for licensing, reproducibility, and version control.

The following directories are created (if not already present):

- `code/` - analysis and processing scripts (`.qmd`/`.Rmd`)

- `reports/` - manuscripts, slides, preprints, etc.

- `data/`

  - `data/raw/` - immutable raw data + dictionaries/codebooks

  - `data/processed/` - cleaned datasets and dictionaries

  - `data/outputs/` - outputs from processing/analysis scripts

    - `plots/` - figures (`.png`, `.pdf`, etc.)

    - `fitted_models/` - saved model objects (e.g., `.rds`)

    - `results/` - tables, summaries, descriptive statistics

- `methods/` - measurement instruments, implementation files

- `preregistration/` - preregistration documents

- `tools/` - utility scripts and reproducibility helpers

Directories that would otherwise be empty receive an empty `.gitkeep`
file so that they are tracked by Git.

The following files are created (if not already present):

- `LICENSE` - the licence chosen with `license` (CC BY 4.0 by default)

- `README.md` - skeleton README describing project aims and structure

- `<project_name>.Rproj` - RStudio project file that does not save or
  restore the workspace (if `rproj = TRUE`)

- `_quarto.yml` - Quarto project file listing the `.qmd` files to
  render, in order, when the whole project is rendered (processing
  before analysis) (if `quarto_yml = TRUE`)

- `CITATION.cff` - citation metadata template; GitHub uses it to show a
  "Cite this repository" button

- `.psychdsignore` - lists the files that psych-DS validators should not
  check (code, documents, codebooks, outputs), as the psych-DS
  specification recommends

- `.gitignore` - ignores R history, session data, caches, temp files,
  OS-specific clutter, and large output directories

- `code/analysis.qmd` - Quarto analysis template with metadata, a setup
  chunk, a chunk that reads the processed data, examples of saving
  plots, fitted models, and results tables to `data/outputs/`, and a
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html) chunk

- `code/processing.qmd` - Quarto processing template with the same
  structure, and a chunk that creates a codebook for the processed data

- `tools/project_creator.qmd` - re-runs `create_project_skeleton()` from
  within the project, with an optional (not evaluated by default) chunk
  calling
  [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
  for testing

- `tools/project_validator.qmd` - runs
  [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  on the project

- `tools/style_all_files.qmd` - reproducibility tool to apply tidyverse
  code style to all `.qmd`, `.Rmd`, and `.R` files

Quarto `.qmd` files are pre-filled with:

- YAML front matter including title, author, date, HTML output settings

- Global options to suppress scientific notation, warnings, and messages

- Setup chunk for loading packages and configuring the session

- Session information chunk

## See also

[psych-DS specification](https://psych-ds.github.io/)

## Examples

``` r
# These examples write to a temporary folder; use your project's path instead,
# e.g., create_project_skeleton("~/git/my_project")
project <- file.path(tempdir(), "my_project")
create_project_skeleton(project)
#> Created 21, overwrote 0, and skipped 0 existing files in /tmp/RtmpUBqQ0B/my_project.
list.files(project, all.files = TRUE)
#>  [1] "."                ".."               ".gitattributes"   ".gitignore"      
#>  [5] ".psychdsignore"   "CITATION.cff"     "LICENSE"          "README.md"       
#>  [9] "_quarto.yml"      "code"             "data"             "methods"         
#> [13] "my_project.Rproj" "preregistration"  "reports"          "tools"           

# Fill in the title, authors, and licence instead of placeholders
with_metadata <- file.path(tempdir(), "with_metadata")
create_project_skeleton(
  with_metadata,
  title = "Stroop replication",
  authors = person("Ian", "Hussey", comment = c(ORCID = "0000-0001-8906-7559")),
  license = "CC0-1.0"
)
#> Created 21, overwrote 0, and skipped 0 existing files in /tmp/RtmpUBqQ0B/with_metadata.
cat(readLines(file.path(with_metadata, "CITATION.cff")), sep = "\n")
#> # Citation metadata for this project, in Citation File Format (CFF).
#> # On GitHub, this file adds a 'Cite this repository' button to the
#> # repository page, which gives APA and BibTeX citations. Zenodo also
#> # reads it when archiving a GitHub release.
#> #
#> # To customise: replace the placeholder values below, add one
#> # '- family-names:' block per author, and uncomment 'doi' once you have
#> # one. Documentation: https://citation-file-format.github.io
#> cff-version: 1.2.0
#> message: "If you use this project, please cite it as below."
#> title: "Stroop replication"
#> authors:
#>   - family-names: "Hussey"
#>     given-names: "Ian"
#>     orcid: "https://orcid.org/0000-0001-8906-7559"
#> date-released: "2026-12-14"
#> license: CC0-1.0
#> repository-code: "https://github.com/username/repository"
#> # doi: 10.5281/zenodo.0000000

# Running it again skips existing files, unless overwrite = TRUE
create_project_skeleton(project)
#> Created 0, overwrote 0, and skipped 21 existing files in /tmp/RtmpUBqQ0B/my_project (use overwrite = TRUE to replace them).

# A project with two studies, one folder per study (study_1/code/, ...)
two_studies <- file.path(tempdir(), "two_studies")
create_project_skeleton(two_studies, studies = 2)
#> Created 30, overwrote 0, and skipped 0 existing files in /tmp/RtmpUBqQ0B/two_studies.

# The same, with one subfolder per study inside each folder (code/study_1/, ...)
by_type <- file.path(tempdir(), "two_studies_by_type")
create_project_skeleton(by_type, studies = 2, layout = "by_type")
#> Created 30, overwrote 0, and skipped 0 existing files in /tmp/RtmpUBqQ0B/two_studies_by_type.

unlink(c(project, with_metadata, two_studies, by_type), recursive = TRUE)
```
