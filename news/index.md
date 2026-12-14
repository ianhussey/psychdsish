# Changelog

## psychdsish 0.3.2

- R-CMD-check CI no longer runs R-devel.

## psychdsish 0.3.1

- The README shows a test-coverage badge. The coverage workflow reports
  coverage in the job summary and, on main, writes the badge to a
  `badges` branch, instead of uploading to a coverage service.

## psychdsish 0.3.0

### Breaking changes

- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  now defaults to `project_root = "."`, the working directory, like the
  other functions that only read a project. The `tools/` templates
  already pass `"../"`, so only calls that relied on the old default
  change.
- The `root` argument of
  [`style_all_files()`](https://ianhussey.github.io/psychdsish/reference/style_all_files.md),
  [`check_unused_objects()`](https://ianhussey.github.io/psychdsish/reference/check_unused_objects.md),
  and
  [`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md)
  is renamed to `project_root`, as in every other function. `root` still
  works, with a deprecation warning.

### New features

- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  gains `title`, `authors`, and `license`, which fill in the README,
  `CITATION.cff`, `LICENSE`, the `.qmd` author fields, and the
  [`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
  call instead of leaving placeholders. `authors` takes names or
  [`person()`](https://rdrr.io/r/utils/person.html) objects with ORCIDs,
  and defaults to the `psychdsish.authors` option; `license` is one of
  `"CC-BY-4.0"` (default), `"CC0-1.0"`, or `"MIT"`. The New Project
  wizard gains the same fields.
- `create_project_skeleton(git = TRUE)` (and a wizard checkbox) makes
  the project a Git repository with the skeleton committed, so the raw
  data check works from the start.
- New
  [`lock_raw_data()`](https://ianhussey.github.io/psychdsish/reference/lock_raw_data.md)
  records MD5 checksums of the raw data in `raw_data_checksums.md5`.
  [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  then fails when raw data no longer match them, and warns about raw
  data files not yet recorded, so changes to raw data are caught without
  Git too.
- [`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
  now writes a file that the psych-DS validator accepts:
  `variableMeasured` lists exactly the columns of the `*_data.csv` files
  (columns without a codebook get a placeholder description; codebook
  variables in no `*_data.csv` are left out; both are reported), numeric
  codebook ranges become `minValue` and `maxValue`, and `author`,
  `license`, `url`, `identifier`, and `keywords` are filled in from
  `CITATION.cff` and `LICENSE` (turn off with `use_citation = FALSE`).
  Projects with `layout = "by_study"` get a warning, as psych-DS expects
  a single `data/` folder at the root.
- `validator(psychds = TRUE)` also runs the official psych-DS validator
  bundled with the ‘psychds’ package (needs Node.js), reporting its
  errors as a `WARN`.
- The skeleton includes a `.psychdsignore`, and `analysis.qmd` now shows
  how to read the processed data and save plots, fitted models, and
  results tables to `data/outputs/`.

### New checks in `validator()`

- Every `.qmd` in `code/` must be in the `render:` list of
  `_quarto.yml`, so that rendering the project does not silently skip
  it, and every listed file must exist. A missing `render:` list, or an
  analysis file listed before a processing file, is a warning.
- An existing `dataset_description.json` is checked against the psych-DS
  requirements (WARN).
- Data columns whose names suggest personal data, e.g., the `IPAddress`
  and `LocationLatitude` columns that Qualtrics exports by default, are
  a warning.
- Files over 50 MB that git does not ignore are a warning, as GitHub
  rejects files over 100 MB.
- Images (`.jpg`, `.svg`, etc.), further data formats (`.parquet`,
  `.xls`, `.RData`, etc.), code in other languages (`.py`, `.ipynb`,
  `.sps`, `.do`, etc.), presentations, and other documents must be in
  the right folders. Images, including `.png`, are now also allowed in
  `methods/`, e.g., as stimuli.
- Unrecognised files at the project root are a warning.

### Minor improvements

- Paths and logical arguments are checked in every exported function,
  with clear errors.
- All functions that search a project skip hidden directories and share
  the same default `exclude_dirs`.
  [`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md)
  gains `exclude_dirs`, and no longer renders `tools/`, whose files
  create or delete project files when rendered.
- [`?psychdsish`](https://ianhussey.github.io/psychdsish/reference/psychdsish-package.md)
  documents the argument conventions and options.
- `yaml` is now imported, and `psychds` suggested.

### Documentation

- New documentation website at
  <https://ianhussey.github.io/psychdsish/>, with the function reference
  grouped by task. Its URL is in DESCRIPTION.
- The README now covers installing from CRAN, and the “Get started”
  vignette is brought up to date with the current features: the optional
  `dataset_description.json`, multi-study projects, the RStudio New
  Project wizard and Addin, and `WARN` results from
  [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md).

## psychdsish 0.2.3

CRAN release: 2026-11-29

Changes in response to the CRAN review.

### Breaking changes

- `print_poorly_styled_code()` is renamed to
  [`poorly_styled_code()`](https://ianhussey.github.io/psychdsish/reference/poorly_styled_code.md).
  It now returns the example code as a character vector, which prints as
  before and can be passed directly to
  [`styler::style_text()`](https://styler.r-lib.org/reference/style_text.html),
  instead of writing it to the console with
  [`cat()`](https://rdrr.io/r/base/cat.html).

### Minor improvements

- [`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md)
  now deletes the temporary files it renders.
- The confirmation prompt in
  [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
  is written with [`message()`](https://rdrr.io/r/base/message.html)
  rather than [`cat()`](https://rdrr.io/r/base/cat.html).

## psychdsish 0.2.2

### Bug fixes

- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  reported files generated by other tools as misplaced, e.g., the `.csv`
  files that RStudio writes in `.Rproj.user/`, which made a project
  opened as an RStudio project impossible to validate cleanly
  ([\#4](https://github.com/ianhussey/psychdsish/issues/4), reported by
  [@JAQuent](https://github.com/JAQuent)). Hidden directories are now
  ignored, along with those generated by ‘renv’, ‘packrat’, ‘Quarto’,
  and ‘Node.js’.

### New features

- New
  [`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md),
  which creates or updates a psych-DS `dataset_description.json` in the
  project root from the project’s codebooks: each codebook row becomes a
  `PropertyValue` in `variableMeasured`, so every variable is still
  described only once. The generated `processing.qmd` demonstrates it in
  a chunk that is not run by default, and explains that the codebook
  .csv is the simpler option while the .json is the more psych-DS
  compliant one. Thanks to [@bleonar5](https://github.com/bleonar5) for
  proposing psych-DS metadata support
  ([\#2](https://github.com/ianhussey/psychdsish/issues/2)).
- Generated data and codebook file names now follow the psych-DS
  convention of `key-value` pairs ending in `_data`, e.g.,
  `study-1_stage-processed_data.csv` and
  `study-1_stage-processed_codebook.csv`.
- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  gains psych-DS checks, reported as a new `"WARN"` status: data file
  names that do not follow the psych-DS convention of `key-value` pairs
  ending in `_data`; data files described only by a `.csv`/`.xlsx`
  codebook rather than in `dataset_description.json`; and codebooks or
  `.json` files that cannot be matched to the data file they describe.
  Warnings are not failures, so they do not affect `strict = TRUE`.
- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  now checks that every data file under `data/` is documented, not only
  those in `data/processed/`, accepting a codebook file, a psych-DS
  sidecar `.json`, or the columns being listed in
  `dataset_description.json`. Undocumented raw data is a warning, since
  raw data often arrives with names and contents that cannot be changed.
- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  gains `exclude_dirs`, to ignore further directories.

## psychdsish 0.2.0

### New features

- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  gains multi-study projects: `studies` sets the number of studies, and
  `layout` chooses between one folder per study (`"by_study"`,
  e.g. `study_1/code/`) and one subfolder per study inside each folder
  (`"by_type"`, e.g. `code/study_1/`).
  [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  detects the layout automatically. Re-running with a larger `studies`
  adds studies without changing existing files.
- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  also creates:
  - an RStudio project file (`rproj = TRUE`) that does not save or
    restore the workspace;
  - a `_quarto.yml` (`quarto_yml = TRUE`) that renders the processing
    and analysis files in order, via *Build \> Render Project* in
    RStudio,
    [`quarto::quarto_render()`](https://quarto-dev.github.io/quarto-r/reference/quarto_render.html),
    or `quarto render`;
  - a `CITATION.cff` template, which gives a *Cite this repository*
    button on GitHub;
  - `tools/project_creator.qmd`, which re-runs the skeleton with the
    same settings;
  - `.gitkeep` files, so that empty folders are tracked by git;
  - a codebook chunk in each `processing.qmd` that creates and updates a
    codebook (data dictionary) for the processed data, with columns to
    complete by hand marked “TO BE COMPLETED MANUALLY”.
- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  now returns the status of every folder and file (`"created"`,
  `"overwritten"`, `"skipped"`, or `"exists"`) and prints a one-line
  summary (`quiet = TRUE` turns it off).
- The generated README has fuller reproducibility instructions, a
  codebooks section (including guidance on using AI assistants),
  instructions for customising and validating `CITATION.cff`, and
  instructions for validating the project.
- The generated `.qmd` files share an updated YAML header (light/dark
  themes, table of contents, numbered sections, code tools,
  self-contained HTML).
- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  has new checks:
  - raw data are unchanged since they were first committed to git;
  - rendered `.html` files are up to date with their `.qmd`;
  - the README no longer contains template placeholders;
  - code contains no [`setwd()`](https://rdrr.io/r/base/getwd.html)
    calls or absolute paths;
  - every processed data file has a codebook, and codebooks are
    completed.
- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  results print as coloured PASS/FAIL/SKIP lines with guidance, checks
  that cannot be run are reported as SKIP,
  [`summary()`](https://rdrr.io/r/base/summary.html) gives the counts
  and layout, and `strict = TRUE` throws an error on any failure,
  e.g. to fail a GitHub Actions job.
- RStudio integration: a project template (*File \> New Project \> New
  Directory \> psych-DS-ish Project*), and an addin (*Addins \> Validate
  psych-DS-ish project*) that shows the validator’s results in the
  console and the Viewer pane.
- [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
  gains `keep_file`, to name the file to protect instead of detecting
  it. A dry run no longer asks for confirmation, and the function now
  returns the paths it deleted, or would delete.

### Breaking changes

- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md),
  [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md),
  and
  [`style_all_files()`](https://ianhussey.github.io/psychdsish/reference/style_all_files.md)
  no longer have a default path, so that they only write or delete files
  where you say. The generated `tools/*.qmd` files pass `"../"`
  explicitly, so they are unaffected.

### Bug fixes

- [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
  did not recognise the protected file as being inside the project on
  Windows, so it could delete everything, including the file it was
  meant to protect.
- [`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md)
  reported every package attached with
  [`library()`](https://rdrr.io/r/base/library.html) or
  [`require()`](https://rdrr.io/r/base/library.html) as unused, because
  it never counted their calls. It now counts calls both with and
  without `pkg::`, and renders quietly.
- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  returned paths with a leading `/` on Windows.
- The generated README’s project structure and reproducibility
  instructions referred to folders and files that the skeleton does not
  create.

### Other changes

- Much larger test suite, including snapshot tests of the generated
  files and end-to-end tests that render each layout with Quarto.
- New GitHub Actions workflow reporting test coverage with `covr`; both
  workflows install Quarto so that the rendering tests run.
- `cli` and `stats` are now imported, and `covr` is suggested.
- All examples now run, writing only to
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html); the example for
  [`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md)
  runs only if Quarto is installed.
- The package is much smaller: the logo is compressed, and unused images
  are excluded from the build.

## psychdsish 0.1.3

- Prepared the package for CRAN submission: added a `testthat` test
  suite, a GitHub Actions `R-CMD-check` workflow, spelling checks
  (`inst/WORDLIST`), and `cran-comments.md`.
- Added a “Get started” vignette walking through
  [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md),
  [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md),
  and
  [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md).
- Cleaned up `DESCRIPTION` (URLs, `BugReports`, selective imports) and
  split the licence into the CRAN `LICENSE` stub plus `LICENSE.md`.
- `R CMD check --as-cran` now passes with no errors or warnings.

## psychdsish 0.1.2

- Development versions: project skeleton creation
  ([`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)),
  validation
  ([`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)),
  deletion
  ([`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)),
  and code hygiene helpers.
