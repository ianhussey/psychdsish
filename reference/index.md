# Package index

## Create a project

Write a psych-DS-ish project skeleton: folders, README, licence,
citation file, ‘.gitignore’, and ‘Quarto’ templates for processing and
analysis code, for single- or multi-study projects.

- [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
  : Create a psych-DS-ish project skeleton
- [`create_psychdsish_project()`](https://ianhussey.github.io/psychdsish/reference/create_psychdsish_project.md)
  : Create a psych-DS-ish project from the RStudio New Project wizard

## Check a project

Report whether a project follows the psych-DS-ish conventions, and how
to fix it where it does not.

- [`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
  : Check that a project follows the psych-DS-ish conventions
- [`validator_addin()`](https://ianhussey.github.io/psychdsish/reference/validator_addin.md)
  : Validate the current project from the RStudio Addins menu

## Protect the raw data

Record checksums of the raw data, so that validator() reports any change
to them, also in projects that do not use Git.

- [`lock_raw_data()`](https://ianhussey.github.io/psychdsish/reference/lock_raw_data.md)
  : Record checksums of the raw data, so that changes to them can be
  detected

## Describe the data (psych-DS metadata)

Generate a psych-DS ‘dataset_description.json’ from the project’s
codebooks.

- [`write_dataset_description()`](https://ianhussey.github.io/psychdsish/reference/write_dataset_description.md)
  : Write a psych-DS dataset_description.json from the project's
  codebooks

## Tidy up code

Restyle code to the tidyverse style guide, and find packages and objects
that are loaded or created but never used.

- [`style_all_files()`](https://ianhussey.github.io/psychdsish/reference/style_all_files.md)
  : Style all R, R Markdown, and Quarto files in a project
- [`poorly_styled_code()`](https://ianhussey.github.io/psychdsish/reference/poorly_styled_code.md)
  : A deliberately poorly styled tidyverse code example
- [`check_unused_dependencies()`](https://ianhussey.github.io/psychdsish/reference/check_unused_dependencies.md)
  : Find packages that are loaded but possibly unused in a project's
  .qmd and .Rmd files
- [`check_unused_objects()`](https://ianhussey.github.io/psychdsish/reference/check_unused_objects.md)
  : Check all project files for objects that are created but never used
- [`check_unused_objects_single_file()`](https://ianhussey.github.io/psychdsish/reference/check_unused_objects_single_file.md)
  : Check for objects that are created but never used within a file

## Remove a project

Delete a project skeleton, mainly for testing.

- [`delete_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/delete_project_skeleton.md)
  : Delete a project skeleton while protecting the running file

## Package overview

- [`psychdsish`](https://ianhussey.github.io/psychdsish/reference/psychdsish-package.md)
  [`psychdsish-package`](https://ianhussey.github.io/psychdsish/reference/psychdsish-package.md)
  : psychdsish: Keep Data, R Code, and Outputs Organized and
  Reproducible
