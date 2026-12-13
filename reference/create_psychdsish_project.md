# Create a psych-DS-ish project from the RStudio New Project wizard

Binding for the RStudio project template, so that *File \> New Project
\> New Directory \> psych-DS-ish Project* creates a project skeleton
with
[`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md).
It is not intended to be called directly; use
[`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md)
instead.

## Usage

``` r
create_psychdsish_project(
  path,
  quarto_yml = TRUE,
  studies = "1",
  layout = "by_study",
  ...
)
```

## Arguments

- path:

  Character scalar. Path to the new project directory, supplied by
  RStudio.

- quarto_yml:

  Logical. Passed to
  [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md).
  Set by the checkbox in the New Project wizard.

- studies:

  Number of studies, as text from the New Project wizard. Passed to
  [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md).

- layout:

  Multi-study layout, `"by_study"` or `"by_type"`. Passed to
  [`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md).

- ...:

  Other inputs from the New Project wizard (ignored).

## Value

(Invisibly) the `data.frame` returned by
[`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md).

## Examples

``` r
# What RStudio runs for a new two-study project
project <- file.path(tempdir(), "wizard_project")
create_psychdsish_project(project, studies = "2")
list.files(project)
#> [1] "CITATION.cff"         "LICENSE"              "README.md"           
#> [4] "_quarto.yml"          "reports"              "study_1"             
#> [7] "study_2"              "tools"                "wizard_project.Rproj"
unlink(project, recursive = TRUE)
```
