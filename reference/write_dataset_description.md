# Write a psych-DS dataset_description.json from the project's codebooks

Creates or updates `dataset_description.json` in the project root, which
the [psych-DS](https://psych-ds.github.io/) standard requires. The
variables it describes are taken from the codebooks created by the
codebook chunk in `code/processing.qmd`, so that each variable is
described once, in the codebook, rather than twice.

## Usage

``` r
write_dataset_description(
  project_root,
  name = NULL,
  description = NULL,
  use_citation = TRUE,
  quiet = FALSE
)
```

## Arguments

- project_root:

  Character scalar. Path to the project root, e.g., `"../"` from
  `code/processing.qmd`.

- name:

  Character scalar. The dataset's name. Defaults to the name in an
  existing `dataset_description.json`, or the project folder's name.

- description:

  Character scalar. A description of the dataset. Defaults to the
  description in an existing file, or a placeholder to complete by hand.

- use_citation:

  Logical. If `TRUE` (default), the psych-DS recommended fields
  `author`, `license`, `url`, `identifier` (the DOI), and `keywords` are
  filled in from the project's `CITATION.cff` and `LICENSE` files,
  skipping values that are still template placeholders. They are
  refreshed on every run, so `CITATION.cff` stays the one place to edit
  them. The title and abstract in `CITATION.cff` are also used as
  defaults for `name` and `description`.

- quiet:

  Logical. If `FALSE` (default), a one-line summary is printed as a
  message.

## Value

(Invisibly) a list with `path`, `name`, `description`, `variables` (the
variable names written), `undocumented` (columns added without a
codebook entry), and `dropped` (codebook variables left out).

## Details

Documenting variables in a codebook `.csv` is the simpler option, and is
all that
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
requires. Writing them to `dataset_description.json` as well is more
work, but makes the project closer to a valid psych-DS dataset, which is
machine-readable and easier for others to reuse. Use whichever suits the
project; you do not need both.

Each codebook row becomes a `PropertyValue` entry in `variableMeasured`,
mapping the codebook's `variable`, `description`, and `units` columns
onto `name`, `description`, and `unitText`. A `coding` entry that is not
"none" is appended to the description, because psych-DS has no separate
field for it. Where the same variable appears in more than one codebook,
the first description is used.

psych-DS requires `variableMeasured` to list every column of every
`*_data.csv` file under `data/`, and no other variables. Columns that no
codebook describes are therefore added with a "TO BE COMPLETED MANUALLY"
description, and codebook variables that are not a column of any
`*_data.csv` file (e.g., because the data are stored as `.xlsx`) are
left out; both are reported in a message. Numeric ranges in the
codebook's `values` column, e.g., "1 to 7", are written as `minValue`
and `maxValue`.

psych-DS expects a single `data/` folder at the project root, so
projects created with `layout = "by_study"` cannot be fully psych-DS
compliant; a warning says so. Use `layout = "by_type"` instead.

Fields that the file already contains and that this function does not
write (e.g., `funder`) are kept.

Data file names in the templates follow the psych-DS convention of
`key-value` pairs ending in `_data`, e.g.,
`study-1_stage-processed_data.csv`. To check a project against the
standard itself, use the psych-DS validator
(<https://psych-ds.github.io/validator/>).

## See also

[`create_project_skeleton()`](https://ianhussey.github.io/psychdsish/reference/create_project_skeleton.md),
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)

## Examples

``` r
project <- file.path(tempdir(), "psychds_project")
create_project_skeleton(project, quiet = TRUE)

# normally written by the codebook chunk in code/processing.qmd
write.csv(
  data.frame(
    variable = c("id", "rt"),
    description = c("Participant identifier", "Response time"),
    units = c("none", "milliseconds"),
    coding = c("none", "none")
  ),
  file.path(project, "data", "processed", "stage-processed_codebook.csv"),
  row.names = FALSE
)

write_dataset_description(project, name = "My study", description = "A demo")
#> Wrote /tmp/RtmptJq66j/psychds_project/dataset_description.json with 2 variable(s).
cat(readLines(file.path(project, "dataset_description.json")), sep = "\n")
#> {
#>   "@context": "https://schema.org/",
#>   "@type": "Dataset",
#>   "name": "My study",
#>   "description": "A demo",
#>   "license": "https://creativecommons.org/licenses/by/4.0/",
#>   "variableMeasured": [
#>     {
#>       "@type": "PropertyValue",
#>       "name": "id",
#>       "description": "Participant identifier",
#>       "unitText": "none"
#>     },
#>     {
#>       "@type": "PropertyValue",
#>       "name": "rt",
#>       "description": "Response time",
#>       "unitText": "milliseconds"
#>     }
#>   ]
#> }

unlink(project, recursive = TRUE)
```
