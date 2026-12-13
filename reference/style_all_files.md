# Style All Code in R, R Markdown, and Quarto Files in a Project

Recursively finds `.R`, `.Rmd`, and `.qmd` files under a directory and
restyles them using
[`styler::style_file()`](https://styler.r-lib.org/reference/style_file.html).
This includes both code scripts and R code chunks embedded in R Markdown
or Quarto documents. Certain directories can be excluded from the
search.

## Usage

``` r
style_all_files(
  root,
  patterns = c("\\.R$", "\\.r$", "\\.Rmd$", "\\.rmd$", "\\.qmd$", "\\.Qmd$"),
  exclude_dirs = c(".git", "renv", "_site", "_freeze", ".quarto", "_book", "tools"),
  dry_run = FALSE,
  ...
)
```

## Arguments

- root:

  Character scalar. Path to the root directory to search. There is no
  default, because the files found are rewritten: from
  `tools/style_all_files.qmd` in a project, use `"../"`.

- patterns:

  Character vector of regular expressions for file extensions to
  include. Defaults to common R and Quarto file suffixes.

- exclude_dirs:

  Character vector of directory names to skip (default: `.git`, `renv`,
  `_site`, `_freeze`, `.quarto`, `_book`, `tools`). Matching is done
  anywhere in the path.

- dry_run:

  Logical. If `TRUE`, returns the list of files that would be styled but
  does not modify them (default: `FALSE`).

- ...:

  Additional arguments passed on to
  [`styler::style_file()`](https://styler.r-lib.org/reference/style_file.html),
  such as `strict = FALSE`.

## Value

Invisibly returns the vector of file paths that were styled. If
`dry_run = TRUE`, returns the vector of candidate file paths without
styling.

## Details

- The search is recursive, starting at `root`.

- Excluded directories are filtered out using a regex match anywhere in
  the path.

- If no matching files are found, a message is issued and an empty
  character vector is returned invisibly.

## See also

[`styler::style_file()`](https://styler.r-lib.org/reference/style_file.html),
[`styler::style_dir()`](https://styler.r-lib.org/reference/style_dir.html),
`usethis::use_tidy_style()`

## Examples

``` r
project <- file.path(tempdir(), "style_demo")
dir.create(project)
writeLines("x<-c(1,2 ,3)", file.path(project, "messy.R"))

# Preview which files would be styled
style_all_files(project, dry_run = TRUE)
#> [1] "/tmp/Rtmps5QLqT/style_demo/messy.R"

# Style them
style_all_files(project)
#> Styling  1  files:
#>  /tmp/Rtmps5QLqT/style_demo/messy.R ℹ 
#> ────────────────────────────────────────
#> Status   Count   Legend 
#> ✔   0   File unchanged.
#> ℹ   1   File changed.
#> ✖   0   Styling threw an error.
#> ────────────────────────────────────────
#> Please review the changes carefully!
readLines(file.path(project, "messy.R"))
#> [1] "x <- c(1, 2, 3)"

unlink(project, recursive = TRUE)
```
