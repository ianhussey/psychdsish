# Scan a project for possibly-unused packages across all QMD/RMD files

Recursively finds .qmd and .Rmd files under `root`, renders each with
`unused_dependencies()` (which tries Quarto first and falls back to R
Markdown), and returns a single tibble with a `file` column and the
detected `possibly_unused_packages`.

## Usage

``` r
check_unused_dependencies(root = ".")
```

## Arguments

- root:

  Directory to scan (default ".").

## Value

A tibble with columns:

- `file` (relative path to the document)

- `possibly_unused_packages` (character; one row per package per file)
  Files that fail to render are reported via a message and skipped.

## Examples

``` r
# \donttest{
# Renders each document, so requires the Quarto command line tools
if (!is.null(quarto::quarto_path())) {
  project <- file.path(tempdir(), "unused_dependencies_demo")
  dir.create(project)
  writeLines(
    c(
      "---",
      "title: Demo",
      "---",
      "",
      "```{r}",
      "library(tools) # attached but never used",
      "x <- mean(1:10)",
      "```"
    ),
    file.path(project, "analysis.qmd")
  )
  print(check_unused_dependencies(project))
  unlink(project, recursive = TRUE)
}
#> # A tibble: 1 × 2
#>   file         possibly_unused_packages
#>   <chr>        <chr>                   
#> 1 analysis.qmd tools                   
# }
```
