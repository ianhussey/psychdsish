# Check for objects that are created but never used within a file

Parses an R script or an R/Quarto document, extracts the R code, and
reports symbols that are assigned to but never referenced anywhere else
in the same file. Supports `.R`, `.Rmd`, and `.qmd` (R code chunks only
for the latter two).

## Usage

``` r
check_unused_objects_single_file(path)
```

## Arguments

- path:

  Character. Path to a file.

## Value

A data frame with one column, `unused_objects`, listing orphaned
objects. Returns an empty data frame if no orphans are found.

## Examples

``` r
path <- tempfile(fileext = ".R")
writeLines(
  c(
    "df1 <- data.frame(x = 1:3)",
    "df2 <- transform(df1, y = x * 2) # never used",
    "print(df1)"
  ),
  path
)
check_unused_objects_single_file(path)
#>   unused_objects
#> 1            df2
unlink(path)
```
