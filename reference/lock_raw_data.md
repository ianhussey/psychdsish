# Record checksums of the raw data, so that changes to them can be detected

Writes an MD5 checksum for every file in the project's raw data
folder(s) to `raw_data_checksums.md5` in the project root.
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
then checks that the raw data still match these checksums, so modified
or deleted raw data are caught even in projects that do not use Git
(e.g., ones shared on OSF). In a Git repository,
[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)
also checks the raw data against the Git history; the two checks
complement each other.

## Usage

``` r
lock_raw_data(project_root, update = FALSE, quiet = FALSE)
```

## Arguments

- project_root:

  Character scalar. Path to the project root, e.g., `"."` from the
  console when the project is open in RStudio. There is no default,
  because a file is written there.

- update:

  Logical. If `TRUE`, files whose contents have changed and files that
  no longer exist are re-recorded or removed from the checksums. Use
  this only when a change to the raw data is intended, e.g., after
  removing private data. Defaults to `FALSE`.

- quiet:

  Logical. If `FALSE` (default), a one-line summary is printed as a
  message.

## Value

(Invisibly) a `data.frame` with one row per raw data file, containing
`path` (relative to `project_root`), `md5`, and `status`: `"added"`
(newly recorded), `"unchanged"`, `"updated"` (changed, and re-recorded
because `update = TRUE`), or `"removed"` (no longer exists, and removed
because `update = TRUE`).

## Details

Run it once the raw data are in place, and again whenever new raw data
files are added. Files that are already recorded keep their original
checksum: if one of them has changed, the function stops with an error
rather than recording the changed file, unless `update = TRUE`.

The file uses the format of the `md5sum` command line tool, so it can
also be checked from a terminal with `md5sum -c raw_data_checksums.md5`
(on macOS, `md5sum` is available through Homebrew's coreutils).

## See also

[`validator()`](https://ianhussey.github.io/psychdsish/reference/validator.md)

## Examples

``` r
project <- file.path(tempdir(), "locked_project")
create_project_skeleton(project, quiet = TRUE)
write.csv(
  data.frame(id = 1:3, rt = c(512, 430, 601)),
  file.path(project, "data", "raw", "task-stroop_stage-raw_data.csv"),
  row.names = FALSE
)

lock_raw_data(project)
#> Wrote /tmp/Rtmp3gubsi/locked_project/raw_data_checksums.md5: 1 raw data file(s) recorded (1 added).
readLines(file.path(project, "raw_data_checksums.md5"))
#> [1] "03e01e98f2ddbd8fd0813009a55d011c  data/raw/task-stroop_stage-raw_data.csv"

# validator() now reports changes to the raw data
write.csv(
  data.frame(id = 1:3, rt = c(512, 430, 999)),
  file.path(project, "data", "raw", "task-stroop_stage-raw_data.csv"),
  row.names = FALSE
)
results <- validator(project)
results[results$Test == "Raw data match their recorded checksums", ]
#> ── psych-DS-ish validation ─────────────────────────────────────────────────────
#> /tmp/Rtmp3gubsi/locked_project
#> Layout: single study
#> ✖ FAIL Raw data match their recorded checksums
#>        Modified: data/raw/task-stroop_stage-raw_data.csv. Raw data should be read-only: restore the original files. If the change was intended (e.g., to remove private data), run psychdsish::lock_raw_data(update = TRUE).
#> ────────────────────────────────────────────────────────────────────────────────
#> 1 of 1 checks failed.

unlink(project, recursive = TRUE)
```
