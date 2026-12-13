#' Record checksums of the raw data, so that changes to them can be detected
#'
#' Writes an MD5 checksum for every file in the project's raw data folder(s)
#' to `raw_data_checksums.md5` in the project root. [validator()] then checks
#' that the raw data still match these checksums, so modified or deleted raw
#' data are caught even in projects that do not use Git (e.g., ones shared on
#' OSF). In a Git repository, [validator()] also checks the raw data against
#' the Git history; the two checks complement each other.
#'
#' Run it once the raw data are in place, and again whenever new raw data
#' files are added. Files that are already recorded keep their original
#' checksum: if one of them has changed, the function stops with an error
#' rather than recording the changed file, unless `update = TRUE`.
#'
#' The file uses the format of the `md5sum` command line tool, so it can also
#' be checked from a terminal with `md5sum -c raw_data_checksums.md5` (on
#' macOS, `md5sum` is available through Homebrew's coreutils).
#'
#' @param project_root Character scalar. Path to the project root. Defaults
#'   to `"."`, the working directory, which is the project root when an
#'   RStudio project is open.
#' @param update Logical. If `TRUE`, files whose contents have changed and
#'   files that no longer exist are re-recorded or removed from the
#'   checksums. Use this only when a change to the raw data is intended, e.g.,
#'   after removing private data. Defaults to `FALSE`.
#' @param quiet Logical. If `FALSE` (default), a one-line summary is printed
#'   as a message.
#'
#' @return
#' (Invisibly) a `data.frame` with one row per raw data file, containing
#' `path` (relative to `project_root`), `md5`, and `status`: `"added"`
#' (newly recorded), `"unchanged"`, `"updated"` (changed, and re-recorded
#' because `update = TRUE`), or `"removed"` (no longer exists, and removed
#' because `update = TRUE`).
#'
#' @examples
#' project <- file.path(tempdir(), "locked_project")
#' create_project_skeleton(project, quiet = TRUE)
#' write.csv(
#'   data.frame(id = 1:3, rt = c(512, 430, 601)),
#'   file.path(project, "data", "raw", "task-stroop_stage-raw_data.csv"),
#'   row.names = FALSE
#' )
#'
#' lock_raw_data(project)
#' readLines(file.path(project, "raw_data_checksums.md5"))
#'
#' # validator() now reports changes to the raw data
#' write.csv(
#'   data.frame(id = 1:3, rt = c(512, 430, 999)),
#'   file.path(project, "data", "raw", "task-stroop_stage-raw_data.csv"),
#'   row.names = FALSE
#' )
#' results <- validator(project)
#' results[results$Test == "Raw data match their recorded checksums", ]
#'
#' unlink(project, recursive = TRUE)
#'
#' @seealso [validator()]
#' @export
lock_raw_data <- function(project_root = ".", update = FALSE, quiet = FALSE) {
  if (!dir.exists(project_root)) {
    stop("Directory not found: ", project_root, call. = FALSE)
  }
  current <- raw_data_checksums(project_root)
  manifest_path <- file.path(project_root, checksum_file)
  recorded <- read_checksums(manifest_path)

  status <- ifelse(current$path %in% recorded$path, "unchanged", "added")
  changed <- current$path[
    current$path %in% recorded$path &
      current$md5 != recorded$md5[match(current$path, recorded$path)]
  ]
  missing <- setdiff(recorded$path, current$path)

  if ((length(changed) || length(missing)) && !update) {
    stop(
      "Raw data have changed since their checksums were recorded. ",
      if (length(changed)) paste0("Modified: ", paste(changed, collapse = ", "), ". "),
      if (length(missing)) paste0("Missing: ", paste(missing, collapse = ", "), ". "),
      "Restore the original files, or, if the change was intended (e.g., to ",
      "remove private data), run lock_raw_data(update = TRUE).",
      call. = FALSE
    )
  }

  # recorded checksums are kept, unless update = TRUE
  if (!update) {
    keep <- current$path %in% recorded$path
    current$md5[keep] <- recorded$md5[match(current$path[keep], recorded$path)]
  }
  status[current$path %in% changed] <- "updated"
  out <- data.frame(path = current$path, md5 = current$md5, status = status)
  if (length(missing)) {
    out <- rbind(
      out,
      data.frame(
        path = missing,
        md5 = recorded$md5[match(missing, recorded$path)],
        status = "removed"
      )
    )
  }

  kept <- out[out$status != "removed", , drop = FALSE]
  writeLines(
    if (nrow(kept)) paste0(kept$md5, "  ", kept$path) else character(0),
    manifest_path
  )

  if (!quiet) {
    n <- function(x) sum(out$status == x)
    message(
      "Wrote ", manifest_path, ": ",
      nrow(kept), " raw data file(s) recorded (",
      n("added"), " added",
      if (n("updated")) paste0(", ", n("updated"), " updated"),
      if (n("removed")) paste0(", ", n("removed"), " removed"),
      ")."
    )
  }
  invisible(out)
}

# name of the checksum file in the project root
checksum_file <- "raw_data_checksums.md5"

# MD5 checksums of every file in the raw data folder(s), with paths
# relative to the project root
raw_data_checksums <- function(project_root) {
  detected <- detect_layout(project_root)
  raw_dirs <- layout_expand("data/raw", detected$layout, detected$studies)
  raw_dirs <- raw_dirs[dir.exists(file.path(project_root, raw_dirs))]
  paths <- unlist(lapply(raw_dirs, function(d) {
    file.path(d, list.files(file.path(project_root, d), recursive = TRUE))
  }))
  paths <- sort(paths[basename(paths) != ".gitkeep"])
  if (length(paths) == 0) {
    return(data.frame(path = character(0), md5 = character(0)))
  }
  md5 <- unname(tools::md5sum(file.path(project_root, paths)))
  data.frame(path = paths, md5 = md5)
}

# read a checksum file written by lock_raw_data() (or md5sum)
read_checksums <- function(path) {
  if (!file.exists(path)) {
    return(data.frame(path = character(0), md5 = character(0)))
  }
  lines <- readLines(path, warn = FALSE)
  lines <- lines[grepl("^[0-9a-fA-F]{32} [ *]", lines)]
  data.frame(
    path = substring(lines, 35),
    md5 = tolower(substr(lines, 1, 32))
  )
}
