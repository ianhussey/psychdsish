#' Write a psych-DS dataset_description.json from the project's codebooks
#'
#' Creates or updates `dataset_description.json` in the project root, which
#' the [psych-DS](https://psych-ds.github.io/) standard requires. The
#' variables it describes are taken from the codebooks created by the codebook
#' chunk in `code/processing.qmd`, so that each variable is described once, in
#' the codebook, rather than twice.
#'
#' Documenting variables in a codebook `.csv` is the simpler option, and is
#' all that [validator()] requires. Writing them to
#' `dataset_description.json` as well is more work, but makes the project
#' closer to a valid psych-DS dataset, which is machine-readable and easier
#' for others to reuse. Use whichever suits the project; you do not need both.
#'
#' @param project_root Character scalar. Path to the project root, e.g.,
#'   `"../"` from `code/processing.qmd`.
#' @param name Character scalar. The dataset's name. Defaults to the name in
#'   an existing `dataset_description.json`, or the project folder's name.
#' @param description Character scalar. A description of the dataset.
#'   Defaults to the description in an existing file, or a placeholder to
#'   complete by hand.
#' @param use_citation Logical. If `TRUE` (default), the psych-DS
#'   recommended fields `author`, `license`, `url`, `identifier` (the DOI),
#'   and `keywords` are filled in from the project's `CITATION.cff` and
#'   `LICENSE` files, skipping values that are still template placeholders.
#'   They are refreshed on every run, so `CITATION.cff` stays the one place to
#'   edit them. The title and abstract in `CITATION.cff` are also used as
#'   defaults for `name` and `description`.
#' @param quiet Logical. If `FALSE` (default), a one-line summary is printed
#'   as a message.
#'
#' @details
#' Each codebook row becomes a `PropertyValue` entry in `variableMeasured`,
#' mapping the codebook's `variable`, `description`, and `units` columns onto
#' `name`, `description`, and `unitText`. A `coding` entry that is not
#' "none" is appended to the description, because psych-DS has no separate
#' field for it. Where the same variable appears in more than one codebook,
#' the first description is used.
#'
#' psych-DS requires `variableMeasured` to list every column of every
#' `*_data.csv` file under `data/`, and no other variables. Columns that no
#' codebook describes are therefore added with a "TO BE COMPLETED MANUALLY"
#' description, and codebook variables that are not a column of any
#' `*_data.csv` file (e.g., because the data are stored as `.xlsx`) are left
#' out; both are reported in a message. Numeric ranges in the codebook's
#' `values` column, e.g., "1 to 7", are written as `minValue` and `maxValue`.
#'
#' psych-DS expects a single `data/` folder at the project root, so projects
#' created with `layout = "by_study"` cannot be fully psych-DS compliant; a
#' warning says so. Use `layout = "by_type"` instead.
#'
#' Fields that the file already contains and that this function does not
#' write (e.g., `funder`) are kept.
#'
#' Data file names in the templates follow the psych-DS convention of
#' `key-value` pairs ending in `_data`, e.g.,
#' `study-1_stage-processed_data.csv`. To check a project against the
#' standard itself, use the psych-DS validator
#' (<https://psych-ds.github.io/validator/>).
#'
#' @return
#' (Invisibly) a list with `path`, `name`, `description`, `variables`
#' (the variable names written), `undocumented` (columns added without a
#' codebook entry), and `dropped` (codebook variables left out).
#'
#' @examples
#' project <- file.path(tempdir(), "psychds_project")
#' create_project_skeleton(project, quiet = TRUE)
#'
#' # normally written by the codebook chunk in code/processing.qmd
#' write.csv(
#'   data.frame(
#'     variable = c("id", "rt"),
#'     description = c("Participant identifier", "Response time"),
#'     units = c("none", "milliseconds"),
#'     coding = c("none", "none")
#'   ),
#'   file.path(project, "data", "processed", "stage-processed_codebook.csv"),
#'   row.names = FALSE
#' )
#'
#' write_dataset_description(project, name = "My study", description = "A demo")
#' cat(readLines(file.path(project, "dataset_description.json")), sep = "\n")
#'
#' unlink(project, recursive = TRUE)
#'
#' @seealso [create_project_skeleton()], [validator()]
#'
#' @export
write_dataset_description <- function(
  project_root,
  name = NULL,
  description = NULL,
  use_citation = TRUE,
  quiet = FALSE
) {
  check_dir(project_root)
  check_flag(use_citation, "use_citation")
  check_flag(quiet, "quiet")
  for (arg in c("name", "description")) {
    value <- get(arg)
    if (!is.null(value) && (!is.character(value) || length(value) != 1 || is.na(value))) {
      stop("`", arg, "` must be a single string, or NULL.", call. = FALSE)
    }
  }
  placeholder <- "TO BE COMPLETED MANUALLY"
  json_path <- file.path(project_root, "dataset_description.json")

  # keep anything the file already contains (e.g., funder)
  existing <- if (file.exists(json_path)) {
    tryCatch(
      jsonlite::read_json(json_path, simplifyVector = FALSE),
      error = function(e) {
        stop("Could not read ", json_path, ": ", conditionMessage(e))
      }
    )
  } else {
    list()
  }

  # author, licence, etc. from CITATION.cff and LICENSE
  meta <- if (use_citation) project_metadata(project_root) else list()

  if (is.null(name)) {
    name <- existing$name %||% meta$name %||% basename(normalizePath(project_root))
  }
  if (is.null(description)) {
    description <- existing$description %||% meta$description %||% placeholder
  }

  detected <- detect_layout(project_root)
  if (detected$layout == "by_study") {
    warning(
      "psych-DS expects a single data/ folder at the project root, but this ",
      "project keeps its data in study_*/data/, so it cannot be fully psych-DS ",
      "compliant. Use layout = \"by_type\" for psych-DS compatible multi-study projects.",
      call. = FALSE
    )
  }

  # codebooks live alongside the data they describe
  data_dirs <- file.path(
    project_root,
    layout_expand(
      c("data/raw", "data/processed"),
      detected$layout,
      detected$studies
    )
  )
  codebooks <- unlist(lapply(data_dirs[dir.exists(data_dirs)], function(d) {
    list.files(d, pattern = "_codebook\\.csv$", recursive = TRUE, full.names = TRUE)
  }))

  variables <- list()
  for (f in sort(codebooks)) {
    cb <- tryCatch(
      utils::read.csv(f, colClasses = "character"),
      error = function(e) NULL
    )
    if (is.null(cb) || !"variable" %in% names(cb)) {
      warning("Skipping codebook without a 'variable' column: ", f)
      next
    }
    for (i in seq_len(nrow(cb))) {
      variable <- trimws(cb$variable[i])
      if (!nzchar(variable) || variable %in% names(variables)) {
        next
      }
      desc <- if ("description" %in% names(cb)) trimws(cb$description[i]) else ""
      coding <- if ("coding" %in% names(cb)) trimws(cb$coding[i]) else ""
      units <- if ("units" %in% names(cb)) trimws(cb$units[i]) else ""
      # psych-DS has no field for the coding, so it goes in the description
      if (
        nzchar(coding) &&
          !tolower(coding) %in% c("none", "na", "-") &&
          coding != placeholder
      ) {
        desc <- paste0(if (nzchar(desc)) paste0(desc, ". "), "Coding: ", coding)
      }
      entry <- list(
        "@type" = "PropertyValue",
        name = variable,
        description = if (nzchar(desc)) desc else placeholder,
        unitText = if (nzchar(units) && units != placeholder) units else "none"
      )
      # numeric ranges, e.g., "1 to 7", become minValue and maxValue
      if ("values" %in% names(cb)) {
        entry <- c(entry, values_range(cb$values[i]))
      }
      variables[[variable]] <- entry
    }
  }

  # psych-DS requires variableMeasured to list every column of every
  # *_data.csv file, and nothing else
  data_files <- psychds_data_files(project_root)
  columns <- unique(unlist(lapply(data_files, csv_columns)))
  undocumented <- character(0)
  dropped <- character(0)
  if (length(data_files) > 0) {
    undocumented <- setdiff(columns, names(variables))
    for (v in undocumented) {
      variables[[v]] <- list(
        "@type" = "PropertyValue",
        name = v,
        description = placeholder
      )
    }
    dropped <- setdiff(names(variables), columns)
    variables <- variables[names(variables) %in% columns]
  }

  if (length(variables) == 0) {
    warning(
      "No codebooks or *_data.csv files found under data/. psych-DS requires ",
      "'variableMeasured', so run the codebook chunk in code/processing.qmd first."
    )
  }

  out <- existing
  out[["@context"]] <- "https://schema.org/"
  out[["@type"]] <- "Dataset"
  out[["name"]] <- name
  out[["description"]] <- description
  # refreshed from CITATION.cff and LICENSE on every run, so they stay in step
  for (field in c("author", "license", "url", "identifier", "keywords")) {
    if (!is.null(meta[[field]])) {
      out[[field]] <- meta[[field]]
    }
  }
  out[["variableMeasured"]] <- unname(variables)

  jsonlite::write_json(out, json_path, pretty = TRUE, auto_unbox = TRUE, digits = NA)

  todo <- sum(vapply(
    variables,
    function(v) grepl(placeholder, v$description, fixed = TRUE),
    logical(1)
  ))
  if (!quiet) {
    message(
      "Wrote ",
      json_path,
      " with ",
      length(variables),
      " variable(s)",
      if (todo > 0) {
        paste0(
          ", ",
          todo,
          " of which still need a description (complete the codebook, then run this again)"
        )
      },
      "."
    )
    if (length(undocumented)) {
      message(
        "Not in any codebook, added with a placeholder description: ",
        paste(undocumented, collapse = ", "),
        ". Add a codebook for the data files they come from."
      )
    }
    if (length(dropped)) {
      message(
        "Left out, because they are not a column of any *_data.csv file (psych-DS ",
        "would report them as an error): ",
        paste(dropped, collapse = ", "),
        "."
      )
    }
  }

  invisible(list(
    path = json_path,
    name = name,
    description = description,
    variables = names(variables),
    undocumented = undocumented,
    dropped = dropped
  ))
}

`%||%` <- function(x, y) if (is.null(x)) y else x
