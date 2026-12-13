# Internal helpers for psych-DS metadata, shared by
# write_dataset_description() and validator().

# psych-DS data files: "*_data.csv" anywhere under the project's data/
# folder(s). psych-DS itself only looks under a data/ folder at the project
# root; in the by-study layout these are study_*/data/ instead.
psychds_data_files <- function(project_root) {
  detected <- detect_layout(project_root)
  dirs <- file.path(
    project_root,
    layout_expand("data", detected$layout, detected$studies)
  )
  dirs <- dirs[dir.exists(dirs)]
  files <- unlist(lapply(dirs, function(d) {
    list.files(d, pattern = "_data\\.csv$", recursive = TRUE, full.names = TRUE)
  }))
  if (is.null(files)) character(0) else sort(files)
}

# column names of a .csv file, or NULL if it cannot be read
csv_columns <- function(path) {
  header <- tryCatch(
    names(utils::read.csv(
      path,
      nrows = 1,
      check.names = FALSE,
      fileEncoding = "UTF-8-BOM"
    )),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  header
}

# is a value from a template still a placeholder?
is_placeholder <- function(x) {
  is.null(x) ||
    length(x) == 0 ||
    !nzchar(trimws(as.character(x[[1]]))) ||
    grepl(
      "goes here|TO BE COMPLETED MANUALLY|username/repository|0000-0000-0000-0000|zenodo\\.0000000",
      as.character(x[[1]])
    )
}

# URL for common SPDX licence identifiers, which schema.org prefers
license_url <- function(spdx) {
  urls <- c(
    "CC-BY-4.0" = "https://creativecommons.org/licenses/by/4.0/",
    "CC0-1.0" = "https://creativecommons.org/publicdomain/zero/1.0/",
    "CC-BY-SA-4.0" = "https://creativecommons.org/licenses/by-sa/4.0/",
    "MIT" = "https://opensource.org/licenses/MIT"
  )
  if (spdx %in% names(urls)) unname(urls[[spdx]]) else spdx
}

# SPDX identifier from the first lines of a LICENSE file, or NULL
license_from_file <- function(project_root) {
  candidates <- list.files(project_root, pattern = "^licen[cs]e(\\.md|\\.txt)?$", ignore.case = TRUE, full.names = TRUE)
  if (length(candidates) == 0) {
    return(NULL)
  }
  text <- paste(utils::head(readLines(candidates[1], warn = FALSE), 5), collapse = " ")
  if (grepl("CC0|Public Domain Dedication", text, ignore.case = TRUE)) {
    "CC0-1.0"
  } else if (grepl("Attribution-ShareAlike 4\\.0|CC BY-SA 4\\.0", text)) {
    "CC-BY-SA-4.0"
  } else if (grepl("Attribution 4\\.0|CC BY 4\\.0", text)) {
    "CC-BY-4.0"
  } else if (grepl("^\\s*(MIT License|MIT)\\b", text) || grepl("YEAR:|COPYRIGHT HOLDER:", text)) {
    "MIT"
  } else {
    NULL
  }
}

# schema.org metadata from CITATION.cff and LICENSE, skipping template
# placeholders. Returns a named list holding only the fields that were found.
project_metadata <- function(project_root) {
  out <- list()
  cff_path <- file.path(project_root, "CITATION.cff")
  cff <- if (file.exists(cff_path)) {
    tryCatch(yaml::read_yaml(cff_path), error = function(e) NULL)
  }

  if (!is.null(cff)) {
    if (!is_placeholder(cff$title)) {
      out$name <- cff$title
    }
    if (!is_placeholder(cff$abstract)) {
      out$description <- cff$abstract
    }
    authors <- lapply(cff$authors %||% list(), function(a) {
      if (!is.null(a$name) && !is_placeholder(a$name)) {
        # an organisation or team
        return(list("@type" = "Organization", name = a$name))
      }
      if (is_placeholder(a$`family-names`)) {
        return(NULL)
      }
      person <- list("@type" = "Person")
      if (!is_placeholder(a$`given-names`)) {
        person$givenName <- a$`given-names`
      }
      person$familyName <- a$`family-names`
      if (!is_placeholder(a$orcid)) {
        person$identifier <- a$orcid
      }
      person
    })
    authors <- Filter(Negate(is.null), authors)
    if (length(authors) > 0) {
      out$author <- authors
    }
    if (!is_placeholder(cff$doi)) {
      out$identifier <- paste0("https://doi.org/", sub("^https?://(dx\\.)?doi\\.org/", "", cff$doi))
    }
    url <- cff$url %||% cff$`repository-code`
    if (!is_placeholder(url)) {
      out$url <- url
    }
    if (length(cff$keywords) > 0) {
      out$keywords <- as.list(unlist(cff$keywords))
    }
    if (!is_placeholder(cff$license)) {
      out$license <- license_url(as.character(cff$license[[1]]))
    }
  }

  if (is.null(out$license)) {
    spdx <- license_from_file(project_root)
    if (!is.null(spdx)) {
      out$license <- license_url(spdx)
    }
  }
  out
}

# numeric range from a codebook "values" entry such as "1 to 7"
values_range <- function(values) {
  parts <- strsplit(trimws(values), " to ", fixed = TRUE)[[1]]
  if (length(parts) != 2) {
    return(NULL)
  }
  nums <- suppressWarnings(as.numeric(parts))
  if (anyNA(nums)) {
    return(NULL)
  }
  list(minValue = nums[1], maxValue = nums[2])
}

# problems with a dataset_description.json that the psych-DS validator
# reports as errors, as a character vector (empty if none)
psychds_json_problems <- function(project_root) {
  dd_path <- file.path(project_root, "dataset_description.json")
  dd <- tryCatch(
    jsonlite::read_json(dd_path, simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(dd)) {
    return("dataset_description.json is not valid JSON.")
  }
  problems <- character(0)
  missing_keys <- c("name", "description", "variableMeasured")[
    !c("name", "description", "variableMeasured") %in% names(dd)
  ]
  if (length(missing_keys)) {
    problems <- c(problems, paste0("missing required field(s): ", paste(missing_keys, collapse = ", ")))
  }
  if (!identical(dd[["@type"]], "Dataset")) {
    problems <- c(problems, "'@type' should be \"Dataset\"")
  }
  if (is.null(dd[["@context"]]) || !grepl("schema.org", as.character(dd[["@context"]][[1]]))) {
    problems <- c(problems, "'@context' should be \"https://schema.org/\"")
  }

  variables <- vapply(
    dd$variableMeasured %||% list(),
    function(v) if (is.list(v)) as.character(v$name %||% "") else as.character(v),
    ""
  )
  data_files <- psychds_data_files(project_root)
  columns <- unique(unlist(lapply(data_files, csv_columns)))
  if (length(data_files) > 0) {
    unlisted <- setdiff(columns, variables)
    if (length(unlisted)) {
      problems <- c(
        problems,
        paste0("columns not in variableMeasured: ", paste(unlisted, collapse = ", "))
      )
    }
    unused <- setdiff(variables, columns)
    if (length(unused)) {
      problems <- c(
        problems,
        paste0("variables not in any *_data.csv file: ", paste(unused, collapse = ", "))
      )
    }
  }
  problems
}
