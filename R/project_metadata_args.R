# Internal helpers for the title, authors, and license arguments of
# create_project_skeleton().

# authors as a list of list(given, family, orcid). Accepts a character
# vector of names ("Ian Hussey") or utils::person() objects, whose ORCID is
# taken from comment = c(ORCID = "..."), as in DESCRIPTION files.
normalise_authors <- function(authors) {
  if (is.null(authors) || length(authors) == 0) {
    return(list())
  }
  if (inherits(authors, "person")) {
    return(lapply(seq_along(authors), function(i) {
      p <- authors[i]
      given <- paste(p$given, collapse = " ")
      family <- paste(p$family, collapse = " ")
      orcid <- p$comment[["ORCID"]] %||% NA_character_
      list(
        given = if (nzchar(given)) given else NA_character_,
        family = if (nzchar(family)) family else NA_character_,
        orcid = if (is.na(orcid) || !nzchar(orcid)) NA_character_ else sub("^(https?://orcid\\.org/)?", "https://orcid.org/", orcid)
      )
    }))
  }
  if (!is.character(authors) || anyNA(authors)) {
    stop("`authors` must be a character vector of names or a person() object.", call. = FALSE)
  }
  lapply(trimws(authors), function(a) {
    words <- strsplit(a, "\\s+")[[1]]
    if (length(words) == 1) {
      list(given = NA_character_, family = words, orcid = NA_character_)
    } else {
      list(
        given = paste(utils::head(words, -1), collapse = " "),
        family = utils::tail(words, 1),
        orcid = NA_character_
      )
    }
  })
}

# "Ian Hussey, Jane Doe"
author_names <- function(authors) {
  paste(vapply(authors, function(a) {
    paste(stats::na.omit(c(a$given, a$family)), collapse = " ")
  }, ""), collapse = ", ")
}

# "Hussey, I., & Doe, J." for the README's suggested citation
author_citation <- function(authors) {
  parts <- vapply(authors, function(a) {
    initials <- if (is.na(a$given)) {
      ""
    } else {
      paste0(", ", paste0(substr(strsplit(a$given, "\\s+")[[1]], 1, 1), ".", collapse = " "))
    }
    paste0(a$family, initials)
  }, "")
  if (length(parts) <= 1) {
    parts
  } else {
    paste0(paste(utils::head(parts, -1), collapse = ", "), ", & ", utils::tail(parts, 1))
  }
}

# escape a value for a double-quoted YAML string
yaml_quote <- function(x) {
  paste0("\"", gsub("\"", "\\\\\"", gsub("\\\\", "\\\\\\\\", x)), "\"")
}

# CITATION.cff "authors:" block
cff_authors <- function(authors) {
  if (length(authors) == 0) {
    return(c(
      "  - family-names: \"family name goes here\"",
      "    given-names: \"given name goes here\"",
      "    orcid: \"https://orcid.org/0000-0000-0000-0000\""
    ))
  }
  unlist(lapply(authors, function(a) {
    c(
      paste0("  - family-names: ", yaml_quote(a$family)),
      if (!is.na(a$given)) paste0("    given-names: ", yaml_quote(a$given)),
      if (!is.na(a$orcid)) paste0("    orcid: ", yaml_quote(a$orcid))
    )
  }))
}

license_names <- c(
  "CC-BY-4.0" = "CC BY 4.0",
  "CC0-1.0" = "CC0 1.0",
  "MIT" = "MIT"
)

# text of the LICENSE file
license_text <- function(license, authors) {
  switch(
    license,
    "CC-BY-4.0" = c(
      "Creative Commons Attribution 4.0 International (CC BY 4.0)",
      "",
      "This work is licensed under the Creative Commons Attribution 4.0",
      "International License. You are free to share and adapt the material for",
      "any purpose, even commercially, under the terms below:",
      "",
      "  - Attribution - You must give appropriate credit, provide a link to the",
      "    license, and indicate if changes were made.",
      "",
      "No additional restrictions - You may not apply legal terms or technological",
      "measures that legally restrict others from doing anything the license permits.",
      "",
      "Full license text: https://creativecommons.org/licenses/by/4.0/legalcode"
    ),
    "CC0-1.0" = c(
      "CC0 1.0 Universal (CC0 1.0) Public Domain Dedication",
      "",
      "To the extent possible under law, the authors have waived all copyright",
      "and related or neighboring rights to this work. You can copy, modify,",
      "distribute, and use the work, even for commercial purposes, all without",
      "asking permission.",
      "",
      "Full license text: https://creativecommons.org/publicdomain/zero/1.0/legalcode"
    ),
    "MIT" = c(
      "MIT License",
      "",
      paste0(
        "Copyright (c) ",
        format(Sys.Date(), "%Y"),
        " ",
        if (length(authors)) author_names(authors) else "copyright holders"
      ),
      "",
      "Permission is hereby granted, free of charge, to any person obtaining a copy",
      "of this software and associated documentation files (the \"Software\"), to deal",
      "in the Software without restriction, including without limitation the rights",
      "to use, copy, modify, merge, publish, distribute, sublicense, and/or sell",
      "copies of the Software, and to permit persons to whom the Software is",
      "furnished to do so, subject to the following conditions:",
      "",
      "The above copyright notice and this permission notice shall be included in all",
      "copies or substantial portions of the Software.",
      "",
      "THE SOFTWARE IS PROVIDED \"AS IS\", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR",
      "IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,",
      "FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE",
      "AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER",
      "LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,",
      "OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE",
      "SOFTWARE."
    )
  )
}
