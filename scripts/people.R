# The people behind R: R Core from doc/AUTHORS, and the authors each base
# package names in its DESCRIPTION.

AUTHORS_URL <- "https://raw.githubusercontent.com/wch/r-source/trunk/doc/AUTHORS"

# Family names of two words, which the split at the last space would break.
TWO_WORD_FAMILIES <- c("Temple Lang")

split_name <- function(name) {
  name <- trimws(gsub("\\s+", " ", name))
  for (family in TWO_WORD_FAMILIES) {
    suffix <- paste0(" ", family)
    if (endsWith(name, suffix)) {
      return(c(substr(name, 1, nchar(name) - nchar(suffix)), family))
    }
  }
  space <- regexpr(" [^ ]*$", name)
  if (space < 0) return(c(name, ""))
  c(substr(name, 1, space - 1), substr(name, space + 1, nchar(name)))
}

people_frame <- function(name, status, left) {
  parts <- lapply(name, split_name)
  data.frame(name = name,
             given = vapply(parts, `[`, "", 1),
             family = vapply(parts, `[`, "", 2),
             status = status, left = left, stringsAsFactors = FALSE)
}

parse_authors_file <- function(text) {
  lines <- trimws(unlist(strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE)))
  start <- grep("currently consisting of", lines, fixed = TRUE)
  if (length(start) != 1) stop("doc/AUTHORS no longer says who is 'currently consisting of'")
  rest <- lines[-seq_len(start)]

  # Paragraphs after that line: the current members, then the "plus ..." one.
  paragraph <- cumsum(rest == "")
  paragraphs <- lapply(split(rest, paragraph), function(p) p[p != ""])
  paragraphs <- Filter(length, paragraphs)
  plus <- grep("^plus ", vapply(paragraphs, `[`, "", 1))
  if (length(paragraphs) < 2 || length(plus) != 1 || plus != 2) {
    stop("doc/AUTHORS no longer has a current list followed by a 'plus ...' paragraph")
  }
  current <- paragraphs[[1]]
  former_text <- sub("^plus ", "", paste(paragraphs[[plus]], collapse = " "))
  former_text <- sub("\\.$", "", trimws(former_text))
  entries <- trimws(unlist(strsplit(former_text, ",\\s*(and\\s+)?|\\s+and\\s+")))
  entries <- entries[nzchar(entries)]

  date <- "^(.+?)\\s+up to ([A-Za-z]+) ([0-9]{4})$"
  month <- match(sub(date, "\\2", entries), month.name)
  if (!length(entries) || !all(grepl(date, entries)) || anyNA(month)) {
    stop("doc/AUTHORS: cannot read the former members from '", former_text, "'")
  }
  left <- sprintf("%s-%02d", sub(date, "\\3", entries), month)

  rbind(people_frame(current, "current", NA_character_),
        people_frame(sub(date, "\\1", entries), "former", left))
}

# The people a DESCRIPTION Author or Maintainer field names, as given and family.
parse_person_field <- function(field) {
  if (is.na(field)) return(character())
  field <- gsub("<[^>]*>|\\[[^]]*\\]|\\([^)]*\\)", " ", field)
  parts <- trimws(unlist(strsplit(field, ",|\\band\\b|\n")))
  gsub("\\s+", " ", parts[nzchar(parts)])
}

# Each package's row for its newest release only.
current_release <- function(packages) {
  version <- numeric_version(packages$r_version, strict = FALSE)
  newest <- vapply(split(seq_len(nrow(packages)), packages$package),
                   function(i) i[order(version[i], decreasing = TRUE)[1]], 1L)
  packages[sort(unname(newest)), , drop = FALSE]
}

package_authors <- function(packages) {
  packages <- current_release(packages)
  rows <- lapply(seq_len(nrow(packages)), function(i) {
    author <- packages$author[i]
    names <- if (!is.na(author) && grepl("R Core Team and contributors worldwide", author, fixed = TRUE)) {
      "R Core Team"
    } else {
      parse_person_field(author)
    }
    maintainer <- parse_person_field(packages$maintainer[i])
    person <- function(names, role) {
      if (!length(names)) return(NULL)
      parts <- lapply(names, function(n) if (n == "R Core Team") c(n, "") else split_name(n))
      data.frame(package = packages$package[i],
                 given = vapply(parts, `[`, "", 1), family = vapply(parts, `[`, "", 2),
                 role = role, comment = NA_character_, stringsAsFactors = FALSE)
    }
    rbind(person(names, "aut"), person(maintainer, "cre"))
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(package = character(), given = character(), family = character(),
                      role = character(), comment = character(), stringsAsFactors = FALSE)
  }
  out
}
