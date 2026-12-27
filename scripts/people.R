# The people behind R: R Core from doc/AUTHORS, since when releases list each member,
# and the authors each base package names in its DESCRIPTION.

AUTHORS_URL <- "https://raw.githubusercontent.com/wch/r-source/trunk/doc/AUTHORS"

# The oldest release that says who is in R Core, of December 1997. Its README names the group
# that has had write access "since mid-1997".
FIRST_CORE_LIST <- "0.60.0"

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
  # Up to R 2.10.1 each name has an address behind it, in <>.
  lines <- trimws(gsub("<[^>]*>", "", unlist(strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE))))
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

# The first and last release up to R 4.6.2 that lists each member, and the day they were added to
# the list on R's trunk: in README up to 1.1.1, in AUTHORS from 1.2.0 on. The members in newer
# releases are in rbase_core_listed.
core_lists <- function(path = "data/core-lists.tsv") {
  utils::read.delim(path, quote = "", colClasses = "character")
}

#' Which releases list each member of R Core.
#'
#' @param members data.frame with name and status, as parse_authors_file() gives.
#' @param lists core_lists().
#' @param listed data.frame(r_version, name), the members in the releases after those of `lists`.
#' @param releases data.frame(r_version, released).
#' @param stored data.frame(name, added), the members as the run before left them.
#' @param today the day a member is added who is in neither `lists` nor `stored`.
#' @return members with added, the day; first_r_version and first_released, the first release that lists
#'   them; last_r_version and last_released, the last one, for former members; and
#'   on_first_list, 1 when FIRST_CORE_LIST names them.
members_listed <- function(members, lists, listed, releases, stored, today = substr(now_utc(), 1, 10)) {
  day <- c(lists$added, stored$added)[match(members$name, c(lists$name, stored$name))]
  members$added <- ifelse(is.na(day), today, day)
  known <- data.frame(name = c(lists$name, lists$name, listed$name),
                      r_version = c(lists$first_release, lists$last_release, listed$r_version))
  known <- known[known$r_version %in% releases$r_version, ]
  known <- known[order(numeric_version(known$r_version)), ]
  released <- function(version) releases$released[match(version, releases$r_version)]
  members$first_r_version <- known$r_version[match(members$name, known$name)]
  members$first_released <- released(members$first_r_version)
  known <- known[rev(seq_len(nrow(known))), ]
  members$last_r_version <- ifelse(members$status == "former", known$r_version[match(members$name, known$name)], NA)
  members$last_released <- released(members$last_r_version)
  members$on_first_list <- as.integer(members$first_r_version %in% FIRST_CORE_LIST)
  members
}

#' When each member was one: from the day they were added to the list, or their first commit
#' when that is earlier.
#'
#' @param members members_listed().
#' @param first_commits data.frame(name, date), one row per owner of an account.
#' @return data.frame(name, from, left): from is a day, or "" for who was on the first list;
#'   left is the month they left, or NA.
core_terms <- function(members, first_commits) {
  from <- pmin(members$added, substr(first_commits$date[match(members$name, first_commits$name)], 1, 10),
               na.rm = TRUE)
  data.frame(name = members$name, from = ifelse(members$on_first_list == 1L, "", from), left = members$left)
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
