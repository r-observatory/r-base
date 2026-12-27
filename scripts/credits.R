# Whom the subjects of R's commits credit, and what is taken out of a subject before it
# is stored: e-mail addresses, and the names of people who asked not to be listed.

ADDRESS_GONE <- "[address removed]"
NAME_GONE <- "[name removed]"

# An e-mail address, whole or shortened like someone@...org. Not an address are x@Dim,
# @param, Authors@R and root@host: they have no domain with a dot in it.
ADDRESS <- "[[:alnum:]._%+-]+@(?:(?:[[:alnum:]-]+\\.)+|\\.{2,})[[:alpha:]]{2,}"

# Take the addresses out. One in brackets behind a name goes with its brackets. Elsewhere
# it can stand for the name, so a note says that it was there.
without_addresses <- function(text) {
  text <- gsub(paste0("(\\p{Lu}[\\p{L}'\u2019-]+)\\s*[<(\\[]\\s*", ADDRESS, "\\s*(?:>+|[)\\]])"), "\\1",
               text, perl = TRUE)
  gsub(paste0("<", ADDRESS, ">+|", ADDRESS), ADDRESS_GONE, text, perl = TRUE)
}

# Replace each of `names` where it stands as a whole.
without_names <- function(text, names) {
  for (words in strsplit(names, "\\s+")) {
    text <- gsub(paste0("(?<!\\p{L})", paste0("\\Q", words, "\\E", collapse = "\\s+"), "(?!\\p{L})"),
                 NAME_GONE, text, perl = TRUE)
  }
  text
}

# A first name, then up to three initials, particles or names, then a last name. A word of
# capitals only is no name, which keeps out "Autoconf CVS" and "BUG FIXES".
NAME <- local({
  first <- "\\p{Lu}\\p{Ll}+(?:-\\p{L}\\p{Ll}+)*"
  last <- "\\p{Lu}(?:['\u2019]\\p{Lu})?\\p{Ll}\\p{L}*(?:-\\p{L}+)*"
  between <- "\\p{Lu}\\.?|van|von|de|der|den|da|di|du|la|le|ten|el"
  sprintf("%s(?:\\s+(?:%s|%s)){0,3}\\s+%s(?!\\p{L})", first, between, last, last)
})

# The words that give credit when a name follows: by, from and with (and "form" and "fom", as
# some commits spell it) with the word before them when that says what for, "suggestion of"
# and the like, and thanks.
CREDIT_WORDS <- local({
  done <- paste0("(?:report|suggest|patch|fix|contribut|provid|request|spott|found|post|written|",
                 "propos|submitt|notic|identif|discover|sent|prompt|point|inspir|motivat|updat|chang|",
                 "correct|improv|translat|code|comment|tweak|typo|enhanc|cleanup|speedup|example)\\p{L}*")
  paste0("(?:", done, "\\s+(?:out\\s+)?)?(?:by|from|form|fom|with|via)|",
         "(?:courtesy|suggestions?|wish(?:es)?|advice|example|post)\\s+of|",
         "thank(?:s|ing)?(?:\\s+again)?(?:\\s+(?:to|for))?|acknowledge")
})

# The words, then one name or a list of them.
CREDIT <- local({
  name <- sprintf("(?:%s|%s)", NAME, "\\[name removed\\]")
  sprintf("(?<!\\p{L})((?i:%s)):?\\s+(?:%s\\s*\\(|(?:Dr|Prof)\\.?\\s+)?(%s(?:\\s*(?:,\\s*and|,|and|&|via)\\s+%s)*)",
          CREDIT_WORDS, "\\[address removed\\]", name, name)
})

#' The names that some subjects credit, as they are written there.
#' @return data.frame(revision, name, words), in the order of the text.
read_credits <- function(revision, subject) {
  hits <- gregexpr(CREDIT, subject, perl = TRUE)
  rows <- lapply(which(vapply(hits, `[`, 1L, 1L) > 0L), function(i) {
    start <- attr(hits[[i]], "capture.start")
    group <- function(k) substring(subject[i], start[, k], start[, k] + attr(hits[[i]], "capture.length")[, k] - 1L)
    names <- regmatches(group(2L), gregexpr(NAME, group(2L), perl = TRUE))
    data.frame(revision = rep(revision[i], sum(lengths(names))), name = gsub("\\s+", " ", unlist(names)),
               words = rep(tolower(gsub("\\s+", " ", group(1L))), lengths(names)))
  })
  do.call(rbind, c(list(data.frame(revision = integer(), name = character(), words = character())), rows))
}

#' The people that commits credit and who were not members of R Core at that time.
#'
#' @param commits data.frame(revision, committed_at, subject).
#' @param corrections credit_corrections(): a name found, and the person's name, or "" when
#'   it is no person's.
#' @param terms core_terms(), when each member of R Core was one.
#' @return data.frame(revision, name, words), one row per commit and person.
commit_credits <- function(commits, corrections, terms) {
  credits <- read_credits(commits$revision, commits$subject)
  at <- match(credits$name, corrections$found)
  credits$name[!is.na(at)] <- corrections$name[at[!is.na(at)]]
  date <- commits$committed_at[match(credits$revision, commits$revision)]
  term <- terms[match(credits$name, terms$name), ]
  member <- !is.na(term$from) & substr(date, 1, 10) >= term$from &
    (is.na(term$left) | substr(date, 1, 7) <= term$left)
  credits <- credits[nzchar(credits$name) & !member, ]
  credits <- credits[!duplicated(credits[c("revision", "name")]), ]
  rownames(credits) <- NULL
  credits
}

# `names`, with every way of writing them that the corrections know.
all_spellings <- function(names, corrections) {
  people <- union(names, corrections$name[corrections$found %in% names & nzchar(corrections$name)])
  union(people, corrections$found[corrections$name %in% people])
}

# The files of data/ that people.R and this script read.
people_files <- function() {
  list(corrections = credit_corrections(), left_out = left_out_names(), core_lists = core_lists())
}

credit_corrections <- function(path = "data/credit-names.tsv") {
  utils::read.delim(path, quote = "", colClasses = "character", na.strings = character(), encoding = "UTF-8")
}

# The names in the file, one per line; a line that starts with # is a comment.
left_out_names <- function(path = "data/not-listed.txt") {
  lines <- trimws(readLines(path, encoding = "UTF-8", warn = FALSE))
  lines[nzchar(lines) & !startsWith(lines, "#")]
}
