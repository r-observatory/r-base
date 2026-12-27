# Whom the subjects of R's commits credit, and what is taken out of a subject before it
# is stored: e-mail addresses, and the names of people who asked not to be listed.

ADDRESS_GONE <- "[address removed]"
NAME_GONE <- "[name removed]"

# An e-mail address, whole or shortened like someone@...org. Its end is a top-level domain that
# exists, which x@Dim, @param, Authors@R, fit@cov.unscaled and x@p.value don't have. The file is
# IANA's list: a short one of our own let the addresses of two people through.
ADDRESS <- local({
  endings <- grep("^#", readLines("data/top-level-domains.txt"), value = TRUE, invert = TRUE)
  sprintf("[\\p{L}\\p{N}._%%+-]+@(?:(?:[\\p{L}\\p{N}-]+\\.)+|\\.{2,})(?i:%s)(?![\\p{L}\\p{N}_-])",
          paste(endings, collapse = "|"))
})

# Take the addresses out. One in brackets behind a name goes with its brackets. Elsewhere
# it can stand for the name, so a note says that it was there.
without_addresses <- function(text) {
  text <- gsub(paste0("(\\p{Lu}[\\p{L}'\u2019-]+)\\s*[<(\\[]\\s*", ADDRESS, "\\s*(?:>+|[)\\]])"), "\\1",
               text, perl = TRUE)
  gsub(paste0("<", ADDRESS, ">+|", ADDRESS), ADDRESS_GONE, text, perl = TRUE)
}

# The small words inside a family name.
PARTICLE <- "(?:van|von|de|der|den|da|di|du|la|le|ten|el)"

# Replace each of `names` where it stands as a whole, in any capitals: the longest first, or
# a shorter one would leave the rest of it. A letter next to it, also after a hyphen or an
# apostrophe, makes it another name, as in "Ana Alder-Birch"; the 's of "Ana Alder's" doesn't.
# A family name can go on after a small word, as in "Ana Alder de B.", and goes with it.
without_names <- function(text, names) {
  for (words in strsplit(names[order(-nchar(names))], "\\s+")) {
    text <- gsub(sprintf("%s(?i:%s)%s(?:(?:\\s+%s)+\\s+\\p{Lu}\\p{L}*)?",
                         "(?<!\\p{L})(?<!\\p{L}['\u2019-])", paste0("\\Q", words, "\\E", collapse = "\\s+"),
                         "(?!\\p{L}|-\\p{L}|['\u2019](?![sS](?!\\p{L}))\\p{L})", PARTICLE),
                 NAME_GONE, text, perl = TRUE)
  }
  text
}

# A first name, then up to three initials, particles or names, then a last name. A word of
# capitals only is no name, which keeps out "Autoconf CVS" and "BUG FIXES".
NAME <- local({
  first <- "\\p{Lu}\\p{Ll}+(?:-\\p{L}\\p{Ll}+)*"
  last <- "\\p{Lu}(?:['\u2019]\\p{Lu})?\\p{Ll}\\p{L}*(?:-\\p{L}+)*"
  sprintf("%s(?:\\s+(?:\\p{Lu}\\.?|%s|%s)){0,3}\\s+%s(?!\\p{L})", first, PARTICLE, last, last)
})

# The words that give credit when a name follows: by, from and with (and "form", "fom" and
# "fron", as some commits spell it) with the word before them when that says what for, "suggestion of"
# and the like, and thanks.
CREDIT_WORDS <- local({
  done <- paste0("(?:report|suggest|patch|fix|contribut|provid|request|spott|found|post|written|",
                 "propos|submitt|notic|identif|discover|sent|prompt|point|inspir|motivat|updat|chang|",
                 "correct|improv|translat|code|comment|tweak|typo|enhanc|cleanup|speedup|example)\\p{L}*")
  paste0("(?:", done, "\\s+(?:out\\s+)?)?(?:by|from|form|fom|fron|with|via)|",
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

#' More credits of the people in `known`: where the name stands alone in brackets or at the
#' end, and before what they gave, as in "Ana Alder's patch". Only for people whom other
#' subjects credit in words, because "(El Capitan)" and "Merged Martin's changes" look the same.
#' @return data.frame(revision, name, words): words are those after the name, "" when it stands alone.
read_known_credits <- function(revision, subject, known) {
  none <- data.frame(revision = integer(), name = character(), words = character())
  if (length(known) == 0L) return(none)
  name <- sprintf("(?<!\\p{L})(%s)(?!\\p{L})", paste0("\\Q", known[order(-nchar(known))], "\\E", collapse = "|"))
  given <- "(?:(?:patch|suggest|request|fix|chang|bug)\\p{L}*|PR\\s?#?\\d+|pointed out)"
  places <- c(sprintf("%s(?:['\u2019`]s?)?\\s+((?:[\\p{L}-]+\\s+)?%s)", name, given),
              sprintf("[(\\[]%s(?:[,;:][^)\\]]*)?[)\\]]()", name),
              sprintf("[,;]\\s+%s\\s*[.]?$()", name))
  rows <- lapply(places, function(place) {
    hits <- regmatches(subject, regexec(place, subject, perl = TRUE))
    at <- which(lengths(hits) > 0L)
    data.frame(revision = revision[at], name = vapply(hits[at], `[`, "", 2L),
               words = tolower(vapply(hits[at], `[`, "", 3L)))
  })
  credits <- do.call(rbind, c(list(none), rows))
  credits <- credits[order(match(credits$revision, revision)), ]
  rownames(credits) <- NULL
  credits
}

#' The people that commits credit and who were not members of R Core at that time.
#'
#' @param commits data.frame(revision, committed_at, subject).
#' @param corrections credit_corrections(): a name found, and the person's name, or "" when
#'   it is no credit; for every commit, or for the one in `revision`.
#' @param terms core_terms(), when each member of R Core was one.
#' @return data.frame(revision, name, words), one row per commit and person.
commit_credits <- function(commits, corrections, terms) {
  credits <- read_credits(commits$revision, commits$subject)
  nobody <- corrections$found[!nzchar(corrections$name) & !nzchar(corrections$revision)]
  credits <- rbind(credits, read_known_credits(commits$revision, commits$subject,
                                               setdiff(credits$name, nobody)))
  credits <- credits[order(match(credits$revision, commits$revision)), ]
  correction <- function(revision) {
    match(paste(credits$name, revision), paste(corrections$found, corrections$revision))
  }
  at <- ifelse(is.na(correction(credits$revision)), correction(""), correction(credits$revision))
  credits$name[!is.na(at)] <- corrections$name[at[!is.na(at)]]
  date <- commits$committed_at[match(credits$revision, commits$revision)]
  term <- terms[match(credits$name, terms$name), ]
  # Not known, for a name that is no member's, is no.
  member <- (substr(date, 1, 10) >= term$from & (is.na(term$left) | substr(date, 1, 7) <= term$left)) %in% TRUE
  credits <- credits[nzchar(credits$name) & !member, ]
  credits <- credits[!duplicated(credits[c("revision", "name")]), ]
  rownames(credits) <- NULL
  credits
}

# `names`, with every way of writing them that the corrections know. Capitals don't count.
all_spellings <- function(names, corrections) {
  corrections <- corrections[nzchar(corrections$name), ]
  of <- function(x, people) tolower(x) %in% tolower(people)
  people <- union(names, corrections$name[of(corrections$found, names)])
  union(people, corrections$found[of(corrections$name, people)])
}

# The files of data/ that people.R and this script read.
people_files <- function() {
  list(corrections = credit_corrections(), left_out = left_out_names(), core_lists = core_lists())
}

credit_corrections <- function(path = "data/credit-names.tsv") {
  utils::read.delim(path, quote = "", colClasses = "character", na.strings = character(), encoding = "UTF-8")
}

# The names in the file and the lines they are on, one per line; # starts a comment.
left_out_names <- function(path = "data/not-listed.txt") {
  names <- trimws(gsub("\\s+", " ", sub("#.*", "", readLines(path, encoding = "UTF-8", warn = FALSE))))
  data.frame(line = which(nzchar(names)), name = names[nzchar(names)])
}

# Two words or more. One alone, such as "Mark" or "Will", would be taken out of ordinary text.
is_full_name <- function(name) grepl("\\p{L}\\S*\\s+\\S*\\p{L}", name, perl = TRUE)
