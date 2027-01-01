# How many lines each commit to R's trunk added and deleted, by the kind of file they are in.
# data/line-kinds.tsv has the kinds. Its first rule that fits a file decides.

# How git compares a commit with the one before it.
#   -w  A line counts when more than its white space changed, so new indents and line ends don't.
#   -M, -C, --find-copies-harder  A file that is at least half the same as another, git's own limit, is that
#       file, moved or copied, and only the lines that differ count. The other file can be any in the tree.
#   -l0  No limit on how many files are compared, so a commit with many files is counted like a small one.
LINE_OPTIONS <- c("--raw", "--numstat", "-z", "-w", "-M", "-C", "--find-copies-harder", "-l0")

# The rules, in order: data.frame(kind, files, example, why). `files` is a regular expression for the
# path, and empty in the last rule, which takes what is left.
line_kinds <- function(path = "data/line-kinds.tsv") {
  utils::read.delim(path, quote = "", comment.char = "", na.strings = character(), colClasses = "character")
}

# The kind of each file, by its path.
file_kind <- function(paths, kinds) {
  kind <- rep(NA_character_, length(paths))
  for (i in seq_len(nrow(kinds))) {
    open <- which(is.na(kind))
    kind[open[grepl(kinds$files[i], paths[open], perl = TRUE)]] <- kinds$kind[i]
  }
  kind
}

# An id of how lines are counted. When it changes, a run counts those of all commits again.
line_rules <- function(kinds = line_kinds()) {
  digest::digest(paste(c(LINE_OPTIONS, kinds$kind, kinds$files), collapse = "\n"), algo = "md5", serialize = FALSE)
}

# git's output as one string, with \x1d for each NUL, which a string in R cannot hold.
read_git <- function(args, input) {
  files <- tempfile(c("git-in-", "git-out-"))
  on.exit(unlink(files))
  writeLines(input, files[1L])
  status <- system2("git", args, stdin = files[1L], stdout = files[2L])
  if (status != 0) stop("git ", paste(args[seq_len(min(length(args), 4))], collapse = " "), " failed (status ", status, ")")
  bytes <- readBin(files[2L], "raw", file.size(files[2L]))
  bytes[bytes == 0L] <- as.raw(0x1d)
  rawToChar(bytes)
}

# The changes of these commits, each compared with its first parent. With `back`, from the commit to
# its parent, and only the files that the parent has and that are like one in the commit.
read_line_changes <- function(dir, shas, back = FALSE) {
  if (!length(shas)) return(parse_line_changes(""))
  parse_line_changes(read_git(c("-C", dir, "log", "--no-walk=unsorted", "--stdin", "--first-parent",
                                "--diff-merges=first-parent", "--format=%x1e%H", LINE_OPTIONS,
                                if (back) c("-R", "--diff-filter=CR")), shas))
}

# Read git's output for LINE_OPTIONS. After each commit come its files, `:<modes and hashes> <status>`
# and the name, then their lines, `<added>\t<deleted>\t<name>`. A moved or copied file has two names, the
# old one first, each on its own, and a binary file has - for its lines.
# @return data.frame(sha, status, old, file, added, deleted), a row per file. `status` is git's letter:
#   A, C, D, M, R or T. A binary file has 0 lines, and so has one in which only white space changed.
parse_line_changes <- function(text) {
  records <- strsplit(text, "\x1e", fixed = TRUE, useBytes = TRUE)[[1L]]
  records <- records[nzchar(records)]
  parts <- strsplit(sub("\x1d\n?", "\x1d", records, useBytes = TRUE), "\x1d", fixed = TRUE, useBytes = TRUE)
  sha <- rep(vapply(parts, `[`, "", 1L), lengths(parts) - 1L)
  part <- as.character(unlist(lapply(parts, `[`, -1L)))
  Encoding(part) <- "UTF-8"

  at <- grep("^:[0-7]+ [0-7]+ [0-9a-f]+ [0-9a-f]+ [A-Z][0-9]*$", part)
  status <- substr(sub("^.* ", "", part[at]), 1L, 1L)
  two <- status %in% c("C", "R")
  files <- data.frame(sha = sha[at], status = status, old = ifelse(two, part[at + 1L], NA_character_),
                      file = part[at + 1L + two], added = integer(length(at)), deleted = integer(length(at)))

  at <- grep("^([0-9]+|-)\t([0-9]+|-)\t", part)
  lines <- strsplit(part[at], "\t", fixed = TRUE)
  name <- sub("^[^\t]*\t[^\t]*\t", "", part[at])
  two <- name == ""
  name[two] <- part[at[two] + 2L]
  i <- match(paste(sha[at], name), paste(files$sha, files$file))
  if (anyNA(i)) stop("git's log has lines and no change for ", name[is.na(i)][1L])
  number <- function(j) {
    x <- vapply(lines, `[`, "", j)
    as.integer(ifelse(x == "-", "0", x))
  }
  files$added[i] <- number(1L)
  files$deleted[i] <- number(2L)
  files
}

#' The lines of some commits, by kind.
#'
#' What a copy lacks of the file it was made from is no deletion, because that file stays. In the same
#' way a deleted file that is at least half the same as one that stays counts only the lines that are
#' not in that one. So a move in two commits, first the copy and then the end of the old file, counts
#' as little as a move in one.
#'
#' @param commits data.frame(revision, sha).
#' @return data.frame(revision, kind, files, added, deleted), a row per commit and kind in which a line
#'   changed. `files` are those with such a line.
count_commit_lines <- function(dir, commits, kinds) {
  files <- read_line_changes(dir, commits$sha)
  files$deleted[files$status == "C"] <- 0L
  gone <- which(files$status == "D")
  back <- read_line_changes(dir, unique(files$sha[gone]), back = TRUE)
  like <- match(paste(files$sha, files$file)[gone], paste(back$sha, back$file))
  files$deleted[gone[!is.na(like)]] <- back$added[like[!is.na(like)]]

  files <- files[files$added + files$deleted > 0L, , drop = FALSE]
  files$revision <- commits$revision[match(files$sha, commits$sha)]
  paths <- unique(files$file)
  files$kind <- file_kind(paths, kinds)[match(files$file, paths)]
  files$files <- rep(1L, nrow(files))
  if (!nrow(files)) {
    return(data.frame(revision = integer(), kind = character(), files = integer(), added = integer(),
                      deleted = integer()))
  }
  stats::aggregate(files[c("files", "added", "deleted")], files[c("kind", "revision")], sum)[
    c("revision", "kind", "files", "added", "deleted")]
}
