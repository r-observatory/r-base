# R's commit history, read from the GitHub mirror of its Subversion trunk, which
# base packages each commit touched, and how many lines it changed.

LOG_FORMAT <- "--format=%x1e%H%x1f%an%x1f%aI%x1f%s%x1f%b"

# `lines` is `git log` output in LOG_FORMAT with --name-only. A record's body
# ends at its git-svn-id line, which git-svn writes last; only the lines after
# it are file names. A record with no such line has no revision and is dropped
# (their number is the "dropped" attribute of the result).
parse_git_log <- function(lines, skip = character()) {
  records <- strsplit(paste(lines, collapse = "\n"), "\x1e", fixed = TRUE)[[1]]
  records <- records[nzchar(records)]
  commits <- list()
  touched <- list()
  dropped <- 0L
  for (record in records) {
    fields <- strsplit(record, "\x1f", fixed = TRUE)[[1]]
    if (fields[1] %in% skip) next
    # A message that is only the git-svn-id line makes git call it the subject.
    rest <- if (length(fields) >= 4) paste(fields[-(1:3)], collapse = "\x1f") else ""
    rest <- strsplit(gsub("\x1f", "\n", rest, fixed = TRUE), "\n", fixed = TRUE)[[1]]
    id <- grep("^git-svn-id: .*/trunk@[0-9]+ ", rest)
    if (length(fields) < 4 || length(id) == 0) {
      dropped <- dropped + 1L
      next
    }
    id <- id[length(id)]
    revision <- as.integer(sub("^git-svn-id: .*/trunk@([0-9]+) .*$", "\\1", rest[id]))
    files <- rest[-seq_len(id)]
    files <- files[nzchar(files)]
    m <- regmatches(files, regexec("^src/library/([^/]+)/", files))
    packages <- unique(vapply(m, function(x) if (length(x)) x[2] else NA_character_, ""))
    packages <- packages[packages %in% BASE_PACKAGES]
    commits[[length(commits) + 1L]] <- data.frame(
      revision = revision, sha = fields[1], committed_at = fields[3],
      account = fields[2], subject = if (grepl("^git-svn-id: ", fields[4])) "" else fields[4], stringsAsFactors = FALSE)
    if (length(packages)) {
      touched[[length(touched) + 1L]] <- data.frame(
        revision = rep(revision, length(packages)), package = packages,
        stringsAsFactors = FALSE)
    }
  }
  empty_commits <- data.frame(revision = integer(), sha = character(), committed_at = character(),
                              account = character(), subject = character(), stringsAsFactors = FALSE)
  empty_touched <- data.frame(revision = integer(), package = character(), stringsAsFactors = FALSE)
  out <- list(commits = if (length(commits)) do.call(rbind, commits) else empty_commits,
              touched = if (length(touched)) do.call(rbind, touched) else empty_touched)
  attr(out, "dropped") <- dropped
  out
}

# Run git and return its output lines. system2() only sets a "status" attribute
# when git fails, so an unattended caller would read nothing and call it "no new commits".
git_lines <- function(args) {
  lines <- suppressWarnings(system2("git", args, stdout = TRUE))
  status <- attr(lines, "status")
  if (!is.null(status) && status != 0) {
    stop("git ", paste(args[seq_len(min(length(args), 4))], collapse = " "), " failed (status ", status, ")")
  }
  lines
}

# Clone the mirror, read its log, count the lines (commit_lines.R), and delete the clone.
# All of the history is about 400 MB, and the last week, which the daily run reads, 25 MB.
#
# The log is trunk as svn has it: --first-parent leaves out the commits made on
# branches, and --diff-merges=first-parent shows a merge as its changes to trunk,
# which is what git-svn's merge commit of an svn merge to trunk is. --no-renames
# lists both the old and the new path of a moved file. The lines have a log of their own,
# because what git lists as changed there depends on how it is told to compare the files.
#
# With since_date the clone is shallow, and its oldest commits are grafted roots
# whose whole tree git lists as added. Those are skipped, as is any commit
# authored before since_date.
read_commits <- function(repo_url = "https://github.com/wch/r-source", since_date = NULL, kinds = line_kinds()) {
  dir <- tempfile("r-source-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  args <- c("clone", "--quiet", "--single-branch", "--branch", "trunk",
            if (!is.null(since_date)) paste0("--shallow-since=", since_date), repo_url, dir)
  status <- system2("git", args)
  if (status != 0) stop("git clone of ", repo_url, " failed (status ", status, ")")
  shallow_file <- file.path(dir, ".git", "shallow")
  roots <- if (file.exists(shallow_file)) readLines(shallow_file) else character()
  lines <- git_lines(c("-C", dir, "log", "trunk", "--first-parent", "--diff-merges=first-parent",
                       "--no-renames", LOG_FORMAT, "--name-only"))
  out <- parse_git_log(enc2utf8(lines), skip = roots)
  if (!is.null(since_date)) {
    keep <- as.Date(substr(out$commits$committed_at, 1, 10)) >= as.Date(since_date)
    out$commits <- out$commits[keep, , drop = FALSE]
    out$touched <- out$touched[out$touched$revision %in% out$commits$revision, , drop = FALSE]
    rownames(out$commits) <- NULL
    rownames(out$touched) <- NULL
  }
  out$lines <- count_commit_lines(dir, out$commits, kinds)
  out
}

# The accounts that commit, each with its owner's name, NA when it is not known or when the
# account is `shared`: a technical one, or one of several people.
account_names <- function(path = "data/accounts.tsv") {
  a <- utils::read.delim(path, quote = "", comment.char = "", na.strings = "", stringsAsFactors = FALSE)
  a[, c("account", "name", "shared")]
}
