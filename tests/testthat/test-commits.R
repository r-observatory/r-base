log <- c("\x1eaaa\x1fhornik\x1f2026-12-17T14:58:57+00:00\x1fUpdated.\x1fgit-svn-id: https://svn.r-project.org/R/trunk@91108 00db46b3",
         "", "src/library/stats/R/lm.R", "src/library/tools/R/check.R", "doc/NEWS.Rd",
         "\x1ebbb\x1fripley\x1f2026-12-16T10:00:00+00:00\x1fFix in src/main\x1fgit-svn-id: https://svn.r-project.org/R/trunk@91100 00db46b3",
         "", "src/main/eval.c")

test_that("a commit counts for each package whose folder it touched", {
  got <- parse_git_log(log)
  expect_identical(got$commits$revision, c(91108L, 91100L))
  expect_identical(got$commits$account, c("hornik", "ripley"))
  expect_identical(got$touched, data.frame(revision = c(91108L, 91108L), package = c("stats", "tools"),
                                           stringsAsFactors = FALSE))
})

test_that("a commit to the interpreter alone counts for no package", {
  expect_false(91100L %in% parse_git_log(log)$touched$revision)
})

test_that("a path named in the message body does not count as touched", {
  multi <- c("\x1eccc\x1fmaechler\x1f2026-12-15T09:00:00+00:00\x1fMove helper\x1fFirst paragraph,",
             "moved src/library/utils/R/x.R into stats.",
             "",
             "See also src/library/utils/man/y.Rd.",
             "",
             "git-svn-id: https://svn.r-project.org/R/trunk@91090 00db46b3",
             "",
             "src/library/stats/R/x.R")
  got <- parse_git_log(multi)
  expect_identical(got$commits$revision, 91090L)
  expect_identical(got$touched$package, "stats")
})

test_that("a record without a git-svn-id line is dropped and counted", {
  got <- parse_git_log(c(log, "\x1eddd\x1fnobody\x1f2026-12-14T09:00:00+00:00\x1fNo revision\x1fjust text",
                         "", "src/library/stats/R/x.R"))
  expect_identical(got$commits$revision, c(91108L, 91100L))
  expect_identical(attr(got, "dropped"), 1L)
})

test_that("a commit whose whole message is the git-svn-id line still has its revision", {
  bare <- c("\x1eeee\x1fleisch\x1f2013-10-04T09:06:35Z\x1fgit-svn-id: https://svn.r-project.org/R/trunk@64022 00db46b3\x1f",
            "", "src/library/stats/R/x.R")
  got <- parse_git_log(bare)
  expect_identical(got$commits$revision, 64022L)
  expect_identical(attr(got, "dropped"), 0L)
  expect_identical(got$touched$package, "stats")
})

test_that("a commit on a branch, merged into trunk, is dropped and counted", {
  branch <- c("\x1efff\x1fluke\x1f2023-10-30T09:00:00Z\x1fMerge\x1fgit-svn-id: https://svn.r-project.org/R/branches/R-x@85438 00db46b3",
              "", "src/main/eval.c")
  expect_identical(attr(parse_git_log(branch), "dropped"), 1L)
})

test_that("every account in the table says what in R's sources confirms its name", {
  path <- "../../data/accounts.tsv"
  a <- utils::read.delim(path, quote = "", colClasses = "character")
  expect_identical(names(a), c("account", "name", "shared", "evidence"))
  expect_true(all(nzchar(a$evidence)))
  expect_false(any(grepl("@", a$evidence, fixed = TRUE)))
  expect_false(anyDuplicated(a$account) > 0)
  expect_true(all(a$shared %in% c("0", "1")))

  got <- account_names(path)
  expect_identical(names(got), c("account", "name", "shared"))
  # A shared account is nobody's, and one whose owner is not known has no name.
  expect_true(all(is.na(got$name[got$shared == 1L])))
  expect_identical(got$account[is.na(got$name) & got$shared == 0L], "mike")
})

# A small svn-style history as git-svn leaves it, served over file:// (a plain path
# would make git ignore --shallow-since).
make_mirror <- function(dir, rebased = FALSE) {
  git <- function(..., date = NULL) {
    env <- if (!is.null(date)) c(paste0("GIT_AUTHOR_DATE=", date[1]), paste0("GIT_COMMITTER_DATE=", rev(date)[1]))
    out <- system2("git", shQuote(c("-C", dir, "-c", "user.name=svn", "-c", "user.email=svn@example.org", ...)),
                   stdout = TRUE, stderr = TRUE, env = env)
    if (!is.null(attr(out, "status"))) stop("git failed: ", paste(out, collapse = "\n"))
    invisible(out)
  }
  put <- function(path, text = "x") {
    full <- file.path(dir, path)
    dir.create(dirname(full), recursive = TRUE, showWarnings = FALSE)
    writeLines(text, full)
  }
  msg <- function(subject, branch, n) {
    paste0(subject, "\n\ngit-svn-id: https://svn.r-project.org/R/", branch, "@", n, " 00db46b3")
  }
  dir.create(dir, showWarnings = FALSE)
  git("init", "--quiet", "--initial-branch=trunk")
  git("config", "uploadpack.allowFilter", "true")
  put("src/library/stats/R/a.R")
  git("add", "-A"); git("commit", "--quiet", "-m", msg("Add a", "trunk", 1), date = "2020-01-01T12:00:00Z")
  dir.create(file.path(dir, "src/library/utils/R"), recursive = TRUE)
  git("mv", "src/library/stats/R/a.R", "src/library/utils/R/a.R")
  git("add", "-A"); git("commit", "--quiet", "-m", msg("Move a", "trunk", 2), date = "2020-06-01T12:00:00Z")
  git("checkout", "--quiet", "-b", "feature")
  put("src/library/tools/R/t.R")
  git("add", "-A"); git("commit", "--quiet", "-m", msg("Feature work", "branches/feat", 3), date = "2020-07-01T12:00:00Z")
  git("checkout", "--quiet", "trunk")
  put("src/main/x.c")
  git("add", "-A"); git("commit", "--quiet", "-m", msg("Interpreter", "trunk", 4), date = "2020-08-01T12:00:00Z")
  git("merge", "--quiet", "--no-ff", "feature", "-m", msg("Merge feature", "trunk", 5), date = "2020-09-01T12:00:00Z")
  put("src/library/grid/R/g.R")
  git("add", "-A"); git("commit", "--quiet", "-m", msg("Grid", "trunk", 6), date = "2020-10-01T12:00:00Z")
  put("src/library/stats/R/b.R")
  git("add", "-A"); git("commit", "--quiet", "-m", msg("Stats", "trunk", 7), date = "2020-11-01T12:00:00Z")
  if (rebased) {
    put("src/library/stats/R/c.R")
    git("add", "-A"); git("commit", "--quiet", "-m", msg("Rebased", "trunk", 8),
                          date = c("2020-01-02T12:00:00Z", "2020-12-01T12:00:00Z"))
  }
  paste0("file://", normalizePath(dir))
}

read_mirror <- function(...) read_commits(..., kinds = line_kinds(test_path("..", "..", "data", "line-kinds.tsv")))
touched_by <- function(got) split(got$touched$package, got$touched$revision)

test_that("read_commits reads trunk as svn has it: merges, renames, branch commits", {
  url <- make_mirror(withr::local_tempdir(pattern = "mirror-"))
  got <- read_mirror(url)
  expect_identical(got$commits$revision, c(7L, 6L, 5L, 4L, 2L, 1L))
  expect_identical(attr(got, "dropped"), 0L)
  by <- touched_by(got)
  expect_identical(by[["5"]], "tools")
  expect_setequal(by[["2"]], c("stats", "utils"))
})

test_that("read_commits with since_date leaves out the shallow boundary commit", {
  url <- make_mirror(withr::local_tempdir(pattern = "mirror-"))
  got <- read_mirror(url, since_date = "2020-08-15")
  expect_identical(got$commits$revision, c(7L, 6L))
  expect_identical(touched_by(got), list("6" = "grid", "7" = "stats"))
})

test_that("the only commit in the clone is the boundary, so nothing counts", {
  url <- make_mirror(withr::local_tempdir(pattern = "mirror-"))
  got <- read_mirror(url, since_date = "2020-10-15")
  expect_identical(got$commits$revision, integer())
})

test_that("a commit the clone includes but dated before since_date does not count", {
  url <- make_mirror(withr::local_tempdir(pattern = "mirror-"), rebased = TRUE)
  got <- read_mirror(url, since_date = "2020-10-15")
  expect_false(8L %in% got$commits$revision)
  expect_identical(got$commits$revision, integer())
})

test_that("a git log that fails stops", {
  expect_error(git_lines(c("-C", withr::local_tempdir(), "log", "trunk")), "failed")
})
