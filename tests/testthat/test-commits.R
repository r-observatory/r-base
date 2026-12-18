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

test_that("every account in the table says which of R's files confirms its name", {
  a <- utils::read.delim("../../data/accounts.tsv", stringsAsFactors = FALSE)
  expect_identical(names(a), c("account", "name", "evidence"))
  expect_true(all(nzchar(a$evidence)))
  expect_false(anyDuplicated(a$account) > 0)
})
