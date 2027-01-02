# The kinds of files, by data/line-kinds.tsv, and the lines each commit changed.

KINDS <- line_kinds(test_path("..", "..", "data", "line-kinds.tsv"))

test_that("each rule has a file that it decides, and says why", {
  expect_named(KINDS, c("kind", "files", "example", "why"))
  expect_setequal(KINDS$kind, c("r", "compiled", "tests", "saved", "help", "bundled", "generated", "translations",
                               "other"))
  expect_true(all(nzchar(KINDS$example) & nzchar(KINDS$why)))
  expect_false(anyDuplicated(KINDS$files) > 0L)
  for (i in seq_len(nrow(KINDS))) {
    matches <- vapply(KINDS$files, grepl, NA, x = KINDS$example[i], perl = TRUE)
    expect_identical(unname(which(matches)[1L]), i, label = paste("the rule for", KINDS$example[i]))
  }
  # The last one takes what is left.
  expect_identical(KINDS$files[nrow(KINDS)], "")
  expect_identical(KINDS$kind[nrow(KINDS)], "other")
})

test_that("the README and the dictionary say what each kind is", {
  readme <- readLines(test_path("..", "..", "README.md"))
  section <- readme[seq(which(readme == "### Lines by commit"), which(readme == "### Tests of a release"))]
  listed <- sub("^\\| `([a-z]+)` \\|.*", "\\1", grep("^\\| `[a-z]+` \\|", section, value = TRUE))
  expect_setequal(listed, KINDS$kind)
  dictionary <- utils::read.csv(test_path("..", "..", "dictionary.csv"))
  text <- dictionary$description[dictionary$table_name == "rbase_commit_lines" & dictionary$column_name == "kind"]
  for (kind in KINDS$kind) expect_match(text, paste0(" ", kind, ": "), fixed = TRUE)
})

test_that("no rule names a person", {
  owners <- utils::read.delim(test_path("..", "..", "data", "accounts.tsv"), quote = "", colClasses = "character")$name
  for (name in owners[nzchar(owners)]) expect_false(any(grepl(name, unlist(KINDS), fixed = TRUE)))
})

test_that("files have the kind of the place they were in, in every period", {
  places <- list(
    r = c("src/library/base/R/lm.R", "src/library/base/R/abline", "src/library/base/R/unix/system.unix.R",
          "src/library/base/funs.R", "src/library/ctest/R/wilcox.test.R", "src/library/graphics/demo/graphics.R",
          "src/library/profile/Common.R", "src/library/profile/Rprofile.unix", "share/R/tests-startup.R",
          "src/gnuwin32/fixed/r/system.gnw.r", "src/library/compiler/noweb/compiler.nw"),
    compiled = c("src/main/eval.c", "src/main/gram.y", "src/nmath/pgamma.c", "src/include/Rinternals.h",
                 "src/include/Rmath.h0.in", "src/library/stats/src/arima.c", "src/library/stats/src/lowesw.f",
                 "src/modules/X11/devX11.c", "src/modules/lapack/Lapack.c", "src/unix/gnome/devGTK.c",
                 "src/gnuwin32/console.c", "src/graphics/graphics.c", "src/appl/optim.c", "src/appl/pretty.c",
                 "src/macintosh/gui/RMenus.c", "src/library/grDevices/src/qdCocoa.m",
                 "src/gnuwin32/fixed/h/config.h", "src/macintosh/config.mac.h", "src/library/stats/src/optimize.c"),
    tests = c("tests/reg-tests-1.R", "src/library/stats/tests/nls.R", "tests/Pkgs/pkgA/R/pkgA.R",
              "tests/Embedding/Rtest.c", "src/library/tools/tests/bibtools.Rd", "tests/isas-tests.Rin"),
    help = c("src/library/base/man/c.Rd", "doc/manual/R-exts.texi", "src/library/grid/vignettes/grid.Rnw",
             "src/library/grid/inst/doc/grid.Snw", "doc/NEWS.Rd", "NEWS", "doc/html/index.html",
             "src/macintosh/html/rmac-FAQ.html", "src/gnuwin32/fixed/html/rwin.html"),
    bundled = c("src/extra/zlib/inflate.c", "src/extra/blas/blas.f", "src/modules/lapack/dlapack.f",
                "src/library/stats/src/portsrc.f", "src/appl/dqrdc.f", "src/gnuwin32/graphapp/gdraw.c",
                "src/library/Recommended/MASS.tgz", "share/licenses/GPL-2", "config.guess",
                "src/include/valgrind.h", "src/include/memcheck.h", "src/include/vg/valgrind.h",
                "src/library/stats/src/zeroin.c", "src/library/grDevices/inst/enc/CP1250.enc"),
    saved = c("tests/reg-tests-2.Rout.save", "tests/Examples/stats-Ex.Rout.save", "tests/reg-plot.pdf.save",
              "tests/ver20-Ex.R.save", "tests/testit.html.save", "src/library/stats/tests/nls.Rout.save",
              "src/library/tools/tests/bibtools.html.save", "src/library/grDevices/tests/ref/PS-encoding.ps",
              "src/library/grDevices/tests/ref-macOS/PDF-encoding.pdf"),
    generated = c("configure", "src/include/config.h.in", "src/main/gram.c", "src/library/tools/src/gramRd.c",
                  "BUGS", "date-stamp", "acinclude.m4", "src/library/compiler/R/cmp.R", "doc/html/faq.html",
                  "doc/html/resources.html", "share/texmf/bibtex/bib/RJournal.bib", "src/library/base/R/windows.sav",
                  "src/modules/X11/rlogo_icon.h", "doc/manual/images/hist.eps"),
    translations = c("src/library/base/po/de.po", "po/R.pot", "src/library/translations/inst/de/LC_MESSAGES/R.mo"),
    other = c("src/main/Makefile.in", "Makefile.in", "src/library/stats/NAMESPACE", "src/scripts/check.in",
              "src/library/datasets/data/iris.R", "configure.ac", "README", "src/library/base/DESCRIPTION.in",
              "src/macintosh/cwpro/R.mcp.hqx", "etc/gnome-interface.glade",
              "src/modules/aqua/Contents/Resources/main.nib/objects.xib", "FAQ", "src/main/rlocale_data.h",
              "src/main/rlocale_tolower.h"))
  for (kind in names(places)) {
    got <- file_kind(places[[kind]], KINDS)
    expect_identical(got, rep(kind, length(got)), label = paste(places[[kind]][got != kind], collapse = ", "))
  }
})

# git's output with the NULs as read_git() leaves them.
changes <- function(sha, ...) paste0("\x1e", sha, "\x1d", if (...length()) "\n", paste0(..., collapse = ""))

test_that("the changes are read with both names of a moved file, and no lines for a binary one", {
  accented <- "\u00e9.R"
  text <- paste0(
    changes("aaa", ":100644 100644 1 2 M\x1dR/a b.R\x1d", ":100644 100644 1 2 R090\x1dold.R\x1dnew.R\x1d",
            ":000000 100644 0 2 A\x1dlogo.png\x1d", ":100644 000000 1 0 D\x1dgone.c\x1d",
            "3\t1\tR/a b.R\x1d", "2\t4\t\x1dold.R\x1dnew.R\x1d", "-\t-\tlogo.png\x1d", "0\t7\tgone.c\x1d"),
    changes("bbb"),
    changes("ccc", ":100644 100644 1 1 C100\x1da.R\x1d", accented, "\x1d", ":100755 100644 1 1 M\x1dmode.sh\x1d",
            "0\t0\t\x1da.R\x1d", accented, "\x1d"))
  expect_identical(parse_line_changes(text), data.frame(
    sha = c("aaa", "aaa", "aaa", "aaa", "ccc", "ccc"), status = c("M", "R", "A", "D", "C", "M"),
    old = c(NA, "old.R", NA, NA, "a.R", NA),
    file = c("R/a b.R", "new.R", "logo.png", "gone.c", accented, "mode.sh"),
    added = c(3L, 2L, 0L, 0L, 0L, 0L), deleted = c(1L, 4L, 0L, 7L, 0L, 0L)))
  expect_identical(nrow(parse_line_changes("")), 0L)
})

test_that("git output that is not as expected stops the count", {
  expect_error(parse_line_changes(changes("aaa", "3\t1\ta.R\x1d")), "no change for")
})

# A history made for the count: each commit is a function that changes files in `dir`. The commits
# have the revisions 1, 2 and so on.
make_history <- function(dir, commits) {
  git <- function(...) git_lines(shQuote(c("-C", dir, "-c", "user.name=svn", "-c", "user.email=svn@example.org", ...)))
  git("init", "--quiet", "--initial-branch=trunk")
  for (i in seq_along(commits)) {
    withr::with_dir(dir, commits[[i]]())
    git("add", "-A")
    git("commit", "--quiet", "--allow-empty", "-m",
        sprintf("Change\n\ngit-svn-id: https://svn.r-project.org/R/trunk@%d 00db46b3", i))
  }
  paste0("file://", normalizePath(dir))
}
put <- function(file, lines) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  writeLines(lines, file)
}
code <- function(n, from = 1) sprintf("line_%d <- %d", from - 1 + seq_len(n), from - 1 + seq_len(n))
lines_of <- function(...) {
  url <- make_history(withr::local_tempdir(pattern = "history-"), list(...))
  got <- read_commits(url, kinds = KINDS)$lines
  got <- got[order(got$revision, got$kind), ]
  rownames(got) <- NULL
  got
}
rows <- function(revision = integer(), kind = character(), files = integer(), added = integer(), deleted = integer()) {
  data.frame(revision = as.integer(revision), kind = kind, files = as.integer(files),
             added = as.integer(added), deleted = as.integer(deleted))
}

test_that("a commit has a row for each kind in which lines changed, and only those", {
  got <- lines_of(
    function() { put("src/library/stats/R/a.R", code(5)); put("src/library/stats/R/b.R", code(3, 50)); put("src/main/x.c", "int x;") },
    function() { put("src/library/stats/R/a.R", c(code(4), "new", "new2")); writeBin(as.raw(c(1, 0, 2)), "src/library/stats/R/sysdata.rda") },
    function() NULL,
    function() writeBin(as.raw(c(1, 0, 3)), "src/library/stats/R/sysdata.rda"))
  expect_identical(got, rows(c(1, 1, 2), c("compiled", "r", "r"), c(1, 2, 1), c(1, 8, 2), c(0, 0, 1)))
})

test_that("new white space is no change", {
  got <- lines_of(
    function() put("src/main/x.c", c("int f() {", "return 1;", "}")),
    function() put("src/main/x.c", c("int f() {", "    return 1;\r", "}")),
    function() put("src/main/x.c", c("int f() {", "    return 2;", "}")))
  expect_identical(got, rows(c(1, 3), "compiled", 1, c(3, 1), c(0, 1)))
})

test_that("a file that moves counts only the lines that differ", {
  got <- lines_of(
    function() put("src/library/base/R/a.R", code(20)),
    function() { put("src/library/stats/R/a.R", c(code(19), "changed")); unlink("src/library/base/R/a.R") },
    function() { put("src/library/utils/R/a.R", c(code(19), "changed")); unlink("src/library/stats/R/a.R") })
  expect_identical(got, rows(c(1, 2), "r", 1, c(20, 1), c(0, 1)))
})

test_that("a move in two commits counts neither the copy nor the end of the old file", {
  got <- lines_of(
    function() put("src/library/base/R/a.R", code(20)),
    function() put("src/library/stats/R/a.R", c(code(20), "one more")),
    function() unlink("src/library/base/R/a.R"))
  expect_identical(got, rows(c(1, 2), "r", 1, c(20, 1), 0))
})

test_that("what a copy lacks of its source is not deleted", {
  got <- lines_of(
    function() put("src/library/base/R/a.R", code(20)),
    function() put("src/library/stats/R/a.R", c(code(15), "new", "new2")))
  expect_identical(got, rows(1:2, "r", 1, c(20, 2), 0))
})

test_that("lines that go to a new file count as deleted, and as added when it has less than half of the old one", {
  split_at <- function(n) {
    lines_of(
      function() put("src/library/base/R/a.R", code(100)),
      function() { put("src/library/base/R/a.R", code(100 - n, n + 1)); put("src/library/base/R/b.R", code(n)) })
  }
  expect_identical(split_at(40), rows(1:2, "r", 1:2, c(100, 40), c(0, 40)))
  expect_identical(split_at(60), rows(1:2, "r", 1, c(100, 0), c(0, 60)))
})

test_that("a merge has the lines it brings to the trunk, and the commits of its branch have none", {
  git <- function(...) git_lines(shQuote(c("-c", "user.name=svn", "-c", "user.email=svn@example.org", ...)))
  got <- lines_of(
    function() put("src/library/base/R/a.R", code(20)),
    function() {
      git("checkout", "--quiet", "-b", "feature")
      put("src/library/base/R/a.R", c(code(19), "changed"))
      put("src/library/base/man/a.Rd", c("one", "two", "three"))
      git("add", "-A")
      git("commit", "--quiet", "-m", "Work\n\ngit-svn-id: https://svn.r-project.org/R/branches/feature@90 00db46b3")
      git("checkout", "--quiet", "trunk")
      put("src/main/x.c", c("int x;", "int y;"))
    },
    # make_history() commits the merge.
    function() git("merge", "--quiet", "--no-ff", "--no-commit", "feature"))
  expect_identical(got, rows(c(1, 2, 3, 3), c("r", "compiled", "help", "r"), 1, c(20, 2, 3, 1), c(0, 0, 0, 1)))
})

test_that("a removed file counts only the lines that are in no file that stays", {
  got <- lines_of(
    function() { put("src/main/a.c", code(20)); put("src/main/own.c", code(5, 100)) },
    function() put("src/main/b.c", code(20)),
    function() { put("src/main/a.c", c(code(20), "only here")) },
    function() { unlink("src/main/a.c"); unlink("src/main/own.c") })
  expect_identical(got, rows(c(1, 3, 4), "compiled", c(2, 1, 2), c(25, 1, 0), c(0, 0, 6)))
})

test_that("a file is of the kind it has after the commit", {
  got <- lines_of(
    function() put("src/library/base/R/a.R", code(20)),
    function() { put("tests/a.R", c(code(20), "more")); unlink("src/library/base/R/a.R") })
  expect_identical(got, rows(1:2, c("r", "tests"), 1, c(20, 1), 0))
})

test_that("with since_date only the commits it keeps have lines", {
  dir <- withr::local_tempdir(pattern = "history-")
  withr::local_envvar(GIT_AUTHOR_DATE = "2020-01-01T12:00:00Z", GIT_COMMITTER_DATE = "2020-01-01T12:00:00Z")
  first <- make_history(dir, list(function() put("src/main/x.c", code(4)), function() put("src/main/y.c", code(3, 50))))
  git <- function(...) git_lines(shQuote(c("-C", dir, "-c", "user.name=svn", "-c", "user.email=svn@example.org", ...)))
  put(file.path(dir, "src/main/z.c"), code(2, 90))
  git("add", "-A")
  withr::with_envvar(c(GIT_AUTHOR_DATE = "2020-06-01T12:00:00Z", GIT_COMMITTER_DATE = "2020-06-01T12:00:00Z"),
                     git("commit", "--quiet", "-m", "New\n\ngit-svn-id: https://svn.r-project.org/R/trunk@3 00db46b3"))
  withr::with_envvar(c(GIT_AUTHOR_DATE = "2020-07-01T12:00:00Z", GIT_COMMITTER_DATE = "2020-07-01T12:00:00Z"), {
    put(file.path(dir, "src/main/z.c"), c(code(2, 90), "int z;"))
    git("commit", "--quiet", "-am", "Newer\n\ngit-svn-id: https://svn.r-project.org/R/trunk@4 00db46b3")
  })
  # The oldest commit of a shallow clone holds the whole tree, so it does not count.
  expect_identical(read_commits(first, "2020-05-01", KINDS)$lines, rows(4, "compiled", 1, 1, 0))
  expect_identical(read_commits(first, "2020-06-15", KINDS)$lines, rows())
})

test_that("the rules have an id that changes with them", {
  id <- line_rules(KINDS)
  expect_match(id, "^[0-9a-f]{32}$")
  expect_identical(line_rules(KINDS), id)
  other <- KINDS
  other$why[1] <- "For another reason."
  expect_identical(line_rules(other), id)
  other$kind[1] <- "help"
  expect_false(line_rules(other) == id)
})
