# R's own tests in a release: the scripts, their lines, and the calls that check something.

test_that("a line of code is neither blank nor a comment", {
  expect_identical(code_lines("x <- 1\n\n  # a comment\n\t\ny <- 2 # kept\r\n#\r\nz"), 3L)
  expect_identical(code_lines("# only a comment"), 0L)
  expect_identical(code_lines(""), 0L)
  # Latin-1, as old scripts have it.
  expect_identical(code_lines("x <- '\xe9'\n# \xe9\n"), 1L)
})

test_that("a check is a call to stopifnot() or to a function named assert..., wherever it is", {
  expect_identical(count_checks("stopifnot(TRUE, 1 == 1)\nx <- 1\n"), 1L)
  expect_identical(count_checks("tools::assertError(stop('x'))\nassertWarning(f())\nassertCondition(g(), 'message')"), 3L)
  expect_identical(count_checks("f <- function(x, y = stopifnot(x)) { if (x) stopifnot(y) else for (i in x[, 1]) assertErrV(i) }"), 3L)
  expect_identical(count_checks("assertError(stopifnot(FALSE))"), 2L)
})

test_that("the word alone, in a comment, a string or a name, is no check", {
  expect_identical(count_checks("# stopifnot(x)\n'stopifnot(x)'\nassertError <- tools::assertError\nlapply(x, stopifnot)\nx$assertive(1)\n"), 0L)
  # stop() also makes the errors that the tests want to see.
  expect_identical(count_checks("if (x != 1) stop('wrong')\ntry(stop('x'))\nprint(all.equal(x, y))"), 0L)
  expect_identical(count_checks("# nothing here\n"), 0L)
})

test_that("a script that only old versions of R could read is counted", {
  expect_identical(count_checks("grep('\\$', x)\nstopifnot(0 <= x <= 1)"), 1L)
})

test_that("lines a script reads as data are no code", {
  expect_identical(count_checks("inp <- readLines(n = 2)\n\xabLatin-1 chars\xbb: (\n}} {\n\ninp\nstopifnot(is.character(inp))"), 1L)
})

test_that("an expression that a script does not finish is never run, and has no checks", {
  expect_identical(count_checks("stopifnot(TRUE)\nx <- 1\n{ y <- 2\nstopifnot(y == 2)\n"), 1L)
})

test_that("a script that cannot be parsed has no number of checks", {
  expect_identical(count_checks("stopifnot(TRUE)\nx y\n"), NA_integer_)
  expect_identical(count_checks("x <- )\nstopifnot(TRUE)"), NA_integer_)
})

test_that("code that ends too early is reported as such", {
  expect_error(parse_r_code("f <- function() {\n  1\n\n"), "unexpected end of input")
})

counts <- function(place, files, lines, checks, saved_outputs, r_version = "4.6.2") {
  data.frame(r_version = r_version, place = place, files = as.integer(files), lines = as.integer(lines),
             checks = as.integer(checks), saved_outputs = as.integer(saved_outputs))
}

test_that("a release's tests are counted by the folder they are in", {
  tb <- tarball_of("4.6.2", list(
    "tests/reg-tests-1.R" = c("# regressions", "", "stopifnot(TRUE)", "stopifnot(TRUE)"),
    "tests/reg-tests-1.Rout.save" = "> stopifnot(TRUE)", "tests/isas-tests.Rin" = "x <- 1",
    "tests/reg-plot.pdf.save" = "%PDF", "tests/Examples/stats-Ex.Rout.save" = "x", "tests/README" = "x",
    # Small packages that a test installs, programs in C, and their scripts are no tests themselves.
    "tests/Pkgs/pkgA/R/pkgA.R" = "stopifnot(TRUE)", "tests/Embedding/foo.R" = "stopifnot(TRUE)",
    "src/library/stats/tests/nls.R" = "stopifnot(TRUE)", "src/library/stats/tests/nls.Rout.save" = "x",
    "src/library/parallel/tests/snow1.RR" = "x <- 1",
    "src/library/grDevices/tests/ps.R" = "x <- 1", "src/library/grDevices/tests/ref/PS.ps" = "x",
    "src/library/grDevices/tests/ref-macOS/PS.ps" = "x",
    "src/library/tools/tests/a.Rd" = "x", "src/library/base/R/tests.R" = "x"))
  expect_identical(read_release_tests(tb, "4.6.2"), rbind(
    counts("r", 2, 3, 2, 3), counts("grDevices", 1, 1, 0, 2), counts("parallel", 1, 1, 0, 0),
    counts("stats", 1, 1, 1, 1), counts("tools", 0, 0, 0, 0)))
})

test_that("a release without tests says so in one row", {
  expect_identical(read_release_tests(tarball_of("0.49", list("src/library/base/R/abline" = "x")), "0.49"),
                   counts("r", 0, 0, 0, 0, r_version = "0.49"))
})

test_that("one script that cannot be parsed leaves the checks of its folder open, and is named", {
  tb <- tarball_of("4.6.2", list("tests/a.R" = "stopifnot(TRUE)", "tests/b.R" = c("x y", "y"),
                                 "src/library/stats/tests/c.R" = "stopifnot(TRUE)"))
  expect_message(got <- read_release_tests(tb, "4.6.2"), "R 4.6.2: tests/b.R could not be parsed")
  expect_identical(got, rbind(counts("r", 2, 3, NA, 0), counts("stats", 1, 1, 1, 0)))
})

test_that("nothing in a test script is run", {
  ran <- withr::local_tempfile()
  tb <- tarball_of("4.6.2", list("tests/a.R" = sprintf("file.create('%s')", ran)))
  read_release_tests(tb, "4.6.2")
  expect_false(file.exists(ran))
})

test_that("a tarball that cannot be read is an error, not a release without tests", {
  bad <- withr::local_tempfile(lines = "no tarball")
  expect_error(read_release_tests(bad, "4.6.2"), "could not read")
})

TESTS <- list("4.6.1" = list("tests/a.R" = "stopifnot(TRUE)"),
              "4.6.2" = list("tests/a.R" = c("stopifnot(TRUE)", "stopifnot(TRUE)"), "src/library/stats/tests/b.R" = "x"))
stored_tests <- function(out) query(out, "SELECT * FROM rbase_release_tests ORDER BY r_version, place")

test_that("a run stores the tests of each release it reads", {
  out <- withr::local_tempdir()
  io <- fake_io(c("0.49", "4.6.1", "4.6.2"), files = TESTS)
  suppressMessages(run_update(io, out))
  expect_identical(stored_tests(out), rbind(
    counts("r", 0, 0, 0, 0, "0.49"), counts("r", 1, 1, 1, 0, "4.6.1"),
    counts("r", 1, 2, 2, 0), counts("stats", 1, 1, 0, 0)))
  expect_length(io$downloaded(), 3L)
})

test_that("a stored release without counted tests is counted, once, and waits between downloads", {
  out <- withr::local_tempdir()
  suppressMessages(run_update(fake_io(c("0.49", "4.6.1", "4.6.2"), files = TESTS), out))
  want <- stored_tests(out)
  con <- update_db(out)
  DBI::dbExecute(con, "DROP TABLE rbase_release_tests")
  DBI::dbDisconnect(con)

  io <- fake_io(c("0.49", "4.6.1", "4.6.2"), files = TESTS, download_fails = "4.6.1")
  got <- suppressMessages(run_update(io, out))
  expect_true(got$changed)
  expect_identical(got$remaining, 0L)
  expect_match(got$notes, "R 4.6.1: its tests could not be counted, and the next run tries again", all = FALSE)
  expect_identical(stored_tests(out), rows_of(want, want$r_version != "4.6.1"))
  expect_identical(io$rested(), 2L)

  io <- fake_io(c("0.49", "4.6.1", "4.6.2"), files = TESTS)
  expect_true(suppressMessages(run_update(io, out))$changed)
  expect_identical(stored_tests(out), want)
  expect_identical(io$downloaded(), "R-4.6.1.tar.gz")
  expect_identical(io$rested(), 0L)

  io <- fake_io(c("0.49", "4.6.1", "4.6.2"), files = TESTS)
  expect_false(suppressMessages(run_update(io, out))$changed)
  expect_length(io$downloaded(), 0L)
})
