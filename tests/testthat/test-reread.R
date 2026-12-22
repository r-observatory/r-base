# Releases the analyser failed on, and reading a release again.

failures_of <- function(release) {
  f <- read_manifest_of(release)$analyser_failures
  stats::setNames(vapply(f, `[[`, "", "outcome"), vapply(f, `[[`, "", "r_version"))
}

test_that("the manifest lists the releases the analyser failed on, whole or in part", {
  release <- withr::local_tempdir()
  io <- fake_io(releases = c("0.20", "4.5.0", "4.6.0", "4.6.2"), analyzer_fails = "4.6.2",
                partly_fails = list("4.5.0" = "stats"))
  run_day(io, release)
  want <- c("4.5.0" = "stats: cannot read this package",
            "4.6.2" = "analyser failed: cannot read this release")
  expect_identical(failures_of(release), want)          # 0.20 is "not analysed", which is no failure
  expect_true(read_manifest_of(release)$complete)
  expect_false(run_day(io, release)$changed)            # and is not tried again
  expect_identical(failures_of(release), want)
  expect_length(io$downloaded(), 4L)
})

test_that("with no failure the manifest lists none", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.2"), release)
  expect_match(paste(readLines(file.path(release, "manifest.json")), collapse = ""),
               '"analyser_failures": []', fixed = TRUE)
})

test_that("a release named to be read again is, in that run, whatever the budget", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.2", analyzer_fails = "4.6.2"), release)
  releases <- c("4.4.0", "4.5.0", "4.6.2")
  io <- fake_io(releases = releases)
  got <- run_day(io, release, budget_releases = 1L, reread = "4.6.2")
  expect_identical(got, list(changed = TRUE, remaining = 2L))
  expect_identical(io$downloaded(), "R-4.6.2.tar.gz")
  expect_length(failures_of(release), 0L)
  expect_identical(run_day(io, release, budget_releases = 2L, reread = c("4.6.2", "4.6.2"))$remaining, 1L)
  expect_identical(io$downloaded()[-1], c("R-4.4.0.tar.gz", "R-4.6.2.tar.gz"))
})

test_that("a name that is not a listed release stops the run before anything is written", {
  release <- withr::local_tempdir()
  io <- fake_io(releases = c("4.5.0", "4.6.2"))
  run_day(io, release)
  for (bad in c("9.9.9", "4.6", "4.6.2;id", "$(id)", "4.6.2 4.5.0", "")) {
    out <- withr::local_tempdir()
    file.copy(list.files(release, full.names = TRUE), out)
    expect_error(run_update(io, out, reread = c("4.6.2", bad)), "not in the list of releases", label = bad)
    expect_identical(query(out, "SELECT COUNT(*) n FROM rbase_read_state")$n, 2L)
  }
  expect_length(io$downloaded(), 2L)
})

test_that("the input is split at commas and spaces", {
  expect_identical(split_versions("4.6.2, 4.5.0  1.0.0,,2.0.0\n"), c("4.6.2", "4.5.0", "1.0.0", "2.0.0"))
  expect_identical(split_versions(""), character())
  expect_identical(split_versions("  , "), character())
})

test_that("a release to read again whose download fails is read by the next run, unasked", {
  release <- withr::local_tempdir()
  releases <- c("4.5.0", "4.6.0", "4.6.2")
  exports <- list("4.5.0" = "a", "4.6.0" = "b", "4.6.2" = "c")
  world <- function(..., env = parent.frame()) {
    fake_io(releases = releases, packages = "stats", exports = exports, ..., env = env)
  }
  run_day(world(), release)
  before <- all_tables(release)
  got <- run_day(world(download_fails = "4.6.0"), release, reread = "4.6.0")
  expect_identical(got, list(changed = TRUE, remaining = 1L))
  expect_false(read_manifest_of(release)$complete)
  # What was stored stays until it is read, and is still compared.
  expect_identical(all_tables(release)[["rbase_api_history"]], before[["rbase_api_history"]])
  io <- world()
  expect_identical(run_day(io, release)$remaining, 0L)
  expect_identical(io$downloaded(), "R-4.6.0.tar.gz")
  expect_identical(all_tables(release), before)
})

test_that("the job summary says what is left to read and what the analyser failed on", {
  summary_of <- function(...) {
    release <- withr::local_tempdir()
    res <- run_day(fake_io(releases = c("4.5.0", "4.6.2"), ...), release)
    path <- withr::local_tempfile()
    write_summary(path, release, res$remaining)
    readLines(path)
  }
  text <- summary_of(partly_fails = list("4.5.0" = "stats"), download_fails = "4.6.2")
  expect_identical(text[1], "Releases left to read: 1")
  expect_true("R 4.5.0: stats: cannot read this package" %in% text)
  expect_true(any(grepl("`reread`", text, fixed = TRUE)))
  expect_identical(summary_of(), "Releases left to read: 0")
})

test_that("an outcome stays on one line, inside the summary's code block", {
  out <- withr::local_tempdir()
  jsonlite::write_json(list(analyser_failures = data.frame(r_version = "4.5.0", outcome = "a\nb ``` c")),
                       file.path(out, "manifest.json"), auto_unbox = TRUE)
  path <- withr::local_tempfile()
  write_summary(path, out, 0L)
  expect_true("R 4.5.0: a b ''' c" %in% readLines(path))
  expect_no_error(write_summary("", out, 0L))
})
