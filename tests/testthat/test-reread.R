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
  expect_identical(got[1:2], list(changed = TRUE, remaining = 2L))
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

# A re-read succeeds, or the run publishes nothing. Four releases are published and read
# well; `again()` is a run that finds them there.
HISTORY <- c("4.5.0", "4.6.0", "4.6.1", "4.6.2")
again <- function(..., env = parent.frame()) fake_io(releases = HISTORY, ..., env = env)
local_history <- function(io = again(env = env), env = parent.frame()) {
  gh <- local_fake_gh(released = FALSE, env = env)
  expect_identical(run_steps(io)$status, RAN)
  gh
}

# The run `expr` stopped at the build step, and the release is as it was.
expect_nothing_published <- function(gh, expr) {
  before <- published_files(gh)
  n <- length(writes(gh$calls()))
  run <- expr
  expect_identical(run$status, STOPPED)
  expect_length(writes(gh$calls()), n)
  expect_identical(published_files(gh), before)
  # Nor by hand: the published manifest, which may say `changed`, is not left in `out`
  # beside a database that did not get finished.
  expect_false(file.exists(file.path(run$out, "manifest.json")))
  expect_identical(with_log(publish_release(run$out, PUB_REPO, pause = no_pause))$value, 1L)
  expect_length(writes(gh$calls()), n)
  run
}
named_in <- function(text) unlist(regmatches(text, gregexpr("(?m)^R [0-9.]+", text, perl = TRUE)))

test_that("the newest release asked for with an analyser that fails on everything costs nothing", {
  gh <- local_history()
  before <- published_tables(gh)
  io <- again(analyzer_fails = HISTORY)
  run <- expect_nothing_published(gh, run_steps(io, reread = "4.6.2"))
  expect_identical(io$downloaded(), "R-4.6.2.tar.gz")      # no release before it is tried
  expect_identical(named_in(run$summary), "R 4.6.2")
  expect_match(run$summary, "R 4.6.2: analyser failed: cannot read this release", fixed = TRUE)
  # Not even this run's own copy has lost a row, but for the mark that it was read.
  kept <- setdiff(names(before), "rbase_read_state")
  expect_identical(all_tables(run$out)[kept], before[kept])

  # The next ordinary run is a quiet one.
  io <- again()
  id <- gh$id(PUB_DB)
  expect_identical(run_steps(io)$status, RAN)
  expect_length(io$downloaded(), 0L)
  expect_identical(gh$id(PUB_DB), id)
  manifest <- jsonlite::fromJSON(gh$text(PUB_MAN))
  expect_false(manifest$changed)
  expect_true(manifest$complete)
  expect_length(manifest$analyser_failures, 0L)
  expect_identical(published_tables(gh), before)
})

test_that("a run with one good re-read and one bad one goes on to the end and publishes neither", {
  gh <- local_history()
  io <- again(analyzer_fails = "4.5.0")
  run <- expect_nothing_published(gh, run_steps(io, reread = c("4.5.0", "4.6.1")))
  expect_identical(io$downloaded(), c("R-4.5.0.tar.gz", "R-4.6.1.tar.gz"))
  expect_identical(named_in(run$summary), "R 4.5.0")
  # Without the bad one the same list goes through.
  expect_identical(run_steps(again(analyzer_fails = "4.5.0"), reread = "4.6.1")$status, RAN)
})

test_that("a re-read that fails on some packages has failed", {
  gh <- local_history()
  before <- published_tables(gh)
  run <- expect_nothing_published(gh, run_steps(again(partly_fails = list("4.6.0" = "stats")), reread = "4.6.0"))
  expect_match(run$summary, "R 4.6.0: stats: cannot read this package", fixed = TRUE)
  expect_identical(all_tables(run$out)[["rbase_code_summary"]], before[["rbase_code_summary"]])
})

test_that("a release asked for that cannot be downloaded, or comes damaged, stops the run", {
  gh <- local_history()
  io <- again(download_fails = "4.6.0", damaged = "4.6.1")
  run <- expect_nothing_published(gh, run_steps(io, reread = c("4.6.0", "4.6.1", "4.6.2")))
  expect_identical(io$downloaded(), sprintf("R-%s.tar.gz", c(rep("4.6.0", 3L), "4.6.1", "4.6.2")))
  expect_identical(named_in(run$summary), c("R 4.6.0", "R 4.6.1"))
  expect_match(run$summary, "R 4.6.0: could not be downloaded or read: the download failed", fixed = TRUE)
  # A download that works at the third try is no failure.
  expect_identical(run_steps(again(flaky = c("4.6.0" = 2L)), reread = "4.6.0")$status, RAN)
})

test_that("a release that failed before and has no code is recorded again when it fails again", {
  gh <- local_history(again(analyzer_fails = "4.6.1"))
  before <- published_tables(gh)
  io <- again(analyzer_fails = "4.6.1")
  expect_identical(run_steps(io, reread = "4.6.1")$status, RAN)
  expect_identical(io$downloaded(), "R-4.6.1.tar.gz")
  expect_identical(jsonlite::fromJSON(gh$text(PUB_MAN))$analyser_failures$r_version, "4.6.1")
  expect_identical(published_tables(gh), before)
  io <- again()
  expect_identical(run_steps(io)$status, RAN)
  expect_length(io$downloaded(), 0L)
  # When it is the download that fails, it was still asked for.
  expect_nothing_published(gh, run_steps(again(download_fails = "4.6.1"), reread = "4.6.1"))
})

test_that("an unread release that has code is kept when the analyser fails on it, though nobody asked", {
  gh <- local_history()
  con <- DBI::dbConnect(RSQLite::SQLite(), gh$path(PUB_DB))
  DBI::dbExecute(con, "DELETE FROM rbase_read_state WHERE r_version = '4.6.2'")
  DBI::dbDisconnect(con)
  before <- published_tables(gh)
  io <- again(analyzer_fails = HISTORY)
  run <- expect_nothing_published(gh, run_steps(io))
  expect_identical(io$downloaded(), "R-4.6.2.tar.gz")
  expect_identical(named_in(run$summary), "R 4.6.2")
  # One that cannot be downloaded is an unread release like any other.
  expect_identical(run_steps(again(download_fails = "4.6.2"))$status, RAN)
  expect_false(jsonlite::fromJSON(gh$text(PUB_MAN))$complete)
  expect_identical(published_tables(gh)[["rbase_code_summary"]], before[["rbase_code_summary"]])
  expect_identical(run_steps(again())$status, RAN)
  expect_true(jsonlite::fromJSON(gh$text(PUB_MAN))$complete)
})

test_that("a re-read that works and has lost a package reads the release before it again", {
  gone <- list("4.6.2" = "stats")
  gh <- local_history()
  io <- again(without = gone)
  expect_identical(run_steps(io, reread = "4.6.2")$status, RAN)
  expect_identical(io$downloaded(), c("R-4.6.2.tar.gz", "R-4.6.1.tar.gz"))
  got <- published_tables(gh)
  want <- published_tables(local_history(again(without = gone)))
  for (t in names(want)) expect_identical(got[[t]], want[[t]], label = t)
})

test_that("a release read again after another one stops the run when it fails, and says why it was read", {
  gone <- list("4.6.2" = "stats")
  for (io in list(again(without = gone, analyzer_fails = HISTORY[-4L]),
                  again(without = gone, download_fails = HISTORY[-4L]))) {
    gh <- local_history()
    run <- expect_nothing_published(gh, run_steps(io, reread = "4.6.2"))
    expect_identical(unique(io$downloaded()), c("R-4.6.2.tar.gz", "R-4.6.1.tar.gz"))
    expect_identical(named_in(run$summary), "R 4.6.1")
    expect_match(run$summary, "R 4.6.1 (read again because of R 4.6.2): ", fixed = TRUE)
  }
})

test_that("the release named as the cause is the one asked for, however far back the reading goes", {
  gh <- local_history()
  io <- again(without = list("4.6.2" = "stats", "4.6.1" = "stats"), analyzer_fails = "4.6.0")
  run <- expect_nothing_published(gh, run_steps(io, reread = "4.6.2"))
  expect_identical(io$downloaded(), sprintf("R-%s.tar.gz", c("4.6.2", "4.6.1", "4.6.0")))
  expect_match(run$summary, "R 4.6.0 (read again because of R 4.6.2): ", fixed = TRUE)
})

test_that("every release that failed is named, however long the reasons and whatever is in them", {
  gh <- local_history()
  io <- again()
  io$analyzer <- function(path, r_version, released) stop(strrep("x", 6000L), "\n```\n", strrep("y", 6000L))
  run <- expect_nothing_published(gh, run_steps(io, reread = HISTORY))
  expect_identical(named_in(run$summary), paste("R", HISTORY))
  expect_identical(lengths(regmatches(run$summary, gregexpr("```", run$summary, fixed = TRUE))), 2L)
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

# A history whose release 4.6.2 keeps datasets as scripts, read by the real analyser. The same
# tarball is read each time; set_mode() says what iris.R and state.R do when they are run: "ok",
# or "error" or "hang" for the scripts named.
local_script_history <- function(env = parent.frame()) {
  mode <- withr::local_tempfile(.local_envir = env)
  set_mode <- function(iris = "ok", state = "ok") writeLines(c(iris, state), mode)
  first <- function(line) {
    sprintf("switch(readLines('%s')[%d], error = stop('broken'), hang = repeat Sys.sleep(1))", mode, line)
  }
  tarball <- tarball_of("4.6.2", list(
    "src/main/names.c" = TINY_NAMES_C, "src/library/base/R/a.R" = "a <- function() 1",
    "src/library/datasets/data/iris.R" = c(first(1L), "iris <- data.frame(x = 1:3)"),
    "src/library/datasets/data/state.R" = c(first(2L), "state.abb <- c('OH', 'UT')", "state.area <- c(1, 2)"),
    "src/library/datasets/data/rock.tab" = c("area peri", "1 2")), env = env)
  io <- fake_io(releases = "4.6.2", env = env)
  io$download <- function(file) {
    path <- tempfile(fileext = ".tar.gz")
    file.copy(tarball, path)
    path
  }
  io$analyzer <- analyze_release
  gh <- local_fake_gh(released = FALSE, env = env)
  list(gh = gh, set_mode = set_mode, run = function(...) run_steps(io, ...))
}
# The published datasets: how many rows or values each has, NA for one without values.
published_sizes <- function(gh) {
  con <- DBI::dbConnect(RSQLite::SQLite(), gh$path(PUB_DB))
  on.exit(DBI::dbDisconnect(con))
  got <- DBI::dbGetQuery(con, "SELECT v.name, COALESCE(c.nrow, c.length) AS n FROM rbase_dataset_versions v
                               LEFT JOIN rbase_dataset_contents c USING (content_id) ORDER BY v.name")
  stats::setNames(got$n, got$name)
}
WITH_VALUES <- c(iris = 3L, rock = 1L, state.abb = 2L, state.area = 2L)

test_that("a re-read in which a script fails costs its dataset no values", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  h <- local_script_history()
  h$set_mode()
  expect_identical(h$run()$status, RAN)
  expect_identical(published_sizes(h$gh), WITH_VALUES)

  h$set_mode(iris = "error")
  run <- expect_nothing_published(h$gh, h$run(reread = "4.6.2"))
  expect_identical(named_in(run$summary), "R 4.6.2")
  expect_match(run$summary, "\nR 4.6.2: [^\n]*no values any more for datasets::iris;")
  # The two objects of state.R, which would have left the list for a dataset named state.
  h$set_mode(state = "error")
  run <- expect_nothing_published(h$gh, h$run(reread = "4.6.2"))
  expect_match(run$summary, "no values any more for datasets::state.abb, datasets::state.area;", fixed = TRUE)
  expect_identical(published_sizes(h$gh), WITH_VALUES)

  h$set_mode()
  expect_identical(h$run(reread = "4.6.2")$status, RAN)
  expect_identical(published_sizes(h$gh), WITH_VALUES)
})

test_that("a re-read in which a script runs out of time costs its dataset no values", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  h <- local_script_history()
  h$set_mode()
  expect_identical(h$run()$status, RAN)
  h$set_mode(iris = "hang")
  .local_global("DATA_SCRIPT_SECONDS", 30L)
  run <- expect_nothing_published(h$gh, h$run(reread = "4.6.2"))
  expect_match(run$summary, "no values any more for datasets::iris;", fixed = TRUE)
  expect_match(run$log, "data/iris.R (it took more than 30 seconds)", fixed = TRUE, all = FALSE)
})

test_that("a script that fails on a first read, or that never gave values, stops no run", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  h <- local_script_history()
  h$set_mode(iris = "error", state = "error")
  without <- c(iris = NA, rock = 1L, state = NA)
  expect_identical(h$run()$status, RAN)
  expect_identical(published_sizes(h$gh), without)
  expect_length(jsonlite::fromJSON(h$gh$text(PUB_MAN))$analyser_failures, 0L)
  expect_identical(h$run(reread = "4.6.2")$status, RAN)
  expect_identical(published_sizes(h$gh), without)
  # One of them gets its values, and the other may stay without.
  h$set_mode(iris = "error")
  expect_identical(h$run(reread = "4.6.2")$status, RAN)
  expect_identical(published_sizes(h$gh), c(iris = NA, WITH_VALUES[-1L]))
})

test_that("a release read before scripts were run gets its values from a re-read", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  h <- local_script_history()
  h$set_mode()
  local({
    .local_global("measure_data_scripts", function(datasets, ...) list(datasets = datasets, not_run = character()))
    expect_identical(h$run()$status, RAN)
  })
  expect_identical(published_sizes(h$gh), c(iris = NA, rock = 1L, state = NA))
  expect_identical(h$run(reread = "4.6.2")$status, RAN)
  expect_identical(published_sizes(h$gh), WITH_VALUES)
  expect_true(jsonlite::fromJSON(h$gh$text(PUB_MAN))$complete)
})
