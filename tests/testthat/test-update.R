test_that("a run reads only the releases it has not read, oldest first, within its budget", {
  io <- fake_io(releases = c("4.5.0", "4.5.1", "4.6.2"))
  out <- withr::local_tempdir()
  expect_identical(run_update(io, out, budget_releases = 2L)$remaining, 1L)
  expect_identical(io$downloaded(), c("R-4.5.0.tar.gz", "R-4.5.1.tar.gz"))
  run_update(io, out, budget_releases = 2L)
  expect_identical(io$downloaded(), c("R-4.5.0.tar.gz", "R-4.5.1.tar.gz", "R-4.6.2.tar.gz"))
  expect_identical(run_update(io, out)$changed, FALSE)        # nothing new: the database is not republished
})

test_that("a release the analyser fails on is recorded and not tried every day", {
  io <- fake_io(releases = "0.49", analyzer_fails = "0.49")
  out <- withr::local_tempdir()
  run_update(io, out)
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out, "r-base.db"))
  on.exit(DBI::dbDisconnect(con))
  expect_match(DBI::dbGetQuery(con, "SELECT outcome FROM rbase_read_state")$outcome, "analyser")
  expect_identical(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM rbase_releases")$n, 1L)
  run_update(io, out)
  expect_identical(io$downloaded(), "R-0.49.tar.gz")
})

test_that("a release whose tarball is damaged is left for the next run, and not called read", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.5.0"), release)
  releases <- c("4.5.0", "4.6.2")
  expect_identical(run_day(fake_io(releases = releases, damaged = "4.6.2"), release)$remaining, 1L)
  expect_false(read_manifest_of(release)$complete)
  for (t in c("rbase_releases", "rbase_read_state", "rbase_package_releases", "rbase_recommended")) {
    expect_false("4.6.2" %in% query(release, sprintf("SELECT r_version FROM %s", t))$r_version, label = t)
  }
  expect_identical(run_day(fake_io(releases = releases), release)$remaining, 0L)
  expect_true(read_manifest_of(release)$complete)
  expect_identical(unique(query(release, "SELECT current_r_version v FROM rbase_packages")$v), "4.6.2")
})

test_that("a commit seen in two runs is stored once", {
  io <- fake_io(releases = "4.6.2", commits = 2L)
  out <- withr::local_tempdir()
  run_update(io, out); run_update(io, out)
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out, "r-base.db"))
  on.exit(DBI::dbDisconnect(con))
  expect_identical(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM rbase_commits")$n, 2L)
})

test_that("commits are read from a week before the newest stored one, all of them the first time", {
  io <- fake_io(releases = "4.6.2", commits = 3L)
  out <- withr::local_tempdir()
  run_update(io, out); run_update(io, out)
  expect_null(io$since()[[1]])
  expect_identical(io$since()[[2]], as.Date("2026-12-13") - 7)     # newest is 2026-12-13
  expect_identical(query(out, "SELECT COUNT(*) n FROM rbase_commit_packages")$n, 3L)
})

test_that("R Core, the accounts and the packages' authors are written", {
  out <- withr::local_tempdir()
  run_update(fake_io(releases = "4.6.2"), out)
  core <- query(out, "SELECT name, status FROM rbase_core_members ORDER BY name")
  expect_identical(core$status[core$name %in% c("Alice Smith", "Bob Jones")], c("current", "current"))
  expect_identical(sum(core$status == "former"), 2L)
  expect_identical(query(out, "SELECT * FROM rbase_accounts"),
                   data.frame(account = c("ripley", "alice", "root"), name = c("Brian Ripley", "Alice Smith", NA),
                              shared = c(0L, 0L, 1L)))
  expect_true("R Core Team" %in% query(out, "SELECT given FROM rbase_authors")$given)
})

test_that("a later run reading only a newer release keeps each package's first release", {
  out <- withr::local_tempdir()
  run_update(fake_io(releases = "4.5.0"), out)
  io <- fake_io(releases = c("4.5.0", "4.6.2"))
  run_update(io, out)
  expect_identical(io$downloaded(), "R-4.6.2.tar.gz")
  p <- query(out, "SELECT name, first_r_version, current_r_version FROM rbase_packages ORDER BY name")
  expect_identical(p$first_r_version, c("4.5.0", "4.5.0"))
  expect_identical(p$current_r_version, c("4.6.2", "4.6.2"))
  expect_identical(query(out, "SELECT COUNT(*) n FROM rbase_package_releases")$n, 4L)
})

test_that("exports added and removed come from the previous analysed release", {
  out <- withr::local_tempdir()
  io <- fake_io(releases = c("4.5.0", "4.6.2"), packages = "stats",
                exports = list("4.5.0" = c("a", "b"), "4.6.2" = c("b", "c")))
  run_update(io, out)
  api <- query(out, "SELECT version, exports_added, exports_removed FROM rbase_api_history ORDER BY version")
  expect_true(is.na(api$exports_added[1]))
  expect_identical(api$exports_added[2], '["c"]')
  expect_identical(api$exports_removed[2], '["a"]')
})

test_that("only a package's newest release is current in its datasets", {
  out <- withr::local_tempdir()
  run_update(fake_io(releases = "4.6.2", packages = "stats"), out)
  run_update(fake_io(releases = c("4.5.0", "4.6.2"), packages = "stats"), out)   # reads 4.5.0 after 4.6.2
  d <- query(out, "SELECT version, is_current FROM rbase_dataset_versions ORDER BY version")
  expect_identical(d$version, c("4.5.0", "4.6.2"))
  expect_identical(d$is_current, c(0L, 1L))
})

test_that("reading an older release does not overwrite a newer one's description fields", {
  out <- withr::local_tempdir()
  run_update(fake_io(releases = "4.6.2", packages = "stats"), out)
  run_update(fake_io(releases = c("4.5.0", "4.6.2"), packages = "stats"), out)
  f <- query(out, "SELECT version, value FROM rbase_description_fields")
  expect_identical(f$version, "4.6.2")
  expect_identical(f$value, "v4.6.2")
})

test_that("a release before the first analysed one has release rows and no code rows", {
  out <- withr::local_tempdir()
  io <- fake_io(releases = c("0.20", "4.6.2"), packages = "stats")
  run_update(io, out)
  expect_identical(query(out, "SELECT COUNT(*) n FROM rbase_releases")$n, 2L)
  expect_identical(query(out, "SELECT version FROM rbase_code_summary")$version, "4.6.2")
  expect_match(query(out, "SELECT outcome FROM rbase_read_state WHERE r_version = '0.20'")$outcome,
               "not analysed")
})

test_that("the manifest names the database, and says when every release has been read", {
  out <- withr::local_tempdir()
  io <- fake_io(releases = c("4.5.0", "4.6.2"))
  run_update(io, out, budget_releases = 1L)
  m <- jsonlite::read_json(file.path(out, "manifest.json"))
  expect_identical(m$db_filename, "r-base.db")
  expect_equal(m$db_bytes, file.size(file.path(out, "r-base.db")))
  expect_identical(m$db_sha256, digest::digest(file = file.path(out, "r-base.db"), algo = "sha256"))
  expect_identical(m$tables$rbase_releases, 1L)
  expect_false(m$complete)
  expect_true(nzchar(m$generated_at))
  run_update(io, out)
  expect_true(jsonlite::read_json(file.path(out, "manifest.json"))$complete)
})

test_that("a name is removed only when no longer offered, and added only when not offered before", {
  out <- withr::local_tempdir()
  # max becomes a primitive in 4.5.0 and is R code again in 4.6.2; old goes and new comes.
  run_update(fake_io(releases = c("4.4.0", "4.5.0", "4.6.2"), packages = "base",
                     exports = list("4.4.0" = c("a", "max", "old"), "4.5.0" = "a", "4.6.2" = c("a", "max", "new")),
                     offers = list("4.5.0" = "max"), no_namespace = c("4.4.0", "4.5.0", "4.6.2")), out)
  api <- api_history(out)
  expect_identical(api$exports_added, c(NA, "[]", '["new"]'))
  expect_identical(api$exports_removed, c(NA, '["old"]', "[]"))
  expect_identical(query(out, "SELECT names FROM rbase_offered WHERE version = '4.5.0'")$names, '["a","max"]')
})

test_that("a release that does not say what it offers is not compared, and a hidden function is not listed", {
  out <- withr::local_tempdir()
  releases <- c("4.5.0", "4.6.0", "4.6.2")
  run_update(fake_io(releases = releases, packages = "stats",
                     exports = list("4.5.0" = c("a", "gone"), "4.6.0" = "a", "4.6.2" = "a")), out)
  expect_identical(api_history(out)$exports_removed, c(NA, '["gone"]', "[]"))
  con <- update_db(out)
  withr::defer(DBI::dbDisconnect(con))
  # gone is made by the R code of 4.5.0 and taken away again there, by rm().
  DBI::dbExecute(con, "UPDATE rbase_offered SET names = '[\"a\"]' WHERE version = '4.5.0'")
  DBI::dbExecute(con, "DELETE FROM rbase_offered WHERE version = '4.6.2'")
  expect_identical(compare_exports(con, releases, around = releases), 2L)
  expect_identical(api_history(out)$exports_removed, c(NA, "[]", NA))
})

test_that("two releases with no NAMESPACE are compared, each name once", {
  out <- withr::local_tempdir()
  io <- fake_io(releases = c("4.5.0", "4.6.2"), packages = "base",
                exports = list("4.5.0" = c("a", "a", "b"), "4.6.2" = c("b", "c", "c")),
                no_namespace = c("4.5.0", "4.6.2"))
  run_update(io, out)
  api <- api_history(out)
  expect_identical(api$n_exports, c(NA_integer_, NA_integer_))
  expect_identical(api$exports_added, c(NA, '["c"]'))
  expect_identical(api$exports_removed, c(NA, '["a"]'))
  # The release compared against still has its function rows.
  expect_identical(query(out, "SELECT COUNT(*) n FROM rbase_functions WHERE version = '4.5.0'")$n, 3L)
})

test_that("a package that gains or loses its NAMESPACE is not compared across the change", {
  out <- withr::local_tempdir()
  io <- fake_io(releases = c("1.6.2", "1.7.0", "1.7.1"), packages = "stats",
                exports = list("1.6.2" = c("a", "helper"), "1.7.0" = "a", "1.7.1" = c("a", "b")),
                no_namespace = "1.6.2")
  run_update(io, out)
  api <- api_history(out)
  expect_identical(api$exports_added, c(NA, NA, '["b"]'))
  expect_identical(api$exports_removed, c(NA, NA, "[]"))

  out <- withr::local_tempdir()
  run_update(fake_io(releases = c("1.7.0", "1.7.1"), packages = "stats",
                     exports = list("1.7.1" = "b"), no_namespace = "1.7.1"), out)
  api <- api_history(out)
  expect_identical(api$exports_added, c(NA_character_, NA_character_))
  expect_identical(api$exports_removed, c(NA_character_, NA_character_))
})

test_that("an older release read after a newer one is compared, and so is the newer one again", {
  out <- withr::local_tempdir()
  run_update(fake_io(releases = c("4.4.0", "4.6.2"), packages = "stats",
                     exports = list("4.4.0" = "a", "4.6.2" = "c")), out)
  expect_identical(api_history(out)$exports_removed, c(NA, '["a"]'))
  run_update(fake_io(releases = c("4.4.0", "4.5.0", "4.6.2"), packages = "stats",
                     exports = list("4.5.0" = "b")), out)
  api <- api_history(out)
  expect_identical(api$version, c("4.4.0", "4.5.0", "4.6.2"))
  expect_identical(api$exports_added, c(NA, '["b"]', '["c"]'))
  expect_identical(api$exports_removed, c(NA, '["a"]', '["b"]'))
})

test_that("a release is not compared across one that has not been read, and is once that is read", {
  out <- withr::local_tempdir()
  releases <- c("4.5.0", "4.6.0", "4.6.2")
  exports <- list("4.5.0" = "a", "4.6.0" = "b", "4.6.2" = "c")
  suppressMessages(run_update(fake_io(releases = releases, packages = "stats", exports = exports,
                                      download_fails = "4.6.0"), out))
  api <- api_history(out)
  expect_identical(api$version, c("4.5.0", "4.6.2"))
  expect_identical(api$exports_added, c(NA_character_, NA_character_))
  expect_identical(api$exports_removed, c(NA_character_, NA_character_))
  run_update(fake_io(releases = releases, packages = "stats", exports = exports), out)
  api <- api_history(out)
  expect_identical(api$version, releases)
  expect_identical(api$exports_added, c(NA, '["b"]', '["c"]'))
  expect_identical(api$exports_removed, c(NA, '["a"]', '["b"]'))
})

test_that("a release still unread from an earlier run is a gap, for the next release only", {
  out <- withr::local_tempdir()
  listed <- c("4.5.0", "4.6.0", "4.6.2", "4.6.3")
  for (n in 2:4) {
    io <- fake_io(releases = listed[seq_len(n)], packages = "stats", download_fails = "4.6.0",
                  exports = list("4.6.2" = "c", "4.6.3" = "d"))
    suppressMessages(run_update(io, out))
  }
  api <- api_history(out)
  expect_identical(api$version, c("4.5.0", "4.6.2", "4.6.3"))
  expect_identical(api$exports_added, c(NA, NA, '["d"]'))
  expect_identical(api$exports_removed, c(NA, NA, '["c"]'))
})

test_that("a release that appears between two compared ones and cannot be read undoes the comparison", {
  release <- withr::local_tempdir()
  exports <- list("4.5.0" = "a", "4.6.0" = "c")
  run_day(fake_io(releases = c("4.5.0", "4.6.0"), packages = "stats", exports = exports), release)
  expect_identical(api_history(release)$exports_added, c(NA, '["c"]'))
  got <- run_day(fake_io(releases = c("4.5.0", "4.5.3", "4.6.0"), packages = "stats",
                         download_fails = "4.5.3"), release)
  expect_true(got$changed)
  expect_identical(api_history(release)$exports_added, c(NA_character_, NA_character_))
})

test_that("a release the analyser failed on is a gap, for the packages it failed on and shipped", {
  releases <- c("4.5.0", "4.6.0", "4.6.2")
  added <- function(package, ...) {
    out <- withr::local_tempdir()
    run_update(fake_io(releases = releases, packages = c("stats", "grid"),
                       exports = list("4.6.2" = "c"), ...), out)
    query(out, sprintf("SELECT exports_added FROM rbase_api_history
                        WHERE package = '%s' AND version = '4.6.2'", package))$exports_added
  }
  expect_identical(added("stats", analyzer_fails = "4.6.0"), NA_character_)
  expect_identical(added("stats", partly_fails = list("4.6.0" = "stats")), NA_character_)
  expect_identical(added("grid", partly_fails = list("4.6.0" = "stats")), '["c"]')
  # A release that did not ship the package is not between the two.
  expect_identical(added("stats", without = list("4.6.0" = "stats")), '["c"]')
  expect_identical(added("stats", without = list("4.6.0" = "stats"), analyzer_fails = "4.6.0"), '["c"]')
})

test_that("a release whose exports the analyser cannot tell is a gap, and no list says that none changed", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  code <- c("4.6.2" = "ttb <- function(x) x", "4.7.0" = "ttb <- function(x) x",
            "4.7.1" = "ttc <- function(x) x", "4.7.2" = "ttc <- function(x) x")
  pattern <- ifelse(names(code) %in% c("4.7.0", "4.7.1"), 'exportPattern("\\\\btt")', 'exportPattern("^tt")')
  names(pattern) <- names(code)
  dir <- withr::local_tempdir()
  io <- fake_io(releases = names(code))
  io$analyzer <- analyze_release
  io$download <- function(file) {
    v <- sub("^R-(.*)\\.tar\\.gz$", "\\1", file)
    make_r_tarball(dir, v, c("base", "stats"), r_code = list(stats = code[[v]]),
                   namespace = list(stats = pattern[[v]]))
  }
  out <- withr::local_tempdir()
  run_update(io, out)
  expect_identical(query(out, "SELECT version, n_exports, exports_added, exports_removed
                               FROM rbase_api_history WHERE package = 'stats' ORDER BY version"),
                   data.frame(version = c("4.6.2", "4.7.2"), n_exports = c(1L, 1L),
                              exports_added = NA_character_, exports_removed = NA_character_))
  failures <- jsonlite::fromJSON(file.path(out, "manifest.json"))$analyser_failures
  expect_identical(failures$r_version, c("4.7.0", "4.7.1"))
  expect_match(failures$outcome, '^stats: .*exportPattern\\("\\\\\\\\btt"\\)$')
})

test_that("a download is tried three times, with a wait between", {
  out <- withr::local_tempdir()
  io <- fake_io(releases = c("4.5.0", "4.6.0"), flaky = c("4.5.0" = 2L))
  expect_identical(suppressMessages(run_update(io, out))$remaining, 0L)
  expect_identical(io$downloaded(), c(rep("R-4.5.0.tar.gz", 3L), "R-4.6.0.tar.gz"))
  expect_identical(io$paused(), 1:2)

  io <- fake_io(releases = "4.5.0", flaky = c("4.5.0" = 3L))
  expect_identical(suppressMessages(run_update(io, withr::local_tempdir()))$remaining, 1L)
  expect_length(io$downloaded(), 3L)
})

test_that("a release list that lacks a stored release stops the run before anything is written", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = c("1.0.0", "2.0.0", "4.0.0"), commits = 1L), release)
  stored <- query(release, "SELECT r_version, seq FROM rbase_releases ORDER BY seq")
  out <- withr::local_tempdir()
  file.copy(list.files(release, full.names = TRUE), out)

  io <- fake_io(releases = c("3.0.0", "4.0.0"), commits = 2L)
  expect_error(run_update(io, out), "1.0.0, 2.0.0")
  expect_identical(query(out, "SELECT r_version, seq FROM rbase_releases ORDER BY seq"), stored)
  expect_identical(query(out, "SELECT COUNT(*) n FROM rbase_commits")$n, 1L)
  expect_identical(io$downloaded(), character())
})

test_that("a release that was read and stored nothing else is missed too", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = c("0.20", "4.0.0")), release)
  expect_error(run_day(fake_io(releases = "4.0.0"), release), "0.20")
})

test_that("an empty list from r-hub, or no release on both lists, stops the run", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.0.0"), release)
  io <- fake_io(releases = "4.0.0")
  io$rhub <- function() list()
  expect_error(run_day(io, release), "r-hub")
  io$rhub <- function() list(list(version = "3.0.0", date = "2013-04-03T00:00:00Z"))
  expect_error(run_day(io, withr::local_tempdir()), "no release")
})

test_that("a normal run takes in a release that r-hub's list lacks, and counts the one after it again", {
  release <- withr::local_tempdir()
  io <- function(extra = fake_extra_releases(), env = parent.frame()) {
    fake_io(releases = c("0.60.0", "0.60.1", "0.61.0", "0.61.1"), packages = "base", not_in_rhub = "0.60.1",
            exports = list("0.60.0" = c("a", "b"), "0.60.1" = c("a", "b", "c"), "0.61.0" = c("a", "c", "d"),
                           "0.61.1" = c("a", "c", "d")),
            extra_releases = extra, env = env)
  }
  history <- function() {
    query(release, "SELECT r_version, seq, released, exports_added AS added, exports_removed AS removed
                    FROM rbase_releases LEFT JOIN rbase_api_history ON version = r_version ORDER BY seq")
  }
  run_day(io(), release)
  expect_identical(history()$r_version, c("0.60.0", "0.61.0", "0.61.1"))
  expect_identical(history()$added, c(NA, '["c","d"]', "[]"))

  line <- fake_extra_releases("0.60.1", "1997-12-07")
  taken <- io(line)
  got <- run_day(taken, release)
  expect_identical(got, list(changed = TRUE, remaining = 0L, notes = character()))
  expect_identical(taken$downloaded(), "R-0.60.1.tar.gz")
  expect_identical(history(), data.frame(
    r_version = c("0.60.0", "0.60.1", "0.61.0", "0.61.1"), seq = 1:4,
    released = c("2020-01-01", "1997-12-07", "2020-01-03", "2020-01-04"),
    added = c(NA, '["c"]', '["d"]', "[]"), removed = c(NA, "[]", '["b"]', "[]")))
  expect_false(run_day(io(line), release)$changed)
  # Once it is stored, the line has to stay, like any release on the list.
  expect_error(run_day(io(), release), "data/extra-releases.tsv.*R 0.60.1$")
})

test_that("a further release whose tarball is not on CRAN is a warning, and the run goes on", {
  release <- withr::local_tempdir()
  io <- function(env = parent.frame()) {
    fake_io(releases = "4.0.0", extra_releases = fake_extra_releases(c("4.0.0", "0.60.9"), "1997-12-07"), env = env)
  }
  expect_output(got <- run_day(io(), release), "::warning::data/extra-releases.tsv: .*R 0.60.9", fixed = FALSE)
  expect_true(got$changed)
  expect_length(got$notes, 1L)
  expect_match(got$notes, "no tarball of R 0.60.9")
  expect_identical(query(release, "SELECT r_version, released FROM rbase_releases"),
                   data.frame(r_version = "4.0.0", released = "2020-01-01"))
  expect_output(expect_false(run_day(io(), release)$changed), "::warning::")
})

test_that("CRAN's folders are asked for by the major versions r-hub lists", {
  io <- fake_io(releases = c("4.6.2", "5.0.0"))
  release <- withr::local_tempdir()
  run_day(io, release)
  expect_identical(io$majors(), 0:5)
  expect_identical(unique(query(release, "SELECT current_r_version v FROM rbase_packages")$v), "5.0.0")
})

test_that("a file is downloaded whole or not at all", {
  dir <- withr::local_tempdir()
  url <- function(name) paste0("file://", file.path(normalizePath(dir), name))
  writeLines("content", file.path(dir, "a.tgz"))
  dest <- file.path(dir, "got")
  expect_identical(download_whole(url("a.tgz"), dest), dest)
  expect_identical(readLines(dest), "content")
  expect_error(download_whole(url("gone.tgz"), dest), "could not download .*gone.tgz")
  expect_false(file.exists(dest))
  # Fewer bytes than promised is a warning in download.file(), and the file is cut.
  local_mocked_bindings(download.file = function(url, dest, ...) {
    writeLines("cut", dest)
    warning("downloaded length 4 != reported length 9")
  }, .package = "utils")
  expect_error(download_whole(url("a.tgz"), dest), "downloaded length 4")
  expect_false(file.exists(dest))
})

commit_lines_of <- function(out) query(out, "SELECT * FROM rbase_commit_lines ORDER BY revision, kind")

test_that("the lines of a commit that is read again replace those stored", {
  out <- withr::local_tempdir()
  suppressMessages(run_update(fake_io("4.6.2", commits = 2L), out))
  first <- commit_lines_of(out)
  expect_identical(first, data.frame(revision = c(1L, 1L, 2L, 2L), kind = c("help", "r", "help", "r"), files = 1L,
                                     added = c(1L, 2L, 1L, 2L), deleted = c(0L, 1L, 0L, 1L)))
  # The next run reads the newest commits again, and one has lost a kind.
  io <- fake_io("4.6.2", commits = 2L)
  commits <- io$commits
  io$commits <- function(since_date) {
    got <- commits(since_date)
    got$lines <- got$lines[!(got$lines$revision == 2L & got$lines$kind == "help"), ]
    got
  }
  expect_true(suppressMessages(run_update(io, out))$changed)
  expect_identical(commit_lines_of(out), rows_of(first, -3L))
  expect_false(suppressMessages(run_update(io, out))$changed)
})

test_that("the whole log is read when its lines were never counted, or by other rules", {
  out <- withr::local_tempdir()
  io <- fake_io("4.6.2", commits = 2L)
  suppressMessages(run_update(io, out))
  suppressMessages(run_update(io, out))
  expect_identical(io$since(), list(NULL, as.Date("2026-12-05")))

  # A database from before the lines were counted.
  con <- update_db(out)
  for (t in c("rbase_commit_lines", "rbase_line_rules")) DBI::dbExecute(con, paste("DROP TABLE", t))
  DBI::dbDisconnect(con)
  io <- fake_io("4.6.2", commits = 2L)
  expect_true(suppressMessages(run_update(io, out))$changed)
  expect_false(suppressMessages(run_update(io, out))$changed)
  expect_identical(io$since(), list(NULL, as.Date("2026-12-05")))
  expect_identical(nrow(commit_lines_of(out)), 4L)

  # New rules: no row by the old ones stays.
  io <- fake_io("4.6.2", commits = 2L, line_rules = "other rules")
  commits <- io$commits
  io$commits <- function(since_date) {
    got <- commits(since_date)
    got$lines$kind[got$lines$kind == "help"] <- "other"
    got
  }
  suppressMessages(run_update(io, out))
  expect_identical(io$since(), list(NULL))
  expect_setequal(commit_lines_of(out)$kind, c("other", "r"))
})

test_that("new rules that alter no line are stored, so that the next run reads the last week only", {
  out <- withr::local_tempdir()
  suppressMessages(run_update(fake_io("4.6.2", commits = 2L), out))
  first <- commit_lines_of(out)
  io <- fake_io("4.6.2", commits = 2L, line_rules = "other rules")
  # Only a changed database is published, and without the new id the log would be read again every day.
  expect_true(suppressMessages(run_update(io, out))$changed)
  expect_identical(commit_lines_of(out), first)
  expect_false(suppressMessages(run_update(io, out))$changed)
  expect_identical(io$since(), list(NULL, as.Date("2026-12-05")))
})

test_that("a run that reads the whole log and finds no line stops, and keeps what is stored", {
  no_lines <- function(io) {
    commits <- io$commits
    io$commits <- function(since_date) {
      got <- commits(since_date)
      got$lines <- got$lines[0L, ]
      got
    }
    io
  }
  out <- withr::local_tempdir()
  expect_error(suppressMessages(run_update(no_lines(fake_io("4.6.2", commits = 2L)), out)), "no line in any of 2 commits")
  expect_false(file.exists(file.path(out, "manifest.json")))

  suppressMessages(run_update(fake_io("4.6.2", commits = 2L), out))
  first <- commit_lines_of(out)
  again <- no_lines(fake_io("4.6.2", commits = 2L, line_rules = "other rules"))
  expect_error(suppressMessages(run_update(again, out)), "no line in any of 2 commits")
  expect_false(file.exists(file.path(out, "manifest.json")))
  expect_identical(commit_lines_of(out), first)
  expect_identical(query(out, "SELECT rules FROM rbase_line_rules")$rules, "the rules")
  # A week without a line is no fault.
  expect_no_error(suppressMessages(run_update(no_lines(fake_io("4.6.2", commits = 2L)), out)))
})
