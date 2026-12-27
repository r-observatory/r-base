# manifest.json always describes the published database, and says when a run last looked.

DESCRIBES <- c("db_filename", "db_bytes", "db_sha256", "tables", "generated_at")
THEN <- "2026-01-02T06:00:00Z"

expect_describes_db <- function(release) {
  m <- read_manifest_of(release)
  db <- file.path(release, "r-base.db")
  expect_identical(m$db_sha256, digest::digest(file = db, algo = "sha256"))
  expect_equal(m$db_bytes, file.size(db))
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(con))
  expect_setequal(names(m$tables), DBI::dbListTables(con))
  expect_identical(m$tables$rbase_releases, DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM rbase_releases")$n)
}

test_that("a changed run says when it looked, as well as when the database was made", {
  release <- withr::local_tempdir()
  expect_true(run_day(fake_io(releases = "4.6.2"), release)$changed)
  m <- read_manifest_of(release)
  expect_identical(m$last_checked, m$generated_at)
  expect_match(m$last_checked, "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$")
  expect_describes_db(release)
})

test_that("a quiet run keeps what the published manifest says of the database, and dates the check", {
  release <- withr::local_tempdir()
  io <- fake_io(releases = c("4.5.0", "4.6.2"), commits = 2L)
  run_day(io, release)
  edit_manifest(release, generated_at = THEN, last_checked = THEN)
  published <- read_manifest_of(release)
  db <- file_sha256(file.path(release, "r-base.db"))

  expect_false(run_day(io, release)$changed)
  m <- read_manifest_of(release)
  expect_identical(m[DESCRIBES], published[DESCRIBES])
  expect_gt(m$last_checked, THEN)
  expect_true(m$complete)
  expect_false(m$changed)
  expect_identical(file_sha256(file.path(release, "r-base.db")), db)
  expect_describes_db(release)
})

test_that("a quiet run says when a release has appeared that could not be read", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.1"), release)
  edit_manifest(release, generated_at = THEN)
  expect_true(read_manifest_of(release)$complete)
  # 4.6.2 is listed before its tarball is there: no figure changes, but one release is unread.
  got <- run_day(fake_io(releases = c("4.6.1", "4.6.2"), download_fails = "4.6.2"), release)
  expect_identical(got[1:2], list(changed = FALSE, remaining = 1L))
  m <- read_manifest_of(release)
  expect_false(m$complete)
  expect_identical(m$generated_at, THEN)
  expect_describes_db(release)
})

test_that("a quiet run repairs a manifest that is not the published database's", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.1"), release)
  before <- file.path(withr::local_tempdir(), "manifest.json")
  file.copy(file.path(release, "manifest.json"), before)
  io <- fake_io(releases = c("4.6.1", "4.6.2"))
  run_day(io, release)
  # The database was swapped and the manifest was not.
  file.copy(before, file.path(release, "manifest.json"), overwrite = TRUE)
  expect_identical(read_manifest_of(release)$tables$rbase_releases, 1L)

  expect_false(run_day(io, release)$changed)
  expect_describes_db(release)
  expect_identical(read_manifest_of(release)$tables$rbase_releases, 2L)
  expect_true(read_manifest_of(release)$complete)
})

test_that("a quiet run writes the manifest a release lacks, or holds damaged", {
  release <- withr::local_tempdir()
  io <- fake_io(releases = "4.6.2")
  run_day(io, release)
  unlink(file.path(release, "manifest.json"))
  expect_false(run_day(io, release)$changed)
  expect_describes_db(release)
  writeLines("{", file.path(release, "manifest.json"))
  expect_false(run_day(io, release)$changed)
  expect_describes_db(release)
})

test_that("fetch, run and publish work together on a first, a changed and a quiet day", {
  gh <- local_fake_gh(released = FALSE)
  day <- function(io) {
    out <- withr::local_tempdir()
    got <- with_log(c(fetch_prior(out, PUB_REPO, pause = no_pause), run_update(io, out)$changed,
                      publish_release(out, PUB_REPO, pause = no_pause)))
    expect_identical(got$value[c(1, 3)], c(0L, 0L), label = got$log)
    m <- jsonlite::fromJSON(gh$text("manifest.json"))
    expect_identical(m$db_sha256, file_sha256(gh$path("r-base.db")))
    list(changed = got$value[2] == 1L, manifest = m)
  }
  expect_true(day(fake_io(releases = "4.6.1"))$changed)
  first <- day(fake_io(releases = c("4.6.1", "4.6.2")))
  expect_true(first$changed)
  quiet <- day(fake_io(releases = c("4.6.1", "4.6.2")))
  expect_false(quiet$changed)
  expect_identical(quiet$manifest$db_sha256, first$manifest$db_sha256)
  expect_setequal(gh$names(), c("r-base.db", "manifest.json"))
})
