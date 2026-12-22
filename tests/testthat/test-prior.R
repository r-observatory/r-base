# scripts/prior.R: only a release that is not there starts the history over.

prior <- function(..., out = withr::local_tempdir(.local_envir = parent.frame())) {
  got <- with_log(fetch_prior(out, repo = PUB_REPO, pause = no_pause, ...))
  list(status = got$value, log = got$log, out = out, files = list.files(out))
}

test_that("with no release yet the run starts the history", {
  gh <- local_fake_gh(released = FALSE)
  got <- prior()
  expect_identical(got$status, 0L)
  expect_identical(got$files, character())
  expect_match(got$log, "starts the history")
  expect_length(gh$calls(), 1L)
})

test_that("any answer but 404 stops the run, after a few tries", {
  for (answer in c("403", "429", "500", "502", "none")) {
    gh <- local_fake_gh(statuses = rep(answer, 10L))
    summary <- withr::local_tempfile()
    got <- prior(summary_path = summary)
    expect_identical(got$status, 1L, label = answer)
    expect_identical(got$files, character())
    expect_length(gh$calls(), 4L)
    expect_no_match(got$log, "starts the history")
    expect_match(got$log, if (answer == "none") "no answer" else paste("HTTP", answer))
    expect_match(paste(readLines(summary), collapse = "\n"), "could not tell whether release 'current'")
  }
})

test_that("an answer that comes on a later try is believed", {
  db <- release_db(withr::local_tempfile(), 3L)
  gh <- local_fake_gh(list("r-base.db" = db, "manifest.json" = "{}"), statuses = c("502", "none"))
  got <- prior()
  expect_identical(got$status, 0L)
  expect_identical(got$files, c("manifest.json", "r-base.db"))
  expect_identical(file_sha256(file.path(got$out, "r-base.db")), file_sha256(db))
})

test_that("a release without r-base.db is the first run, whatever else it holds", {
  local_fake_gh(list("manifest.json" = "{}", "notes.txt" = "x"))
  got <- prior()
  expect_identical(got$status, 0L)
  expect_identical(got$files, character())
  expect_match(got$log, "starts the history")
})

test_that("a database that cannot be fetched whole, or a list that cannot be read, stops the run", {
  db <- release_db(withr::local_tempfile(), 3L)
  for (fail in c("download", "download-short", "list", "release")) {
    local_fake_gh(list("r-base.db" = db, "manifest.json" = "{}"), fail = fail)
    got <- prior()
    expect_identical(got$status, 1L, label = fail)
    expect_identical(got$files, character(), label = fail)
  }
})

test_that("a missing repository name stops the run before gh is called", {
  gh <- local_fake_gh()
  expect_identical(with_log(fetch_prior(withr::local_tempdir(), repo = ""))$value, 1L)
  expect_length(gh$calls(), 0L)
})

test_that("the script exits 1 on a refused call and 0 with the database in place", {
  db <- release_db(withr::local_tempfile(), 3L)
  local_fake_gh(list("r-base.db" = db, "manifest.json" = "{}"))
  out <- file.path(withr::local_tempdir(), "out")
  expect_identical(run_script("prior.R", out)$status, 0L)
  expect_setequal(list.files(out), c("r-base.db", "manifest.json"))
  expect_identical(run_script("prior.R", out, repo = "")$status, 1L)
})
