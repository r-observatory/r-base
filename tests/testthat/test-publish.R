# scripts/publish.R against a fake gh (helper-gh.R). Copied from bioconductor-metadata,
# with what r-base adds: only 404 creates the release, the published history is never
# replaced by a shorter one, and an unchanged run swaps the manifest alone.

# An out dir holding this run's database, of `n` releases, and its manifest.
local_out <- function(n = 3L, changed = TRUE, ..., env = parent.frame()) {
  out <- file.path(withr::local_tempdir(.local_envir = env), "out")
  dir.create(out)
  release_db(file.path(out, PUB_DB), n)
  jsonlite::write_json(list(changed = changed, new = TRUE, ...), file.path(out, PUB_MAN), auto_unbox = TRUE)
  out
}

# What is published: a database of `n` releases and a manifest that says so.
old_release <- function(n = 3L, env = parent.frame()) {
  db <- release_db(withr::local_tempfile(.local_envir = env), n)
  list("r-base.db" = db,
       "manifest.json" = sprintf('{"db_sha256": "%s", "tables": {"rbase_releases": %d}}', file_sha256(db), n))
}

publish <- function(out, ...) {
  got <- with_log(publish_release(out, repo = PUB_REPO, pause = no_pause, ...))
  list(status = got$value, log = got$log)
}

status_call <- sprintf("api -i repos/%s/releases/tags/current", PUB_REPO)
id_call     <- sprintf("api repos/%s/releases/tags/current --jq .id", PUB_REPO)
list_call   <- sprintf("api --paginate repos/%s/releases/77/assets?per_page=100 --jq %s",
                       PUB_REPO, PUBLISH_ASSET_JQ)
asset_api   <- function(id) sprintf("repos/%s/releases/assets/%s", PUB_REPO, id)
upload_call <- function(out, temp) {
  sprintf("release upload current %s --repo %s", file.path(out, "publish", temp), PUB_REPO)
}
delete_call <- function(id) paste("api -X DELETE", asset_api(id))
rename_call <- function(id, name) sprintf("api -X PATCH %s -f name=%s", asset_api(id), name)
same_file <- function(a, b) identical(file_sha256(a), file_sha256(b))

test_that("no download pattern in use matches a temporary name", {
  expect_equal(publish_temp_name(PUB_DB), PUB_DB_TEMP)
  expect_equal(publish_temp_name(PUB_MAN), PUB_MAN_TEMP)
  for (p in c(PUB_DB, PUB_MAN, "*.db", "*.json", "r-base*", "manifest*")) {
    expect_false(any(grepl(utils::glob2rx(p), c(PUB_DB_TEMP, PUB_MAN_TEMP))), label = p)
  }
})

test_that("each file is uploaded and verified before the old asset is deleted and the upload renamed", {
  gh <- local_fake_gh(old_release())
  out <- local_out()
  r <- publish(out)
  expect_identical(r$status, 0L)
  calls <- gh$calls()
  expect_identical(calls[1:3], c(status_call, id_call, list_call))
  expect_match(calls[4], "^release download current --repo o/r --pattern manifest.json --dir ")
  expect_identical(calls[-(1:4)], c(
    upload_call(out, PUB_DB_TEMP), list_call, delete_call(501), rename_call(503, PUB_DB), list_call,
    upload_call(out, PUB_MAN_TEMP), list_call, delete_call(502), rename_call(504, PUB_MAN), list_call))
  expect_setequal(gh$names(), c(PUB_DB, PUB_MAN))
  expect_true(same_file(gh$path(PUB_DB), file.path(out, PUB_DB)))
  expect_true(same_file(gh$path(PUB_MAN), file.path(out, PUB_MAN)))
  expect_false(dir.exists(file.path(out, "publish")))
})

test_that("the release is created when there is none, and only then", {
  gh <- local_fake_gh(released = FALSE)
  out <- local_out()
  expect_identical(publish(out, target = "abc123")$status, 0L)
  expect_match(writes(gh$calls())[1], "^release create current --repo o/r --target abc123 --title r-base ")
  expect_setequal(gh$names(), c(PUB_DB, PUB_MAN))

  gh <- local_fake_gh(old_release(), statuses = rep("403", 10L))
  r <- publish(local_out())
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, "HTTP 403")
})

test_that("a release with no assets yet gets both files with nothing deleted", {
  gh <- local_fake_gh()
  out <- local_out()
  expect_identical(publish(out)$status, 0L)
  expect_identical(writes(gh$calls()), c(
    upload_call(out, PUB_DB_TEMP), rename_call(501, PUB_DB),
    upload_call(out, PUB_MAN_TEMP), rename_call(502, PUB_MAN)))
})

test_that("a database with fewer releases than the published one never replaces it", {
  gh <- local_fake_gh(old_release(146L))
  summary <- withr::local_tempfile()
  r <- publish(local_out(40L), summary_path = summary)
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, "40 releases")
  expect_match(r$log, "146")
  expect_true(any(grepl("146", readLines(summary))))

  local_fake_gh(old_release(3L))
  expect_identical(publish(local_out(4L))$status, 0L)
})

test_that("a published manifest that cannot be fetched or read stops the publish; an absent one does not", {
  gh <- local_fake_gh(old_release(), fail = "download")
  r <- publish(local_out())
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, "manifest.json")

  for (text in c("not json", "{}", '{"tables": {"rbase_releases": "many"}}')) {
    gh <- local_fake_gh(list("r-base.db" = old_release()[[1]], "manifest.json" = text))
    expect_identical(publish(local_out())$status, 1L, label = text)
    expect_length(writes(gh$calls()), 0L)
  }

  gh <- local_fake_gh(old_release(146L)["r-base.db"])
  expect_identical(publish(local_out())$status, 0L)
  expect_setequal(gh$names(), c(PUB_DB, PUB_MAN))
})

test_that("an unchanged run swaps the manifest and leaves the database", {
  old <- old_release()
  gh <- local_fake_gh(old)
  out <- local_out(n = 3L, changed = FALSE, db_sha256 = file_sha256(old[["r-base.db"]]))
  expect_identical(publish(out)$status, 0L)
  expect_identical(writes(gh$calls()), c(upload_call(out, PUB_MAN_TEMP), delete_call(502),
                                         rename_call(503, PUB_MAN)))
  expect_identical(gh$id(PUB_DB), "501")
  expect_true(same_file(gh$path(PUB_MAN), file.path(out, PUB_MAN)))
})

test_that("a manifest that does not describe the published database is not published on its own", {
  gh <- local_fake_gh(old_release())
  r <- publish(local_out(changed = FALSE, db_sha256 = strrep("0", 64)))
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, "does not describe")

  gh <- local_fake_gh(released = FALSE)
  expect_identical(publish(local_out(changed = FALSE, db_sha256 = strrep("0", 64)))$status, 1L)
  expect_length(writes(gh$calls()), 0L)
})

test_that("a failed upload deletes nothing", {
  gh <- local_fake_gh(old_release(), fail = "upload")
  out <- local_out()
  r <- publish(out)
  expect_identical(r$status, 1L)
  expect_identical(writes(gh$calls()), upload_call(out, PUB_DB_TEMP))
  expect_equal(gh$id(PUB_DB), "501")
  expect_match(r$log, "r-base.db was not touched", fixed = TRUE)
})

test_that("an upload that does not match the local file deletes nothing", {
  gh <- local_fake_gh(old_release(), fail = "upload-short")
  out <- local_out()
  r <- publish(out)
  expect_identical(r$status, 1L)
  expect_identical(writes(gh$calls()), upload_call(out, PUB_DB_TEMP))
  expect_equal(gh$id(PUB_DB), "501")
  expect_match(r$log, "nothing was deleted", fixed = TRUE)
})

test_that("a failed rename after the delete leaves the upload on the release and gives the recovery command", {
  gh <- local_fake_gh(old_release(), fail = "PATCH")
  out <- local_out()
  summary <- withr::local_tempfile()
  r <- publish(out, summary_path = summary)
  expect_identical(r$status, 1L)
  # Upload, delete, then the rename tried three times; the manifest is not begun.
  expect_identical(writes(gh$calls()), c(upload_call(out, PUB_DB_TEMP), delete_call(501),
                                         rep(rename_call(503, PUB_DB), 3L)))
  expect_setequal(gh$names(), c(PUB_DB_TEMP, PUB_MAN))
  fix <- sprintf("gh api -X PATCH %s -f name=%s", asset_api(503), PUB_DB)
  expect_match(r$log, fix, fixed = TRUE)
  expect_true(any(grepl(fix, readLines(summary), fixed = TRUE)))
})

test_that("a rename reported as failed that the release shows as done is a finished swap", {
  gh <- local_fake_gh(old_release(), fail = "PATCH-lost")
  expect_identical(publish(local_out())$status, 0L)
  expect_setequal(gh$names(), c(PUB_DB, PUB_MAN))
})

test_that("a rename the release does not show gives the recovery command", {
  gh <- local_fake_gh(old_release(), fail = "PATCH-noop")
  r <- publish(local_out())
  expect_identical(r$status, 1L)
  expect_match(r$log, sprintf("gh api -X PATCH %s -f name=%s", asset_api(503), PUB_DB), fixed = TRUE)
})

test_that("a failed delete leaves the upload on the release and names both commands", {
  gh <- local_fake_gh(old_release(), fail = "DELETE")
  out <- local_out()
  r <- publish(out)
  expect_identical(r$status, 1L)
  expect_identical(writes(gh$calls()), c(upload_call(out, PUB_DB_TEMP), delete_call(501)))
  expect_match(r$log, paste("gh api -X DELETE", asset_api(501)), fixed = TRUE)
  expect_match(r$log, sprintf("gh api -X PATCH %s -f name=%s", asset_api(503), PUB_DB), fixed = TRUE)
})

test_that("an upload left beside its final asset is removed before the new upload", {
  gh <- local_fake_gh(c(old_release(), list("incoming-r-base.db.part" = "stale")))
  out <- local_out()
  expect_identical(publish(out)$status, 0L)
  expect_identical(writes(gh$calls())[1:4], c(
    delete_call(503), upload_call(out, PUB_DB_TEMP), delete_call(501), rename_call(504, PUB_DB)))
  expect_setequal(gh$names(), c(PUB_DB, PUB_MAN))
})

test_that("an upload left without its final asset stops the run before any write", {
  gh <- local_fake_gh(c(old_release()["manifest.json"], list("incoming-r-base.db.part" = "only copy")))
  r <- publish(local_out())
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, "Nothing was changed", fixed = TRUE)
  expect_match(r$log, sprintf("gh api -X PATCH %s -f name=%s", asset_api(502), PUB_DB), fixed = TRUE)
})

test_that("the run after an unfinished swap says so, though it read only the start of the history", {
  # Without r-base.db on the release that run starts over, with the 40 oldest releases.
  gh <- local_fake_gh(c(old_release(146L)["manifest.json"], list("incoming-r-base.db.part" = "only copy")))
  r <- publish(local_out(40L))
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, sprintf("gh api -X PATCH %s -f name=%s", asset_api(502), PUB_DB), fixed = TRUE)
  expect_false(grepl("40 releases", r$log, fixed = TRUE))
})

test_that("a half made upload left without its final asset is never offered as the file", {
  gh <- local_fake_gh(list("incoming-manifest.json.part" = "{"),
                      states = list("incoming-manifest.json.part" = "starter"))
  r <- publish(local_out())
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_false(grepl("-X PATCH", r$log, fixed = TRUE))
  expect_match(r$log, paste("gh api -X DELETE", asset_api(501)), fixed = TRUE)
})

test_that("a release whose assets cannot be listed is left alone", {
  gh <- local_fake_gh(old_release(), fail = "list")
  r <- publish(local_out())
  expect_identical(r$status, 1L)
  expect_length(writes(gh$calls()), 0L)
  expect_match(r$log, "could not list the release assets", fixed = TRUE)
})

test_that("a missing output file or repository stops the run before gh is called", {
  gh <- local_fake_gh(old_release())
  out <- local_out()
  expect_identical(with_log(publish_release(out, repo = "", pause = no_pause))$value, 1L)
  unlink(file.path(out, PUB_DB))
  r <- publish(out)
  expect_identical(r$status, 1L)
  expect_match(r$log, "r-base.db", fixed = TRUE)
  unlink(file.path(out, PUB_MAN))
  expect_match(publish(out)$log, "manifest.json", fixed = TRUE)
  expect_length(gh$calls(), 0L)
})

test_that("gh_cli passes each argument through intact and reports the exit status", {
  bin <- withr::local_tempdir()
  writeLines(c("#!/bin/sh", "for a in \"$@\"; do printf '%s\\n' \"$a\"; done",
               "exit ${FAKE_GH_STATUS:-0}"), file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  withr::local_path(bin, action = "prefix")
  args <- c("api", "--paginate", "repos/x/y/releases/1/assets?per_page=100", "--jq", PUBLISH_ASSET_JQ)
  r <- gh_cli(args)
  expect_identical(r$status, 0L)
  expect_identical(r$out, args)
  withr::local_envvar(FAKE_GH_STATUS = "3")
  expect_identical(gh_cli("x")$status, 3L)
})

test_that("the script exits 0 once both files are in place, and 1 when it stops", {
  gh <- local_fake_gh(old_release())
  out <- local_out()
  expect_identical(run_script("publish.R", out)$status, 0L)
  expect_true(same_file(gh$path(PUB_DB), file.path(out, PUB_DB)))

  local_fake_gh(list("incoming-r-base.db.part" = "only copy"))
  r <- run_script("publish.R", local_out())
  expect_identical(r$status, 1L)
  expect_match(r$output, sprintf("gh api -X PATCH %s -f name=%s", asset_api(501), PUB_DB), fixed = TRUE)
  expect_identical(run_script("publish.R", local_out(), repo = "")$status, 1L)
})
