# A fake gh on PATH that keeps a release in a directory and logs every call. Copied
# from bioconductor-metadata's test-publish.R, with the status line, downloads and
# creating the release added.

PUB_REPO <- "o/r"
PUB_DB   <- "r-base.db"
PUB_MAN  <- "manifest.json"
PUB_DB_TEMP  <- "incoming-r-base.db.part"
PUB_MAN_TEMP <- "incoming-manifest.json.part"

# The fake release: assets/<id> holds an asset's bytes and names/<id> its name; it is
# there when the file `released` is. `statuses` holds what the release's address
# answers, one line a call ("403", or "none" for no answer at all), then 200 or 404.
# An operation listed in `fail` exits 1: "release", "list", "download", "upload",
# "DELETE", "PATCH". "download-short" gives cut files, "upload-short" stores other
# bytes and exits 0, "PATCH-noop" exits 0 without renaming, "PATCH-lost" renames and
# exits 1.
FAKE_GH <- c(
  "#!/bin/sh",
  "d=\"$FAKE_GH_DIR\"",
  "printf '%s\\n' \"$*\" >> \"$d/calls.log\"",
  "fails() { [ -f \"$d/fail\" ] && grep -qx \"$1\" \"$d/fail\"; }",
  "taken() { cat \"$d\"/names/* 2>/dev/null | grep -qx \"$1\"; }",
  "sha() {",
  "  if command -v sha256sum >/dev/null 2>&1; then sha256sum \"$1\" | cut -d' ' -f1",
  "  else shasum -a 256 \"$1\" | cut -d' ' -f1; fi",
  "}",
  "case \"$1 $2\" in",
  "  'api -i')",
  "    s=\"\"",
  "    if [ -s \"$d/statuses\" ]; then",
  "      s=$(head -1 \"$d/statuses\"); sed 1d \"$d/statuses\" > \"$d/s\"; mv \"$d/s\" \"$d/statuses\"",
  "    elif [ -f \"$d/released\" ]; then s=200; else s=404; fi",
  "    if [ \"$s\" = none ]; then echo 'dial tcp: i/o timeout' >&2; exit 1; fi",
  "    printf 'HTTP/2.0 %s Whatever\\r\\nX-Header: 404\\r\\n\\r\\n{}\\n' \"$s\"",
  "    [ \"$s\" = 200 ]; exit ;;",
  "  'api repos/'*'/releases/tags/current')",
  "    if fails release || [ ! -f \"$d/released\" ]; then exit 1; fi",
  "    echo 77; exit 0 ;;",
  "  'api --paginate')",
  "    if fails list; then exit 1; fi",
  "    for f in \"$d\"/assets/*; do",
  "      [ -f \"$f\" ] || continue",
  "      id=$(basename \"$f\")",
  "      printf '%s\\t%s\\t%s\\t%s\\tsha256:%s\\n' \"$id\" \"$(cat \"$d/names/$id\")\" \\",
  "        \"$(wc -c < \"$f\" | tr -d ' ')\" \"$(cat \"$d/states/$id\")\" \"$(sha \"$f\")\"",
  "    done",
  "    exit 0 ;;",
  "  'release create')",
  "    if [ -f \"$d/released\" ]; then exit 1; fi",
  "    touch \"$d/released\"; exit 0 ;;",
  "  'release download')",
  "    [ \"$4 $5\" = \"--repo $FAKE_GH_REPO\" ] || exit 1",
  "    if fails download; then exit 1; fi",
  "    for f in \"$d\"/names/*; do",
  "      if [ \"$(cat \"$f\")\" = \"$7\" ]; then",
  "        if fails download-short; then echo cut > \"$9/$7\"; else cp \"$d/assets/$(basename \"$f\")\" \"$9/$7\"; fi",
  "        exit 0",
  "      fi",
  "    done",
  "    exit 1 ;;",
  "  'release upload')",
  "    [ \"$5 $6\" = \"--repo $FAKE_GH_REPO\" ] || exit 1",
  "    if fails upload; then exit 1; fi",
  "    name=$(basename \"$4\")",
  "    if taken \"$name\"; then exit 1; fi",
  "    id=$(cat \"$d/next_id\"); echo $((id + 1)) > \"$d/next_id\"",
  "    if fails upload-short; then echo cut > \"$d/assets/$id\"; else cp \"$4\" \"$d/assets/$id\"; fi",
  "    printf '%s\\n' \"$name\" > \"$d/names/$id\"; echo uploaded > \"$d/states/$id\"",
  "    exit 0 ;;",
  "  'api -X')",
  "    id=$(basename \"$4\")",
  "    [ -f \"$d/assets/$id\" ] || exit 1",
  "    if [ \"$3\" = DELETE ]; then",
  "      if fails DELETE; then exit 1; fi",
  "      rm \"$d/assets/$id\" \"$d/names/$id\" \"$d/states/$id\"; exit 0",
  "    fi",
  "    if [ \"$3\" = PATCH ]; then",
  "      if fails PATCH; then exit 1; fi",
  "      if fails PATCH-noop; then exit 0; fi",
  "      new=${6#name=}",
  "      if taken \"$new\"; then exit 1; fi",
  "      printf '%s\\n' \"$new\" > \"$d/names/$id\"",
  "      if fails PATCH-lost; then exit 1; fi",
  "      exit 0",
  "    fi ;;",
  "esac",
  "echo \"fake gh: unexpected call: $*\" >&2",
  "exit 2")

# Puts the fake gh on PATH over a release holding `assets` (name = the path of a file
# to hold, or the text itself), ids from 501 in the order given. `states` overrides
# an asset's "uploaded". `released = FALSE` is a repository with no release.
local_fake_gh <- function(assets = list(), fail = character(0), states = list(),
                          statuses = character(0), released = TRUE, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  bin <- file.path(dir, "bin")
  for (sub in c("bin", "assets", "names", "states")) dir.create(file.path(dir, sub))
  writeLines(FAKE_GH, file.path(bin, "gh"))
  Sys.chmod(file.path(bin, "gh"), "0755")
  id <- 500L
  for (n in names(assets)) {
    id <- id + 1L
    to <- file.path(dir, "assets", id)
    if (file.exists(assets[[n]])) file.copy(assets[[n]], to) else writeBin(charToRaw(assets[[n]]), to)
    writeLines(n, file.path(dir, "names", id))
    writeLines(states[[n]] %||% "uploaded", file.path(dir, "states", id))
  }
  writeLines(as.character(id + 1L), file.path(dir, "next_id"))
  if (released) file.create(file.path(dir, "released"))
  writeLines(statuses, file.path(dir, "statuses"))
  if (length(fail) > 0L) writeLines(fail, file.path(dir, "fail"))
  file.create(file.path(dir, "calls.log"))
  withr::local_envvar(FAKE_GH_DIR = dir, FAKE_GH_REPO = PUB_REPO, .local_envir = env)
  withr::local_path(bin, action = "prefix", .local_envir = env)
  ids <- function() list.files(file.path(dir, "assets"))
  name_of <- function(i) vapply(i, function(x) readLines(file.path(dir, "names", x)), "")
  path <- function(name) { i <- ids(); file.path(dir, "assets", i[name_of(i) == name]) }
  list(
    calls = function() readLines(file.path(dir, "calls.log")),
    names = function() unname(name_of(ids())),
    id = function(name) basename(path(name)),
    path = path,
    text = function(name) rawToChar(readBin(path(name), "raw", file.size(path(name)))))
}

no_pause <- function(n) invisible(NULL)

# The calls to gh that change the release.
writes <- function(calls) grep("^release (upload|create) | -X (DELETE|PATCH) ", calls, value = TRUE)

# The messages of `expr` as one string, and its value.
with_log <- function(expr) {
  log <- new.env()
  log$text <- character(0)
  value <- withCallingHandlers(expr, message = function(m) {
    log$text <- c(log$text, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  list(value = value, log = paste(log$text, collapse = ""))
}

# A database holding `n` releases, written to `path`.
release_db <- function(path, n) {
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE rbase_releases (r_version TEXT NOT NULL PRIMARY KEY)")
  if (n > 0L) DBI::dbAppendTable(con, "rbase_releases", data.frame(r_version = paste0("1.", seq_len(n))))
  path
}

# A script as the workflow runs it, from the repository root.
run_script <- function(script, out, repo = PUB_REPO, env = character()) {
  root <- normalizePath(test_path("..", ".."))
  withr::local_dir(root)
  withr::local_envvar(c(GH_REPO = repo, GITHUB_STEP_SUMMARY = "", env))
  res <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"),
                                  c(file.path("scripts", script), shQuote(out)),
                                  stdout = TRUE, stderr = TRUE))
  list(status = attr(res, "status") %||% 0L, output = paste(res, collapse = "\n"))
}
