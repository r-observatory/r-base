test_that("a base package is analysed with R's version as its own", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", "stats", r_code = list(stats = "lm2 <- function(x) x + 1"))
  got <- analyze_release(tb, "4.6.2")
  expect_identical(got$summary$package, "stats")
  expect_identical(got$summary$version, "4.6.2")
  expect_true("lm2" %in% got$functions$name)
})

test_that("base's own folder holds the interpreter's code", {
  src <- withr::local_tempdir()
  dir.create(file.path(src, "src/library/base/R"), recursive = TRUE)
  dir.create(file.path(src, "src/main"), recursive = TRUE)
  writeLines(c("Package: base", "Version: @VERSION@"), file.path(src, "src/library/base/DESCRIPTION.in"))
  writeLines("int f(void) { return 1; }", file.path(src, "src/main/eval.c"))
  d <- package_dir(src, "base", "4.6.2")
  expect_true(file.exists(file.path(d, "src/main/eval.c")))
  expect_identical(unname(read.dcf(file.path(d, "DESCRIPTION"))[1, "Version"]), "4.6.2")
})

test_that("a release gets one summary row per package it holds, and an ok read state", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", c("stats", "utils"),
                       r_code = list(stats = "a <- function(x) x", utils = "b <- function() 1"))
  got <- analyze_release(tb, "4.6.2", released = "2026-06-01")
  expect_setequal(got$summary$package, c("stats", "utils"))
  expect_identical(unique(got$summary$released), "2026-06-01")
  expect_identical(got$read_state$r_version, "4.6.2")
  expect_identical(got$read_state$outcome, "ok")
  expect_identical(nrow(got$churn), 0L)
  expect_true(all(c("package", "version", "field", "value", "value_truncated") %in%
                    names(got$description_fields)))
})

test_that("a package the analyzer cannot read is named in the read state and has no rows", {
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", "stats",
                       r_code = list(stats = "a <- function(x) x"))
  # A PATH without the analyzer, but with the tools tar needs to read a .tar.gz.
  tools_dir <- withr::local_tempdir()
  for (tool in c("tar", "gzip")) file.symlink(Sys.which(tool), file.path(tools_dir, tool))
  withr::local_envvar(RPKG_ANALYZER_BIN = "/nonexistent/rpkg-analyzer", PATH = tools_dir)
  got <- analyze_release(tb, "4.6.2")
  expect_identical(nrow(got$summary), 0L)
  expect_match(got$read_state$outcome, "^stats: .*was not found")
})

test_that("a package with no DESCRIPTION still gets a version", {
  src <- withr::local_tempdir()
  dir.create(file.path(src, "src/library/base/R"), recursive = TRUE)
  d <- package_dir(src, "base", "0.49")
  expect_identical(unname(read.dcf(file.path(d, "DESCRIPTION"))[1, c("Package", "Version")]),
                   c("base", "0.49"))
})

test_that("the read state is written once per release and replaced on a rewrite", {
  con <- open_or_init_db(withr::local_tempfile(fileext = ".db"))
  withr::defer(DBI::dbDisconnect(con))
  state <- data.frame(r_version = "4.6.2", read_at = "2026-12-17T00:00:00Z",
                      analyzer_version = "0.5.2", outcome = "ok", stringsAsFactors = FALSE)
  write_read_state(con, state)
  state$outcome <- "stats: rpkg-analyzer exited 1"
  write_read_state(con, state)
  got <- DBI::dbGetQuery(con, "SELECT * FROM rbase_read_state")
  expect_identical(nrow(got), 1L)
  expect_identical(got$outcome, "stats: rpkg-analyzer exited 1")
})

test_that("a release's tables write to the store, with an empty release notes table", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", "stats",
                       r_code = list(stats = "a <- function(x) x"))
  got <- analyze_release(tb, "4.6.2")
  con <- open_or_init_db(withr::local_tempfile(fileext = ".db"))
  withr::defer(DBI::dbDisconnect(con))
  upsert_versions(con, got$summary, got$churn, got$api, got$functions, got$edges,
                  keys = got$summary[, c("package", "version")], latest_pkgs = "stats",
                  description_df = got$description_fields,
                  analyzer_version = got$summary$analyzer_version)
  count <- function(t) DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) n FROM %s", t))$n
  expect_identical(count("rbase_code_summary"), 1L)
  expect_gt(count("rbase_functions"), 0L)
  expect_identical(count("rbase_api_history"), 1L)
  expect_identical(count("rbase_release_notes"), 0L)
})

test_that("n_exports is unknown without a NAMESPACE and counted with one", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", c("stats", "utils"),
                       r_code = list(stats = "a <- function(x) x", utils = "b <- function() 1; c2 <- function() 2"))
  # A NAMESPACE that exports two names, added to utils.
  stage <- withr::local_tempdir()
  utils::untar(tb, exdir = stage)
  writeLines(c("export(b)", "export(c2)"), file.path(stage, "R-4.6.2/src/library/utils/NAMESPACE"))
  out <- file.path(withr::local_tempdir(), "R-4.6.2.tar.gz")
  withr::with_dir(stage, utils::tar(out, "R-4.6.2", compression = "gzip", tar = "internal"))
  got <- analyze_release(out, "4.6.2")
  n <- stats::setNames(got$api$n_exports, got$api$package)
  expect_type(got$api$n_exports, "integer")
  expect_identical(n[["stats"]], NA_integer_)
  expect_identical(n[["utils"]], 2L)
})

test_that("a file that is not a tarball stops with a message naming it", {
  bad <- file.path(withr::local_tempdir(), "R-4.6.2.tar.gz")
  writeLines("this is not a tarball", bad)
  expect_error(suppressWarnings(analyze_release(bad, "4.6.2")), "R-4.6.2.tar.gz")
  expect_error(suppressWarnings(analyze_release(bad, "4.6.2")), "could not read")
})
