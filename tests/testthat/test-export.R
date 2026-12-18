# tests/testthat/test-export.R: tests for scripts/export.R

# ---------------------------------------------------------------------------
# Shared fixtures (rebuilt in each test for self-sufficiency)
# ---------------------------------------------------------------------------

.make_summary <- function() {
  data.frame(
    package        = c("pkgA", "pkgA", "pkgB"),
    version        = c("1.0",  "1.1",  "2.0"),
    date           = c("2024-01-01", "2024-06-01", "2024-03-01"),
    loc_r          = c(100L, 120L, 50L),
    has_tests      = c(TRUE, TRUE, FALSE),           # logical column
    lang_breakdown = c('{"R":100}', '{"R":120}', '{"R":50}'),  # JSON text
    stringsAsFactors = FALSE
  )
}

.make_churn <- function() {
  data.frame(
    package = c("pkgA",    "pkgA",       "pkgB"),
    version = c("1.1",     "1.1",        "2.0"),
    file    = c("R/foo.R", "data/x.rda", "R/bar.R"),
    added   = c(10L,       NA_integer_,  5L),   # NA for binary file
    deleted = c(2L,        NA_integer_,  1L),
    stringsAsFactors = FALSE
  )
}

.make_api <- function() {
  data.frame(
    package         = c("pkgA",    "pkgA",    "pkgB"),
    version         = c("1.0",     "1.1",     "2.0"),
    exports_added   = c('["foo"]', '["bar"]', '["baz"]'),
    exports_removed = c('[]',      '[]',      '[]'),
    n_exports       = c(1L, 2L, 1L),
    stringsAsFactors = FALSE
  )
}

# ---------------------------------------------------------------------------
# export_metrics: basic correctness
# ---------------------------------------------------------------------------

test_that("export_metrics writes a valid SQLite file with three tables", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  expect_true(file.exists(tmp))

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tables <- DBI::dbListTables(con)
  expect_true("rbase_code_summary" %in% tables)
  expect_true("rbase_code_churn"   %in% tables)
  expect_true("rbase_api_history"  %in% tables)
})

test_that("export_metrics row counts match input data.frames", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_summary")$n, 3)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_churn")$n, 3)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_api_history")$n, 3)
})

test_that("logical column is stored as 0/1 integer", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  row_a <- DBI::dbGetQuery(con,
    "SELECT has_tests FROM rbase_code_summary WHERE package='pkgA' AND version='1.0'")
  row_b <- DBI::dbGetQuery(con,
    "SELECT has_tests FROM rbase_code_summary WHERE package='pkgB' AND version='2.0'")

  expect_equal(row_a$has_tests, 1L)
  expect_equal(row_b$has_tests, 0L)
})

test_that("JSON text column is preserved as-is", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  row <- DBI::dbGetQuery(con,
    "SELECT lang_breakdown FROM rbase_code_summary WHERE package='pkgA' AND version='1.0'")
  expect_equal(row$lang_breakdown, '{"R":100}')
})

test_that("NA values in churn added/deleted are preserved", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  row <- DBI::dbGetQuery(con,
    "SELECT added, deleted FROM rbase_code_churn WHERE file='data/x.rda'")
  expect_true(is.na(row$added))
  expect_true(is.na(row$deleted))
})

# ---------------------------------------------------------------------------
# export_metrics: indexes
# ---------------------------------------------------------------------------

test_that("indexes exist on all three tables", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  idx <- DBI::dbGetQuery(con,
    "SELECT name FROM sqlite_master WHERE type='index'")$name

  expect_true(any(grepl("summary", idx)))
  expect_true(any(grepl("churn",   idx)))
  expect_true(any(grepl("api",     idx)))
})

test_that("churn table keeps only the (package, version) index", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  export_metrics(tmp, .make_summary(), .make_churn(), .make_api())

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  idx <- DBI::dbGetQuery(con,
    "SELECT name FROM sqlite_master WHERE type='index' AND tbl_name='rbase_code_churn'")$name

  # The (package) index is gone: the (package, version) one serves both lookups.
  expect_identical(idx, "idx_churn_pkg_ver")
})

# ---------------------------------------------------------------------------
# export_metrics: empty data.frames
# ---------------------------------------------------------------------------

test_that("empty summary_df creates rbase_code_summary with package and version columns", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  empty_summary <- data.frame(package = character(0), version = character(0),
                               stringsAsFactors = FALSE)
  export_metrics(tmp, empty_summary, .empty_churn(), .empty_api())

  expect_true(file.exists(tmp))

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  expect_true("rbase_code_summary" %in% DBI::dbListTables(con))
  cols <- DBI::dbListFields(con, "rbase_code_summary")
  expect_true("package" %in% cols)
  expect_true("version" %in% cols)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_summary")$n, 0)
})

# ---------------------------------------------------------------------------
# export_metrics: overwrites existing file
# ---------------------------------------------------------------------------

test_that("export_metrics replaces an existing file cleanly", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  writeLines("not a sqlite file", tmp)  # corrupt placeholder

  summary_df <- data.frame(package = "pkgA", version = "1.0",
                            stringsAsFactors = FALSE)
  expect_no_error(
    export_metrics(tmp, summary_df, .empty_churn(), .empty_api()))

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_true("rbase_code_summary" %in% DBI::dbListTables(con))
})

# ---------------------------------------------------------------------------
# write_manifest
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# metrics_fingerprint
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# open_or_init_db
# ---------------------------------------------------------------------------

test_that("open_or_init_db creates DB with the fixed-schema tables", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  tables <- DBI::dbListTables(con)
  expect_true("rbase_code_churn"       %in% tables)
  expect_true("rbase_api_history"      %in% tables)
  expect_true("rbase_read_state"       %in% tables)
  expect_true("rbase_description_fields" %in% tables)
  expect_true("rbase_release_notes"    %in% tables)
  # rbase_code_summary is created lazily by the first write
  expect_false("rbase_code_summary" %in% tables)

  # indexes on churn
  idx <- DBI::dbGetQuery(con,
    "SELECT name FROM sqlite_master WHERE type='index' AND tbl_name='rbase_code_churn'")$name
  # The (package) index is gone: the (package, version) one serves both lookups.
  expect_identical(idx, "idx_churn_pkg_ver")
})

test_that("open_or_init_db on existing DB is idempotent and returns a valid connection", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con1 <- open_or_init_db(tmp)
  DBI::dbDisconnect(con1)

  con2 <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con2), add = TRUE)

  expect_true(DBI::dbIsValid(con2))
  tables <- DBI::dbListTables(con2)
  # The path a downloaded release takes: a database from an earlier run has to
  # come back holding the tables added since.
  expect_true("rbase_read_state" %in% tables)
})

# ---------------------------------------------------------------------------
# db_analyzed_state
# ---------------------------------------------------------------------------

test_that("db_analyzed_state returns empty frame when rbase_code_summary absent", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  result <- db_analyzed_state(con)
  expect_equal(nrow(result), 0L)
  expect_true("package" %in% names(result))
  expect_true("version" %in% names(result))
})

test_that("db_analyzed_state returns one row per package with latest version", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # Write a summary with two packages, two versions each.
  # latest_release_date is set only on the last row per package (as
  # add_cross_version_metrics does).
  df <- data.frame(
    package             = c("pkgA", "pkgA", "pkgB", "pkgB"),
    version             = c("1.0",  "1.1",  "2.0",  "2.1"),
    released            = c("2024-01-01", "2024-06-01", "2024-02-01", "2024-07-01"),
    latest_release_date = c(NA_character_, "2024-06-01",
                            NA_character_, "2024-07-01"),
    stringsAsFactors = FALSE
  )
  DBI::dbWriteTable(con, "rbase_code_summary", df, row.names = FALSE)

  result <- db_analyzed_state(con)
  result <- result[order(result$package), ]
  rownames(result) <- NULL

  expect_equal(nrow(result), 2L)
  expect_equal(result$package, c("pkgA", "pkgB"))
  expect_equal(result$version, c("1.1", "2.1"))
})

# ---------------------------------------------------------------------------
# upsert_versions
# ---------------------------------------------------------------------------

test_that("upsert_versions inserts rows into a fresh DB", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  .write_rows(con, .make_summary(), .make_churn(), .make_api())

  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_summary")$n, 3L)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_churn")$n, 3L)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_api_history")$n, 3L)
})

test_that("upsert_versions delete-then-insert: re-analyzing a package leaves no duplicate rows", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # First upsert: pkgA at versions 1.0 and 1.1, pkgB at 2.0.
  .write_rows(con, .make_summary(), .make_churn(), .make_api())

  # Re-analyze pkgA only (same rows -- simulates re-analysis returning same data).
  pkgA_summary <- .make_summary()[.make_summary()$package == "pkgA", ]
  pkgA_churn   <- .make_churn()[.make_churn()$package   == "pkgA", ]
  pkgA_api     <- .make_api()[.make_api()$package       == "pkgA", ]
  .write_rows(con, pkgA_summary, pkgA_churn, pkgA_api)

  # Total row counts must be the same as after the first upsert.
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_summary")$n, 3L)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_code_churn")$n, 3L)
  expect_equal(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_api_history")$n, 3L)
})

test_that("upsert_versions handles schema growth via ALTER TABLE", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # First upsert: minimal schema with new_metric column.
  df1 <- data.frame(package = "pkgA", version = "1.0",
                    new_metric = NA_integer_, stringsAsFactors = FALSE)
  .write_rows(con, df1, .empty_churn(), .empty_api())

  cols_after_first <- DBI::dbListFields(con, "rbase_code_summary")
  expect_true("new_metric" %in% cols_after_first)

  # Second upsert: adds a new column not in the existing schema.
  df2 <- data.frame(package = "pkgB", version = "2.0",
                    new_metric = 42L, extra_col = "hello",
                    stringsAsFactors = FALSE)
  expect_no_error(.write_rows(con, df2, .empty_churn(), .empty_api()))

  cols_after_second <- DBI::dbListFields(con, "rbase_code_summary")
  expect_true("extra_col" %in% cols_after_second)

  # pkgB has the new column value.
  row_b <- DBI::dbGetQuery(con,
    "SELECT extra_col FROM rbase_code_summary WHERE package = 'pkgB'")
  expect_equal(row_b$extra_col, "hello")

  # pkgA's row still present with NA for the new column.
  row_a <- DBI::dbGetQuery(con,
    "SELECT extra_col FROM rbase_code_summary WHERE package = 'pkgA'")
  expect_true(is.na(row_a$extra_col))
})

test_that("upsert_versions coerces logical columns to 0/1 integer", {
  tmp <- tempfile(fileext = ".db")
  on.exit(unlink(tmp), add = TRUE)

  con <- open_or_init_db(tmp)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  df <- data.frame(package = "pkgA", version = "1.0",
                   flag = TRUE, stringsAsFactors = FALSE)
  .write_rows(con, df, .empty_churn(), .empty_api())

  row <- DBI::dbGetQuery(con, "SELECT flag FROM rbase_code_summary")
  expect_equal(row$flag, 1L)
})

# ---------------------------------------------------------------------------
# db_fingerprint
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# record_changed_packages / read_changed_packages
# ---------------------------------------------------------------------------

test_that("repository-only zeros stay zeros on the git input", {
  # A Bioconductor branch is the repository, so a 0 there is a real absence.
  expect_false(exists(".null_repository_only_columns"))
  path <- withr::local_tempfile(fileext = ".db")
  con <- open_or_init_db(path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .write_rows(con, data.frame(package = "p", version = "3.23", ci_present = 0L,
                               has_pkgdown = 0L, stringsAsFactors = FALSE),
               churn_df = .empty_churn(), api_df = .empty_api())
  got <- DBI::dbGetQuery(con, "SELECT ci_present, has_pkgdown FROM rbase_code_summary")
  expect_identical(got$ci_present, 0L)
  expect_identical(got$has_pkgdown, 0L)
})

# ---------------------------------------------------------------------------
# Failure verdict columns and the standing over-cap list
# ---------------------------------------------------------------------------

