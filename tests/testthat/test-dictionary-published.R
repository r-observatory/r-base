# data_dictionary in the r-base.db a run publishes. Only the first and the last test read the
# real dictionary.csv.

# Columns that only databases from earlier builds of this pipeline have. A run starts from
# the published one and keeps them, so they are described too.
NOT_IN_A_NEW_DATABASE <- paste0("rbase_dataset_contents.", c("frequency", "is_geometry", "n_empty"))

dictionary_rows <- function(text = "One row per release.") {
  data.frame(table_name = c("rbase_no_such_table", "rbase_releases"), column_name = "",
             description = text, unit = NA_character_, null_means = NA_character_,
             source = NA_character_, stringsAsFactors = FALSE)
}

# One run of a day over `release`, with what it printed.
dictionary_day <- function(io, release, dictionary) {
  io$dictionary <- dictionary
  log <- capture.output(res <- run_day(io, release))
  list(changed = res$changed, lines = grep("data_dictionary", log, value = TRUE))
}

test_that("every published table and column is described", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  skip_if(!nzchar(rpkg_analyzer_bin()), "rpkg-analyzer is not installed")
  code <- list(base = "f <- function(x) x", stats = "sd <- function(x) x")
  io <- fake_io("4.6.2")
  dir <- withr::local_tempdir()
  io$download <- function(file) make_r_tarball(dir, "4.6.2", c("base", "stats"), r_code = code)
  io$analyzer <- analyze_release
  rows <- stream_dictionary(test_path("..", "..", "dictionary.csv"), "rbase_")
  io$dictionary <- function() rows
  out <- withr::local_tempdir()
  capture.output(suppressMessages(run_update(io, out)))

  con <- update_db(out)
  withr::defer(DBI::dbDisconnect(con))
  expect_equal(dictionary_problems(con, rows),
               sprintf("%s is described but not published", NOT_IN_A_NEW_DATABASE))
  published <- DBI::dbReadTable(con, "data_dictionary")
  name <- function(d) dictionary_name(d$table_name, d$column_name)
  expect_setequal(name(published), setdiff(name(rows), NOT_IN_A_NEW_DATABASE))
  expect_equal(published$description, rows$description[match(name(published), name(rows))])
})

test_that("a changed text goes out with the next database that is published, and starts none", {
  release <- withr::local_tempdir()
  # A database from before there was a dictionary.
  expect_equal(dictionary_day(fake_io("4.6.1"), release, NULL)$lines, character(0))
  expect_null(read_manifest_of(release)$tables$data_dictionary)

  # Nothing new in R: nothing is published, for a new text either.
  day <- dictionary_day(fake_io("4.6.1"), release, dictionary_rows)
  expect_false(day$changed)
  expect_equal(day$lines, character(0))
  expect_null(read_manifest_of(release)$tables$data_dictionary)

  # A new release of R: the text goes out with it, and the manifest counts it.
  day <- dictionary_day(fake_io(c("4.6.1", "4.6.2")), release, dictionary_rows)
  expect_true(day$changed)
  expect_equal(day$lines, "data_dictionary of r-base.db: 1 descriptions, written")
  expect_equal(query(release, "SELECT table_name, description FROM data_dictionary"),
               data.frame(table_name = "rbase_releases", description = "One row per release."))
  m <- read_manifest_of(release)
  expect_equal(m$tables$data_dictionary, 1L)
  expect_equal(m$db_sha256, file_sha256(file.path(release, "r-base.db")))

  # The next one finds the text as it is.
  day <- dictionary_day(fake_io(c("4.6.1", "4.6.2", "4.6.3")), release, dictionary_rows)
  expect_equal(day$lines, "data_dictionary of r-base.db: 1 descriptions, unchanged")
})

test_that("a dictionary that cannot be read is a warning, and the release is still read", {
  release <- withr::local_tempdir()
  day <- dictionary_day(fake_io("4.6.2"), release, function() stop("dictionary.csv has no rows"))
  expect_true(day$changed)
  expect_equal(day$lines, "::warning::data_dictionary not written: dictionary.csv has no rows")
  expect_equal(query(release, "SELECT COUNT(*) AS n FROM rbase_releases")$n, 1L)
})

test_that("a real run has a dictionary, and the daily job skips the tests of its text", {
  timeout <- getOption("timeout")
  withr::defer(options(timeout = timeout))
  expect_true(is.function(real_io()$dictionary))
  step <- function(file) {
    lines <- readLines(test_path("..", "..", ".github", "workflows", file))
    at <- grep("- name: Run unit tests", lines, fixed = TRUE)
    end <- grep("Rscript tests/testthat.R", lines, fixed = TRUE)
    paste(lines[at:min(end[end > at])], collapse = "\n")
  }
  expect_match(step("update.yml"), 'SKIP_DICTIONARY_TEST: "true"', fixed = TRUE)
  expect_no_match(step("test.yml"), 'SKIP_DICTIONARY_TEST: "', fixed = TRUE)
})

test_that("a real run finds this stream's file and the analyser's, and joins them by its prefix", {
  # It reads the real dictionary.csv, so the daily job skips it like the first test.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  timeout <- getOption("timeout")
  withr::defer(options(timeout = timeout))
  bin <- file.path(withr::local_tempdir(), "rpkg-analyzer")
  file.create(bin)
  utils::write.csv(data.frame(table_name = "functions", column_name = "loc", description = "Lines.",
                              unit = "", null_means = "", source = ""),
                   file.path(dirname(bin), "dictionary.csv"), row.names = FALSE)
  withr::local_envvar(RPKG_ANALYZER_BIN = bin)
  # The job runs update.R from the top of the repository.
  withr::local_dir(test_path("..", ".."))
  rows <- real_io()$dictionary()
  loc <- rows[rows$table_name == "rbase_functions" & rows$column_name %in% c("", "loc"), ]
  expect_equal(loc$column_name, c("", "loc"))
  expect_equal(loc$description[2], "Lines.")
})
