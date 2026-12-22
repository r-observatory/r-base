# Datasets kept as R scripts (data/iris.R): run in a process of their own, saved, and read by
# the analyser.

# A folder of data scripts, named list(file = lines), and what running them gives: the objects
# saved for each script, by name, and why each could not be run (NA when it could).
run_scripts <- function(scripts, ...) {
  dir <- withr::local_tempdir()
  files <- file.path(dir, names(scripts))
  for (i in seq_along(files)) writeLines(scripts[[i]], files[i])
  out <- withr::local_tempdir()
  why <- run_data_scripts(files, out, ...)
  made <- lapply(stats::setNames(data_script_ids(files), names(scripts)), function(id) {
    path <- file.path(out, paste0(id, ".rda"))
    env <- new.env()
    if (file.exists(path)) load(path, env)
    mget(ls(env, all.names = TRUE), env)
  })
  list(why = stats::setNames(why, names(scripts)), made = made)
}

# A release whose package datasets has these files in data/ and man/.
datasets_tarball <- function(version, files, env = parent.frame()) {
  names(files) <- file.path("src/library/datasets", names(files))
  tarball_of(version, files, env = env)
}
DATASET_RD <- function(name, title) {
  c(sprintf("\\name{%s}", name), sprintf("\\alias{%s}", name), "\\docType{data}",
    sprintf("\\title{%s}", title), "\\description{x}")
}
rows_of <- function(got) {
  d <- got$datasets
  rownames(d) <- d$name
  d
}
# measure_data_scripts() as if there were none: the rows as the analyser gives them.
LEAVE_SCRIPTS <- function(datasets, ...) list(datasets = datasets, not_run = character())
RAN_IN <- paste("values from running the script in R", getRversion())

test_that("a script runs as data() runs it: in data/, in an environment of its own", {
  got <- run_scripts(list(
    "one.R" = c("n <- 3", "one <- data.frame(x = 1:n)", "rm(n)"),
    "two.r" = "two <- ts(exists('one', inherits = FALSE), start = 1990)",
    "side.R" = "side <- read.csv('side.txt')$a",
    "side.txt" = c("a", "7")))
  expect_identical(got$made[["one.R"]], list(one = data.frame(x = 1:3)))
  expect_identical(got$made[["two.r"]], list(two = stats::ts(FALSE, start = 1990)))
  expect_identical(got$made[["side.R"]], list(side = 7L))
  expect_identical(unname(got$why[1:3]), rep(NA_character_, 3))
})

test_that("a script that cannot be run says why, and the others keep their objects", {
  got <- run_scripts(list(
    "a.R" = "a <- 1", "old.R" = "old _ 1", "gone.R" = c("gone <- 1", "gone <- no_such_function(gone)"),
    "none.R" = "# nothing", "quits.R" = "quit(status = 0)", "z.R" = "z <- 2"))
  expect_identical(names(which(!is.na(got$why))), c("old.R", "gone.R", "none.R", "quits.R"))
  expect_match(got$why[["old.R"]], "1:5: unexpected")
  expect_match(got$why[["gone.R"]], "no_such_function")
  expect_identical(got$why[["none.R"]], "it makes no object")
  expect_identical(got$why[["quits.R"]], "R stopped while running it")
  expect_false(any(grepl("\n", got$why)))
  expect_identical(got$made[["a.R"]], list(a = 1))
  expect_identical(got$made[["z.R"]], list(z = 2))
  for (f in c("old.R", "gone.R", "none.R", "quits.R")) expect_length(got$made[[f]], 0L)
})

test_that("objects are saved in format 2, which their fingerprints rest on", {
  # Saved in format 3, factor(1:10) and R's own dataset sleep hold the same values, and the
  # analyser gives them another fingerprint.
  dir <- withr::local_tempdir()
  writeLines("a <- factor(1:10)", file.path(dir, "a.R"))
  out <- withr::local_tempdir()
  expect_identical(run_data_scripts(file.path(dir, "a.R"), out), NA_character_)
  con <- gzfile(file.path(out, "0001.rda"), "rb")
  withr::defer(close(con))
  expect_identical(rawToChar(readBin(con, "raw", 5L)), "RDX2\n")
})

test_that("a script whose objects cannot be saved was not run", {
  dir <- withr::local_tempdir()
  writeLines("a <- 1", file.path(dir, "a.R"))
  out <- withr::local_tempdir()
  dir.create(file.path(out, "0001.rda", "in the way"), recursive = TRUE)
  expect_identical(run_data_scripts(file.path(dir, "a.R"), out), "its objects could not be saved")
})

test_that("a script that does not end is stopped, and those after it still run", {
  got <- run_scripts(list("hangs.R" = "repeat Sys.sleep(1)", "z.R" = "z <- 2"), seconds = 30L)
  expect_identical(got$why[["hangs.R"]], "it took more than 30 seconds")
  expect_identical(got$why[["z.R"]], NA_character_)
  expect_identical(got$made[["z.R"]], list(z = 2))
})

test_that("a script sees no token, no user's files and no datasets of the R that runs it", {
  withr::local_envvar(GH_TOKEN = "secret", GITHUB_TOKEN = "secret", GITHUB_PAT = "secret", MY_KEY = "secret")
  got <- run_scripts(list(
    "env.R" = "env <- Sys.getenv()[['HOME']]; vars <- as.list(Sys.getenv())",
    "irises.R" = "irises <- iris"))$made
  expect_false("secret" %in% unlist(got[["env.R"]]$vars))
  expect_false(any(c("GH_TOKEN", "GITHUB_TOKEN", "GITHUB_PAT", "MY_KEY") %in% names(got[["env.R"]]$vars)))
  expect_false(identical(got[["env.R"]]$env, Sys.getenv("HOME")))
  expect_length(got[["irises.R"]], 0L)
})

test_that("factor levels do not depend on the locale of the run", {
  withr::local_envvar(LC_ALL = "en_US.UTF-8")
  got <- run_scripts(list("f.R" = "f <- factor(c('b', 'B', 'a', 'A'))"))$made
  expect_identical(levels(got[["f.R"]]$f), c("A", "B", "a", "b"))
})

test_that("when R itself does not start, that is an error and no script's fault", {
  .local_global(".rscript", function() "/nonexistent/Rscript")
  expect_error(run_scripts(list("a.R" = "a <- 1")), "R could not be started")
})

test_that("a script's dataset has its rows and columns, and stays R's own file", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  code <- "iris <- data.frame(Length = c(5.1, 4.9, NA), Species = factor(c('a', 'b', 'a')))"
  tb <- datasets_tarball("4.6.2", list(
    "data/iris.R" = code,
    "data/rock.tab" = c("area peri", "1 2", "3 4"), "man/iris.Rd" = DATASET_RD("iris", "Irises")))
  got <- rows_of(analyze_release(tb, "4.6.2"))
  expect_setequal(got$name, c("iris", "rock"))
  iris <- got["iris", ]
  expect_identical(c(iris$nrow, iris$ncol, iris$n_missing_total), c(3L, 2L, 1L))
  expect_identical(iris$class, "data.frame")
  expect_true(nzchar(iris$content_fp))
  expect_identical(jsonlite::fromJSON(iris$columns)$name, c("Length", "Species"))
  # The file is R's, not the copy the analyser read.
  expect_identical(iris[c("package", "file", "format", "origin_dir", "title")],
                   data.frame(package = "datasets", file = "data/iris.R", format = "script",
                              origin_dir = "data", title = "Irises", row.names = "iris"))
  expect_identical(iris$compressed_bytes, nchar(code) + 1L)
  expect_identical(c(iris$compression, iris$format_version), c(NA_character_, NA_character_))
  expect_identical(iris$confidence, "exact")
  expect_identical(iris$notes, RAN_IN)
  expect_identical(got["rock", "notes"], "text: column types inferred")
})

test_that("the package's other rows do not change when its scripts are run", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  files <- list("data/iris.R" = "iris <- data.frame(x = 1:3)", "data/rock.tab" = c("area peri", "1 2"),
                "R/a.R" = "a <- function() 1")
  with_scripts <- analyze_release(datasets_tarball("4.6.2", files), "4.6.2")
  .local_global("measure_data_scripts", LEAVE_SCRIPTS)
  without <- analyze_release(datasets_tarball("4.6.2", files), "4.6.2")
  for (t in setdiff(names(without), c("datasets", "read_state"))) expect_identical(with_scripts[[t]], without[[t]], label = t)
  expect_identical(jsonlite::fromJSON(with_scripts$summary$data_files), c("iris.R", "rock.tab"))
  rock <- function(got) { d <- rows_of(got)["rock", ]; d[!is.na(d)] }
  expect_identical(rock(with_scripts), rock(without))
})

test_that("a package without data scripts is read once, and no R is started for it", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  .local_global(".rscript", function() stop("R was started"))
  got <- analyze_release(datasets_tarball("4.6.2", list("data/rock.tab" = c("area peri", "1 2"))), "4.6.2")
  expect_identical(got$read_state$outcome, "ok")
  expect_identical(got$datasets$name, "rock")
})

test_that("a script gives one dataset per object, and none for itself unless it makes one", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- datasets_tarball("4.6.2", list(
    "data/state.R" = c("state.name <- c('Ohio', 'Utah')", "state.x77 <- matrix(1:4, 2)"),
    "data/stackloss.R" = c("stackloss <- data.frame(a = 1:2)", "stack.x <- as.matrix(stackloss)"),
    "data/stack.x.R" = "stack.x <- data.frame(own = 1:5)",
    "man/state.Rd" = DATASET_RD("state.name", "US States")))
  got <- rows_of(analyze_release(tb, "4.6.2"))
  expect_setequal(got$name, c("stack.x", "stackloss", "state.name", "state.x77"))
  expect_identical(got["state.name", "title"], "US States")
  expect_identical(got[c("state.name", "state.x77"), "file"], rep("data/state.R", 2))
  # As data(stack.x) does, the file named after a dataset is the one that gives it.
  expect_identical(got["stack.x", c("file", "nrow")], data.frame(file = "data/stack.x.R", nrow = 5L, row.names = "stack.x"))
})

test_that("a script that cannot be run leaves its dataset as it was, and is named in one line", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- datasets_tarball("1.0.0", list("data/old.R" = "old _ 1", "data/gone.R" = "gone <- no_such_function()",
                                       "data/ok.R" = "ok <- 1:3"))
  said <- capture_messages(got <- analyze_release(tb, "1.0.0"))
  expect_length(said, 1L)
  expect_match(said, "^R 1.0.0: .*datasets data/gone.R \\(.*no_such_function.*\\); datasets data/old.R \\(.*unexpected.*\\)\n$")
  expect_identical(got$read_state$outcome, "ok")
  got <- rows_of(got)
  expect_setequal(got$name, c("gone", "ok", "old"))
  expect_identical(got["old", "notes"], "R script data (requires R)")
  expect_identical(got["old", "confidence"], "needs_r")
  expect_true(is.na(got["old", "content_fp"]))
  expect_identical(got["ok", "length"], 3L)
  # Also when no script of the package ran.
  tb <- datasets_tarball("1.0.1", list("data/old.R" = "old _ 1"))
  expect_message(got <- analyze_release(tb, "1.0.1"), "datasets data/old.R")
  expect_identical(c(got$datasets$name, got$datasets$confidence), c("old", "needs_r"))
})

test_that("a long reason is cut in the log", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  tb <- datasets_tarball("1.0.0", list("data/a.R" = "stop(strrep('x', 25000L))", "data/b.R" = "stop('short')"))
  said <- capture_messages(analyze_release(tb, "1.0.0"))
  expect_length(said, 1L)
  expect_lt(nchar(said), 500L)
  expect_match(said, "data/a.R \\(x{100,}\\.\\.\\.\\); datasets data/b.R \\(short\\)")
})

test_that("a script whose saved objects the analyser cannot read keeps its row, and is named", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  real <- analyze_with_binary
  .local_global("analyze_with_binary", function(dir, ...) {
    saved <- file.path(dir, "data", "0001.rda")
    if (file.exists(saved)) writeBin(readBin(saved, "raw", 40L), saved)
    real(dir, ...)
  })
  tb <- datasets_tarball("4.6.2", list("data/big.R" = "big <- 1:3", "data/ok.R" = "ok <- 1:3"))
  expect_message(got <- rows_of(analyze_release(tb, "4.6.2")), "datasets data/big.R \\(.+\\)")
  expect_setequal(got$name, c("big", "ok"))
  expect_identical(got["big", "notes"], "R script data (requires R)")
  expect_identical(got["ok", "notes"], RAN_IN)
})

test_that("a failure of the analyser on the saved objects is a failure on the package", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  real <- analyze_with_binary
  calls <- new.env()
  .local_global("analyze_with_binary", function(...) {
    if (length(ls(calls))) stop("rpkg-analyzer exited 1")
    assign("first", TRUE, envir = calls)
    real(...)
  })
  tb <- datasets_tarball("4.6.2", list("data/a.R" = "a <- 1"))
  got <- analyze_release(tb, "4.6.2")
  expect_identical(got$read_state$outcome, "datasets: rpkg-analyzer exited 1")
  expect_identical(nrow(got$summary), 0L)
})

test_that("the same script in two releases has one content, whose labels are part of it", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  con <- open_or_init_db(withr::local_tempfile(fileext = ".db"))
  withr::defer(DBI::dbDisconnect(con))
  .ensure_dataset_tables(con)
  ensure_update_tables(con)
  same <- list("data/a.R" = "a <- data.frame(x = 1:3, f = factor(c('u', 'v', 'u'), levels = c('u', 'v', 'w')))",
               "data/s.R" = "s <- ts(1:24, start = 1990, frequency = 12)")
  write <- function(version, files) {
    a <- suppressMessages(analyze_release(datasets_tarball(version, files), version))
    write_code_rows(con, a, version)
  }
  write("4.4.0", same)
  # Beside other datasets, which give the frame of records other columns and types.
  write("4.5.0", c(same, list("data/b.R" = "b <- c(1.5, 2.5)", "data/t.tab" = c("p q", "1 z"))))
  write("4.6.0", list("data/a.R" = sub("'w'", "'y'", same[[1]], fixed = TRUE),
                      "data/s.R" = sub("1990", "1991", same[[2]], fixed = TRUE)))
  got <- DBI::dbGetQuery(con, "SELECT name, version, content_id, format, notes FROM rbase_dataset_versions
                               WHERE name IN ('a', 's') ORDER BY name, version")
  expect_false(anyNA(got$content_id))
  for (n in c("a", "s")) {
    id <- got$content_id[got$name == n]
    expect_identical(id[1], id[2], label = n)
    expect_false(id[2] == id[3], label = n)
  }
  expect_identical(unique(got$format), "script")
  expect_identical(unique(got$notes), RAN_IN)
  expect_identical(DBI::dbGetQuery(con, "SELECT name FROM rbase_datasets ORDER BY name")$name, c("a", "s"))
})

test_that("reading a release again gives its script datasets their contents", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  con <- open_or_init_db(withr::local_tempfile(fileext = ".db"))
  withr::defer(DBI::dbDisconnect(con))
  .ensure_dataset_tables(con)
  ensure_update_tables(con)
  tb <- datasets_tarball("4.6.2", list("data/state.R" = "state.abb <- 'OH'", "data/iris.R" = "iris <- data.frame(x = 1)"))
  # As the releases were read before scripts were run: one row for each script.
  local({
    .local_global("measure_data_scripts", LEAVE_SCRIPTS)
    capture.output(write_code_rows(con, analyze_release(tb, "4.6.2"), "4.6.2"))
  })
  names_in <- function(table) DBI::dbGetQuery(con, sprintf("SELECT name FROM %s ORDER BY name", table))$name
  expect_identical(names_in("rbase_dataset_versions"), c("iris", "state"))
  clear_code_rows(con, "4.6.2")
  write_code_rows(con, analyze_release(tb, "4.6.2"), "4.6.2")
  expect_identical(names_in("rbase_dataset_versions"), c("iris", "state.abb"))
  expect_identical(names_in("rbase_datasets"), c("iris", "state.abb"))
  expect_identical(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM rbase_datasets WHERE current_content_id IS NULL")$n, 0L)
})
