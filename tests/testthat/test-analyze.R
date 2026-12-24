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

RD <- c("\\name{abline}", "\\alias{abline}", "\\title{Lines}", "\\examples{", "abline()", "}")
offered_of <- function(got, package) jsonlite::fromJSON(got$offered$names[got$offered$package == package])

test_that("a release says what each package offers", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  got <- analyze_release(tarball_of("4.6.2", list(
    "src/main/names.c" = TINY_NAMES_C, "src/library/base/R/a.R" = c("a <- function() 1", "b <- a", "T <- TRUE"),
    "src/library/utils/R/u.R" = c("u <- function() 1", "h <- 2"), "src/library/utils/NAMESPACE" = "export(u)")), "4.6.2")
  expect_identical(got$read_state$outcome, "ok")
  expect_setequal(offered_of(got, "base"), c("T", "a", "b", "max"))
  expect_identical(offered_of(got, "utils"), "u")
})

test_that("R code in files with no extension is read, and stored under the names R gave them", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  # 0.60.0 and the 0.61s, whose help is Rd.
  got <- analyze_release(tarball_of("0.60.0", list(
    "src/main/names.c" = TINY_NAMES_C, "src/library/base/R/abline" = c("abline <-", "function(a) {", "  a", "}"),
    "src/library/base/R/lower.tri" = "lower.tri <- function(x) x", "src/library/base/man/abline.Rd" = RD)), "0.60.0")
  expect_identical(got$read_state$outcome, "ok")
  expect_identical(got$functions$name, c("abline", "lower.tri"))
  expect_identical(got$functions$file, c("R/abline", "R/lower.tri"))
  expect_identical(got$summary$loc_r, 5L)
  expect_identical(got$summary$n_help_topics, 1L)
})

test_that("0.49's funs/ is read as R code, and its help, which is no Rd, is unknown", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  got <- analyze_release(tarball_of("0.49", list(
    "src/main/names.c" = TINY_NAMES_C, "src/library/base/funs/abline" = "abline <- function(a) a",
    "src/library/base/man/abline" = c("TITLE(abline @@ Lines)", "ALIAS(abline)", "EXAMPLES(", "abline()", ")"))), "0.49")
  expect_identical(got$read_state$outcome, "ok")
  expect_identical(got$functions$file, "funs/abline")
  expect_identical(got$summary$loc_r, 1L)
  expect_identical(got$summary$files_r, 1L)
  expect_identical(offered_of(got, "base"), c("abline", "max"))
  for (col in HELP_COLS) expect_true(is.na(got$summary[[col]]), label = col)
})

test_that("other files beside R code keep their names, and a package without help has none", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  got <- analyze_release(tarball_of("1.5.1", list(
    "src/library/methods/R/a.R" = "a <- function() 1", "src/library/methods/R/Makefile.win" = "all: x")), "1.5.1")
  expect_identical(got$read_state$outcome, "ok")
  expect_identical(got$functions$file, "R/a.R")
  expect_identical(got$summary$n_help_topics, 0L)
})

test_that("a package whose R code the analyser did not see has failed, and is no zero", {
  outcome <- function(code, summary) {
    stub <- file.path(withr::local_tempdir(), "stub.sh")
    writeLines(c("#!/bin/sh", sprintf("echo '{\"rec\":\"summary\",%s}'", summary)), stub)
    Sys.chmod(stub, "0755")
    withr::local_envvar(RPKG_ANALYZER_BIN = stub)
    got <- analyze_release(tarball_of("4.6.2", list("src/library/stats/R/a.R" = code)), "4.6.2")
    list(outcome = got$read_state$outcome, rows = nrow(got$summary))
  }
  expect_identical(outcome("x <- 1", '"loc_r":0'),
                   list(outcome = "stats: rpkg-analyzer counted no lines in its R code", rows = 0L))
  expect_identical(outcome("a <- function() 1", '"loc_r":1'),
                   list(outcome = "stats: rpkg-analyzer found no function in its R code", rows = 0L))
  expect_identical(outcome("x <- 1", '"loc_r":1')$outcome, "ok")
  expect_identical(outcome("", '"loc_r":0')$outcome, "ok")
  expect_match(outcome("a <- function( {", '"loc_r":1')$outcome, "^stats: could not read R/a.R: ")
})

test_that("a package with a pattern the analyser cannot read has failed, and its pattern is named", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  read <- function(...) {
    tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", c("stats", "utils"),
                         r_code = list(stats = c("ttb <- function(x) x", "hid <- function() 1"),
                                       utils = "b <- function() 1"),
                         namespace = list(stats = c(...), utils = "export(b)"))
    analyze_release(tb, "4.6.2")
  }
  got <- read("export(hid)", 'exportPattern("\\\\btt")')
  expect_identical(got$read_state$outcome,
                   'stats: rpkg-analyzer cannot say what the NAMESPACE exports, with exportPattern("\\\\btt")')
  for (table in c("summary", "functions", "api", "offered")) {
    expect_identical(unique(got[[table]]$package), "utils", label = table)
  }
  # The analyser does not say which of several patterns it could not read.
  expect_match(read('exportPattern("^a", "^(t)\\\\1")')$read_state$outcome, 'exportPattern("^a", "^(t)\\\\1")', fixed = TRUE)
  # R takes "" for a pattern, and the pipeline does not list it.
  expect_identical(read('exportPattern("")')$read_state$outcome,
                   "stats: rpkg-analyzer cannot say what the NAMESPACE exports")
  # When export() lists every name the code defines, the pattern leaves nothing open.
  got <- read("export(hid, ttb)", 'exportPattern("\\\\btt")')
  expect_identical(got$read_state$outcome, "ok")
  expect_identical(got$api$n_exports[got$api$package == "stats"], 2L)
})

# What rpkg-analyzer returns for a package: R functions flagged as exported or not, compiled
# ones unflagged, and the summary columns split on that flag.
fake_metrics <- function(names, exported = character(), loc = seq_along(names),
                         n_params = seq_along(names) - 1L, compiled = character()) {
  n <- length(names)
  m <- length(compiled)
  fns <- data.frame(lang = c(rep("r", n), rep("c", m)), name = c(names, compiled),
                    exported = c(names %in% exported, rep(NA, m)), file = rep("R/code.R", n + m),
                    line = rep(1L, n + m), loc = c(as.integer(loc), rep(7L, m)),
                    n_params = c(as.integer(n_params), rep(NA_integer_, m)),
                    cyclocomp = c(rep(1L, n), rep(NA_integer_, m)), stringsAsFactors = FALSE)
  structure(list(analyzer_version = "0.5.3", n_fns_r = n, n_fns_r_exported = sum(names %in% exported),
                 n_fns_r_not_exported = sum(!names %in% exported), n_internal = n,
                 n_exports = NA),
            functions = fns)
}

# .package_rows() for a package whose folder has the given NAMESPACE, or none.
rows_for <- function(metrics, namespace = NULL) {
  dir <- withr::local_tempdir()
  if (!is.null(namespace)) writeLines(namespace, file.path(dir, "NAMESPACE"))
  .package_rows(metrics, "p", "4.6.2", NA_character_, dir)
}

exported_names <- function(rows) rows$functions$name[rows$functions$exported %in% TRUE]

test_that("a package with no NAMESPACE exports every R function, and compiled ones stay NA", {
  got <- rows_for(fake_metrics(c("a", ".b", "c"), loc = c(1, 2, 9), n_params = c(0, 1, 5), compiled = "do_a"))
  expect_identical(got$functions$exported, c(TRUE, TRUE, TRUE, NA))
  s <- got$summary
  expect_identical(s$n_fns_r_exported, 3L)
  expect_identical(s$n_fns_r_not_exported, 0L)
  expect_identical(s$loc_per_fn_exported_mean, 4)
  expect_identical(s$loc_per_fn_exported_median, 2)
  expect_identical(s$loc_per_fn_internal_mean, NA_real_)
  expect_identical(s$loc_per_fn_internal_median, NA_real_)
  expect_identical(s$npars_exported_mean, 2)
  expect_identical(s$npars_exported_median, 1)
  expect_identical(s$n_internal, 0L)
  expect_identical(s$n_exports, NA_integer_)
  expect_identical(got$api$n_exports, NA_integer_)
})

test_that("with a NAMESPACE the flags and the figures split by them are the analyser's own", {
  # Figures no rule would give, so that a figure worked out here again would show.
  metrics <- fake_metrics(c("a", "tk1", "b"), exported = "b", compiled = "do_a")
  metrics[EXPORT_SPLIT_COLS] <- as.list(101:108)
  got <- rows_for(metrics, c("export(a)", 'exportPattern("^tk")'))
  expect_identical(got$functions$exported, c(FALSE, FALSE, TRUE, NA))
  expect_identical(got$summary[EXPORT_SPLIT_COLS], stats::setNames(as.list(101:108), EXPORT_SPLIT_COLS))
})

test_that("n_internal counts the names of the R functions that are not exported, pattern or not", {
  # 99 stands for the analyser's own count, which is made in two ways.
  internal <- function(names, exported, namespace) {
    metrics <- fake_metrics(names, exported = exported, compiled = "do_a")
    metrics$n_internal <- 99L
    rows_for(metrics, namespace)$summary$n_internal
  }
  # b is defined twice, once for each platform, and is one name.
  for (namespace in c("export(a)", 'exportPattern("^a")')) {
    expect_identical(internal(c("a", "b", "b", "d"), "a", namespace), 2L)
    expect_identical(internal("a", "a", namespace), 0L)
    expect_identical(internal(character(), character(), namespace), 0L)
  }
  expect_identical(internal(c("a", "b"), character(), NULL), 0L)
})

test_that("n_internal is unknown, not 0, when the functions or their flags are", {
  metrics <- fake_metrics(c("a", "b"), exported = "a")
  attr(metrics, "functions") <- NULL
  expect_identical(rows_for(metrics, "export(a)")$summary$n_internal, NA_integer_)
  metrics <- fake_metrics(c("a", "b", "d"), exported = "a")
  attr(metrics, "functions")$exported[2] <- NA
  expect_identical(rows_for(metrics, "export(a)")$summary$n_internal, NA_integer_)
})

test_that("n_exports is the analyser's count in both tables, and unknown without a NAMESPACE", {
  metrics <- fake_metrics(c("tkadd", "hidden"), exported = "tkadd")
  metrics$n_exports <- 138L
  got <- rows_for(metrics, 'exportPattern("^tk")')
  expect_identical(got$api$n_exports, 138L)
  expect_identical(got$summary$n_exports, 138L)
  got <- rows_for(metrics)
  expect_identical(got$api$n_exports, NA_integer_)
  expect_identical(got$summary$n_exports, NA_integer_)
})

test_that("the analyser knows what a pattern exports, which it does since 0.5.3", {
  skip_if(!nzchar(Sys.getenv("RPKG_ANALYZER_BIN")))
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "R"))
  writeLines(c("Package: p", "Version: 1.0"), file.path(dir, "DESCRIPTION"))
  writeLines(c("export(a, 'q')", 'exportPattern("^\\\\.T", "^tk[[:alnum:]]*($|<-)")'), file.path(dir, "NAMESPACE"))
  writeLines(c("a <- function(x) x", "q <- function() 1", ".Tcl <- function(x, y) {", "  x + y", "}",
               "tkadd <-", "  function() 1", "`tkvalue<-` <- function(x, value) x",
               "xT <- function(z) z", "tk.x <- function() {", "  1", "  2", "}",
               ".TkRoot <- 'no function'", "hidden <- 'nor this'"),
             file.path(dir, "R", "code.R"))
  metrics <- analyze_with_binary(dir, kind = ANALYZER_INPUT_KIND)
  got <- .package_rows(metrics, "p", "1.0", NA_character_, dir)
  expect_identical(exported_names(got), c("a", "q", ".Tcl", "tkadd", "tkvalue<-"))
  s <- got$summary
  expect_identical(s$n_fns_r_exported, 5L)
  expect_identical(s$n_fns_r_not_exported, 2L)
  expect_equal(s$loc_per_fn_exported_mean, 7 / 5)
  expect_equal(s$loc_per_fn_internal_median, 2.5)
  expect_equal(s$npars_exported_mean, 1)
  expect_identical(s$n_internal, 2L)
  # .TkRoot is exported too, as R exports every name a pattern matches.
  expect_identical(s$n_exports, 6L)
  expect_identical(s$n_exports, length(read_r_code(dir, "p")$offered))
  # The same figures when the names are listed, one of them twice.
  writeLines(c("export(a, q, .Tcl, tkadd, 'tkvalue<-')", "export(.TkRoot, a)"), file.path(dir, "NAMESPACE"))
  listed <- .package_rows(analyze_with_binary(dir, kind = ANALYZER_INPUT_KIND), "p", "1.0", NA_character_, dir)
  same <- c(EXPORT_SPLIT_COLS, "n_internal", "n_exports")
  expect_equal(listed$summary[same], s[same])
})
