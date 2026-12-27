test_that("a release gives its base packages, with R's version in place of @VERSION@", {
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", c("base", "stats", "translations"),
                       recommended = c(MASS = "7.3-66", Matrix = "1.7-5"))
  got <- read_tarball(tb, "4.6.2")
  expect_identical(sort(got$packages$package), c("base", "stats"))     # translations is not one of the 14
  expect_identical(got$packages$license[got$packages$package == "stats"], "Part of R 4.6.2")
  expect_identical(got$recommended, data.frame(r_version = "4.6.2", package = c("MASS", "Matrix"),
                                               version = c("7.3-66", "1.7-5"), stringsAsFactors = FALSE))
  expect_identical(got$attached, c("datasets", "utils", "grDevices", "graphics", "stats", "methods"))
})

test_that("recommended packages from a separate tarball, and from a VR bundle", {
  d <- withr::local_tempdir()
  tb <- make_r_tarball(d, "1.4.1", "base", recommended = c(VR = "7.0-3", survival = "2.6"),
                       separate_recommended = TRUE)
  got <- read_tarball(tb, "1.4.1", file.path(d, "R-1.4.1-recommended.tgz"))
  rec <- got$recommended[order(got$recommended$package, method = "radix"), ]
  expect_identical(rec$package, c("MASS", "class", "nnet", "spatial", "survival"))
  expect_identical(unique(rec$version[rec$package != "survival"]), "7.0-3")
})

test_that("a package's first release is the first R release that had it", {
  # Two releases, stats4 only in the second.
  t <- tarball_tables(list(
    read_tarball(make_r_tarball(withr::local_tempdir(), "1.0.0", "base"), "1.0.0"),
    read_tarball(make_r_tarball(withr::local_tempdir(), "2.0.0", c("base", "stats4")), "2.0.0")),
    data.frame(r_version = c("1.0.0", "2.0.0"), released = c("2000-02-29", "2004-10-04"),
               seq = 1:2, tarball = c("R-1.0.0.tgz", "R-2.0.0.tar.gz"), stringsAsFactors = FALSE))
  p <- t$rbase_packages[order(t$rbase_packages$name), ]
  expect_identical(p$first_r_version, c("1.0.0", "2.0.0"))
  expect_identical(p$current_r_version, c("2.0.0", "2.0.0"))
  expect_identical(p$attached, c(1L, 0L))   # base always, stats4 is not a default package
})

test_that("default packages come from another profile or base file when Common.R lacks them", {
  tb <- make_r_tarball(withr::local_tempdir(), "1.9.0", "base", defaults_in = "base/R/zzz.R")
  expect_identical(read_tarball(tb, "1.9.0")$attached,
                   c("datasets", "utils", "grDevices", "graphics", "stats", "methods"))
})

test_that("a release that sets no default packages attaches none", {
  tb <- make_r_tarball(withr::local_tempdir(), "1.4.1", "base", defaults_in = NULL)
  expect_identical(read_tarball(tb, "1.4.1")$attached, character())
})

test_that("a release with no DESCRIPTION still has the package, with NA fields", {
  tb <- make_r_tarball(withr::local_tempdir(), "0.49", character(), bare = "base",
                       defaults_in = NULL)
  got <- read_tarball(tb, "0.49")
  expect_identical(got$packages$package, "base")
  expect_identical(got$packages$r_version, "0.49")
  expect_true(is.na(got$packages$title))
  expect_identical(names(got$packages), PACKAGE_COLUMNS)
})

# Keep the first `share` of a file's bytes.
cut_file <- function(path, share) {
  bytes <- readBin(path, "raw", file.size(path))
  writeBin(bytes[seq_len(floor(length(bytes) * share))], path)
  path
}

test_that("a cut tarball, or a page in its place, is an error and not a small release", {
  for (share in c(0.3, 0.6, 0.9)) {
    tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", c("base", "stats"),
                         r_code = list(base = sprintf("f%d <- function(x) x", 1:2000)))
    expect_error(read_tarball(cut_file(tb, share), "4.6.2"), "could not read R-4.6.2.tar.gz", label = share)
  }
  page <- file.path(withr::local_tempdir(), "R-4.6.2.tar.gz")
  writeLines("<html><body>Service unavailable</body></html>", page)
  expect_error(read_tarball(page, "4.6.2"), "could not read R-4.6.2.tar.gz")
  file.create(page)
  expect_error(read_tarball(page, "4.6.2"), "could not read R-4.6.2.tar.gz")
})

test_that("a tarball that lists nothing, or no src/library/base, is an error", {
  dir <- withr::local_tempdir()
  empty <- file.path(dir, "R-4.6.2.tar.gz")
  con <- gzfile(empty, "wb")
  writeBin(raw(10240), con)
  close(con)
  expect_error(read_tarball(empty, "4.6.2"), "lists no files")
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", "stats")
  expect_error(read_tarball(tb, "4.6.2"), "no src/library/base")
})

test_that("a damaged recommended tarball is an error too", {
  d <- withr::local_tempdir()
  tb <- make_r_tarball(d, "1.4.1", "base", recommended = c(survival = "2.6"), separate_recommended = TRUE)
  rec <- file.path(d, "R-1.4.1-recommended.tgz")
  expect_identical(read_tarball(tb, "1.4.1", rec)$recommended$package, "survival")
  expect_error(read_tarball(tb, "1.4.1", cut_file(rec, 0.5)), "could not read R-1.4.1-recommended.tgz")
})

test_that("a warning while unpacking is an error", {
  tb <- make_r_tarball(withr::local_tempdir(), "4.6.2", "base")
  expect_error(extract_members(tb, "R-4.6.2/src/library/base/GONE", withr::local_tempdir()),
               "could not read R-4.6.2.tar.gz")
})

test_that("unversioned recommended links give no row beside the versioned files", {
  tb <- make_r_tarball(withr::local_tempdir(), "1.9.1", "base",
                       recommended = c(VR = "7.2-2", KernSmooth = "2.22-13"),
                       unversioned = c("VR", "KernSmooth"))
  got <- read_tarball(tb, "1.9.1")
  expect_identical(got$recommended$package, c("KernSmooth", "MASS", "class", "nnet", "spatial"))
  expect_false(anyNA(got$recommended$version))
})

test_that("the VR bundle's packages are marked in the recommended table", {
  d <- withr::local_tempdir()
  reads <- list(read_tarball(make_r_tarball(d, "1.9.1", "base",
                                            recommended = c(VR = "7.2-2", survival = "2.6")), "1.9.1"))
  expect_identical(reads[[1]]$bundled, c("MASS", "class", "nnet", "spatial"))
  t <- tarball_tables(reads, data.frame(r_version = "1.9.1", released = "2004-06-21", seq = 1L,
                                        tarball = "R-1.9.1.tgz", stringsAsFactors = FALSE))
  rec <- t$rbase_recommended[order(t$rbase_recommended$package, method = "radix"), ]
  expect_identical(rec$bundle, c("VR", "VR", "VR", "VR", NA))
  expect_identical(rec$package, c("MASS", "class", "nnet", "spatial", "survival"))
})

test_that("a Latin-1 byte in the fallback file neither warns nor loses the default packages", {
  tb <- make_r_tarball(withr::local_tempdir(), "1.9.0", "base", defaults_in = "base/R/zzz.R",
                       latin1 = TRUE)
  expect_no_warning(got <- read_tarball(tb, "1.9.0"))
  expect_identical(got$attached, c("datasets", "utils", "grDevices", "graphics", "stats", "methods"))
})

test_that("default packages are read in each form Common.R has used", {
  attached <- function(version, lines) {
    read_tarball(make_r_tarball(withr::local_tempdir(), version, "base", common_lines = lines),
                 version)$attached
  }
  # R 1.7.1: one line, then a commented-out one that must be ignored.
  expect_identical(attached("1.7.1", c(
    "local({dp <- as.vector(Sys.getenv(\"R_DEFAULT_PACKAGES\"))",
    "       if(identical(dp, \"\")) # marginally faster to do this",
    "           dp <- c(\"ts\", \"nls\", \"modreg\", \"mva\", \"ctest\", \"methods\")",
    "#           dp <- c(\"methods\", \"ctest\")",
    "       options(defaultPackages = dp)})")),
    c("ts", "nls", "modreg", "mva", "ctest", "methods"))
  # R 1.9.1: one line.
  expect_identical(attached("1.9.1", c(
    "local({dp <- as.vector(Sys.getenv(\"R_DEFAULT_PACKAGES\"))",
    "       if(identical(dp, \"\")) # marginally faster to do methods last",
    "           dp <- c(\"utils\", \"graphics\", \"stats\", \"methods\")",
    "       else if(identical(dp, \"NULL\")) dp <- character(0)",
    "       options(defaultPackages = dp)})")),
    c("utils", "graphics", "stats", "methods"))
  # R 2.0.0: over two lines.
  expect_identical(attached("2.0.0", c(
    "local({dp <- as.vector(Sys.getenv(\"R_DEFAULT_PACKAGES\"))",
    "       if(identical(dp, \"\")) # marginally faster to do methods last",
    "           dp <- c(\"datasets\", \"utils\", \"grDevices\", \"graphics\",",
    "                   \"stats\", \"methods\")",
    "       options(defaultPackages = dp)})")),
    c("datasets", "utils", "grDevices", "graphics", "stats", "methods"))
  # R 1.5.1: no dp; require() calls.
  expect_identical(attached("1.5.1", c(
    ".First.sys <- function() {",
    "    for(pkg in getOption(\"defaultPackages\")) require(pkg, quietly = TRUE)",
    "    require(\"ctest\", quietly = TRUE)",
    "}")),
    "ctest")
})

test_that("a release's AUTHORS gives its members of R Core, and stops when it cannot", {
  dir <- withr::local_tempdir()
  core_of <- function(core) read_core(make_r_tarball(dir, "4.6.2", "base", core = core))
  expect_identical(core_of(c("Ana Alder", "Ben Birch")), c("Ana Alder", "Ben Birch"))
  expect_error(core_of(NA), "currently consisting of")
  expect_error(core_of(NULL), "no AUTHORS")
})
