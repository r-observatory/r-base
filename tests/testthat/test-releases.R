test_that("a CRAN folder listing gives each release tarball once", {
  html <- paste('<a href="R-0.49.tgz">', '<a href="R-0.50-a1.tgz">', '<a href="R-1.4.1.tgz">',
                '<a href="R-1.4.1-recommended.tgz">', '<a href="R-4.6.2.tar.gz">', '<a href="R-4.6.2.tar.gz.asc">')
  expect_identical(release_listing(html), data.frame(
    r_version = c("0.49", "0.50-a1", "1.4.1", "4.6.2"),
    tarball = c("R-0.49.tgz", "R-0.50-a1.tgz", "R-1.4.1.tgz", "R-4.6.2.tar.gz"), stringsAsFactors = FALSE))
  expect_identical(recommended_tarball(html, "1.4.1"), "R-1.4.1-recommended.tgz")
  expect_identical(recommended_tarball(html, "4.6.2"), NA_character_)
})

test_that("only what r-hub lists is a release, oldest first", {
  listing <- data.frame(r_version = c("4.6.2", "0.50-a1", "0.49", "4.10.0"),
                        tarball = c("R-4.6.2.tar.gz", "R-0.50-a1.tgz", "R-0.49.tgz", "R-4.10.0.tar.gz"),
                        stringsAsFactors = FALSE)
  rhub <- list(list(version = "0.49", date = "1997-04-23T00:00:00Z"),
               list(version = "4.6.2", date = "2026-10-29T07:13:00Z"),
               list(version = "4.10.0", date = "2030-04-01T00:00:00Z"))
  got <- r_releases(listing, rhub)
  expect_identical(got$r_version, c("0.49", "4.6.2", "4.10.0"))   # numeric, not text, order
  expect_identical(got$released, c("1997-04-23", "2026-10-29", "2030-04-01"))
  expect_identical(got$seq, 1:3)
})

test_that("an alpha name r-hub lists is left out, without an error", {
  listing <- data.frame(r_version = c("4.6.2", "0.50-a1", "0.49"),
                        tarball = c("R-4.6.2.tar.gz", "R-0.50-a1.tgz", "R-0.49.tgz"),
                        stringsAsFactors = FALSE)
  rhub <- list(list(version = "0.49", date = "1997-04-23T00:00:00Z"),
               list(version = "0.50-a1", date = "1997-06-01T00:00:00Z"),
               list(version = "4.6.2", date = "2026-10-29T07:13:00Z"))
  got <- expect_no_error(r_releases(listing, rhub))
  expect_identical(got$r_version, c("0.49", "4.6.2"))
  expect_identical(got$seq, 1:2)
})

test_that("a listing without recommended tarballs gives NA, in the documented column order", {
  listing <- data.frame(r_version = c("4.6.2", "0.49"), tarball = c("R-4.6.2.tar.gz", "R-0.49.tgz"),
                        stringsAsFactors = FALSE)
  rhub <- list(list(version = "0.49", date = "1997-04-23T00:00:00Z"),
               list(version = "4.6.2", date = "2026-10-29T07:13:00Z"))
  got <- r_releases(listing, rhub)
  expect_identical(names(got), c("r_version", "tarball", "recommended_tarball", "released", "seq"))
  expect_identical(got$recommended_tarball, c(NA_character_, NA_character_))
})

test_that("a listing's recommended tarballs are kept", {
  listing <- data.frame(r_version = c("4.6.2", "1.4.1"),
                        tarball = c("R-4.6.2.tar.gz", "R-1.4.1.tgz"),
                        recommended_tarball = c(NA, "R-1.4.1-recommended.tgz"),
                        stringsAsFactors = FALSE)
  rhub <- list(list(version = "1.4.1", date = "2001-12-19T00:00:00Z"),
               list(version = "4.6.2", date = "2026-10-29T07:13:00Z"))
  got <- r_releases(listing, rhub)
  expect_identical(got$r_version, c("1.4.1", "4.6.2"))
  expect_identical(got$recommended_tarball, c("R-1.4.1-recommended.tgz", NA_character_))
  expect_identical(names(got), c("r_version", "tarball", "recommended_tarball", "released", "seq"))
})

test_that("r-hub's short names (1.3) match the tarball's full name (1.3.0)", {
  listing <- data.frame(r_version = c("4.6.2", "1.3.0", "1.0.0"),
                        tarball = c("R-4.6.2.tar.gz", "R-1.3.0.tgz", "R-1.0.0.tgz"),
                        recommended_tarball = c(NA, "R-1.3.0-recommended.tgz", NA),
                        stringsAsFactors = FALSE)
  rhub <- list(list(version = "1.3", date = "2001-06-22T00:00:00Z"),
               list(version = "4.6.2", date = "2026-10-29T07:13:00Z"),
               list(version = "1.0", date = "2000-02-29T00:00:00Z"),
               list(version = "3.2.4-revised", date = "2016-03-16T00:00:00Z"))
  got <- r_releases(listing, rhub)
  expect_identical(got$r_version, c("1.0.0", "1.3.0", "4.6.2"))
  expect_identical(got$released, c("2000-02-29", "2001-06-22", "2026-10-29"))
  expect_identical(got$recommended_tarball, c(NA, "R-1.3.0-recommended.tgz", NA))
  expect_identical(got$seq, 1:3)
})
