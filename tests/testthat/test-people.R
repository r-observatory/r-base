authors_text <- "Since mid-1997 there has been a core group with write access to the R
source, currently consisting of

John Chambers
Peter Dalgaard

plus Heiner Schwarte up to October 1999, Guido Masarotto up to June 2003,
Douglas Bates up to March 2024, and Tomas Kalibera up to March 2026.

Current R-core members can be contacted via email"

test_that("doc/AUTHORS gives current members, then former ones with the month they left", {
  got <- parse_authors_file(authors_text)
  expect_identical(got$name, c("John Chambers", "Peter Dalgaard", "Heiner Schwarte", "Guido Masarotto",
                               "Douglas Bates", "Tomas Kalibera"))
  expect_identical(got$status, rep(c("current", "former"), c(2, 4)))
  expect_identical(got$left, c(NA, NA, "1999-10", "2003-06", "2024-03", "2026-03"))
  expect_identical(got$family[3], "Schwarte")
})

test_that("a former member whose date wraps onto the next line is still read", {
  text <- "currently consisting of

John Chambers

plus Duncan Murdoch
up to September 2017, Douglas Bates up to March 2024,
and Tomas Kalibera up to March 2026.

Current R-core members"
  got <- parse_authors_file(text)
  expect_identical(got$name[-1], c("Duncan Murdoch", "Douglas Bates", "Tomas Kalibera"))
  expect_identical(got$left[-1], c("2017-09", "2024-03", "2026-03"))
})

test_that("Temple Lang stays together as a family name", {
  text <- "currently consisting of

Duncan Temple Lang

plus Tomas Kalibera up to March 2026.

Current R-core members"
  got <- parse_authors_file(text)
  expect_identical(got$given[1], "Duncan")
  expect_identical(got$family[1], "Temple Lang")
})

test_that("a change of wording in doc/AUTHORS stops the run instead of losing members", {
  expect_error(parse_authors_file("R Core is: everyone"), "doc/AUTHORS")
})

test_that("splines names its two authors, and R Core maintains it", {
  pk <- data.frame(package = "splines", r_version = "4.6.2",
                   author = "Douglas M. Bates <bates@stat.wisc.edu> and\n William N. Venables <Bill.Venables@csiro.au>",
                   maintainer = "R Core Team <do-use-Contact-address@r-project.org>", stringsAsFactors = FALSE)
  got <- package_authors(pk)
  expect_identical(paste(got$given, got$family), c("Douglas M. Bates", "William N. Venables", "R Core Team "))
  expect_identical(got$role, c("aut", "aut", "cre"))
})

test_that("R Core Team and contributors worldwide is one author, the team", {
  pk <- data.frame(package = "stats", r_version = "4.6.2",
                   author = "R Core Team and contributors worldwide",
                   maintainer = "R Core Team <do-use-Contact-address@r-project.org>", stringsAsFactors = FALSE)
  got <- package_authors(pk)
  expect_identical(got$given, c("R Core Team", "R Core Team"))
  expect_identical(got$role, c("aut", "cre"))
})

test_that("the file read line by line gives the same members as one string", {
  expect_identical(parse_authors_file(strsplit(authors_text, "\n", fixed = TRUE)[[1]]),
                   parse_authors_file(authors_text))
})

test_that("only each package's newest release gives authors, whatever else is passed", {
  maintainer <- "R Core Team <do-use-Contact-address@r-project.org>"
  pk <- data.frame(package = "splines",
                   r_version = c("4.6.2", "1.0", "4.5.0"),
                   author = c("Douglas M. Bates <bates@stat.wisc.edu> and\n William N. Venables <Bill.Venables@csiro.au>",
                              NA, "Old Person"),
                   maintainer = c(maintainer, NA, maintainer), stringsAsFactors = FALSE)
  got <- package_authors(pk)
  expect_identical(paste(got$given, got$family), c("Douglas M. Bates", "William N. Venables", "R Core Team "))
  expect_identical(got$role, c("aut", "aut", "cre"))
})
