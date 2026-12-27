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

test_that("the addresses in the lists of old releases are no part of a name", {
  text <- "currently consisting of

John Chambers\t\t<jc@example.org>

plus Heiner Schwarte <hs@example.org> up to October 1999
and Guido Masarotto <gm@example.org> up to June 2003."
  got <- parse_authors_file(text)
  expect_identical(got$name, c("John Chambers", "Heiner Schwarte", "Guido Masarotto"))
  expect_identical(got$left, c(NA, "1999-10", "2003-06"))
})

listed_releases <- data.frame(r_version = c("0.60.0", "1.2.0", "4.6.2", "4.10.0"),
                              released = c("1997-12-04T00:00:00Z", "2000-12-15T00:00:00Z",
                                           "2026-10-29T00:00:00Z", "2030-01-01T00:00:00Z"))
some_lists <- data.frame(name = c("Ana Alder", "Ben Birch", "Cy Cedar"),
                         first_release = c("0.60.0", "1.2.0", "0.60.0"),
                         last_release = c("4.6.2", "4.6.2", "1.2.0"))
no_lists <- data.frame(r_version = character(), name = character())
listed_as <- function(name, status, listed) {
  members <- people_frame(name, status, ifelse(status == "former", "2031-01", NA))
  members_listed(members, some_lists, listed, listed_releases)
}

test_that("a member has the first release that lists them, and a former one the last", {
  got <- listed_as(c("Ana Alder", "Ben Birch", "Cy Cedar"), c("current", "former", "former"), no_lists)
  expect_identical(got$first_r_version, c("0.60.0", "1.2.0", "0.60.0"))
  expect_identical(got$first_released, listed_releases$released[c(1, 2, 1)])
  expect_identical(got$last_r_version, c(NA, "4.6.2", "1.2.0"))
  expect_identical(got$last_released, listed_releases$released[c(NA, 3, 2)])
  expect_identical(got$on_first_list, c(1L, 0L, 1L))
})

test_that("the releases read since the file was made count too, by number and not as text", {
  listed <- data.frame(r_version = c("4.10.0", "4.10.0", "4.6.2"), name = c("Ben Birch", "Di Date", "Di Date"))
  got <- listed_as(c("Ben Birch", "Di Date"), c("former", "current"), listed)
  expect_identical(got$first_r_version, c("1.2.0", "4.6.2"))
  expect_identical(got$last_r_version, c("4.10.0", NA))
})

test_that("a member whom no release lists yet has no release", {
  got <- listed_as("Eve Elm", "current", no_lists)
  expect_identical(got$first_r_version, NA_character_)
  expect_identical(got$first_released, NA_character_)
  expect_identical(got$on_first_list, 0L)
})

test_that("the file of the lists up to R 4.6.2 names each member once", {
  a <- core_lists("../../data/core-lists.tsv")
  expect_identical(names(a), c("name", "first_release", "last_release"))
  expect_false(anyDuplicated(a$name) > 0)
  expect_true(all(numeric_version(a$first_release) <= numeric_version(a$last_release)))
  expect_identical(as.character(min(numeric_version(a$first_release))), FIRST_CORE_LIST)
})

test_that("someone is a member from the first release that lists them, or their first commit if that is earlier", {
  members <- listed_as(c("Ana Alder", "Ben Birch", "Cy Cedar", "Eve Elm", "Flo Fir"), rep("current", 5), no_lists)
  members$left[3] <- "2001-05"
  first_commits <- data.frame(name = c("Ana Alder", "Ben Birch", "Eve Elm"),
                              date = c("1999-01-01T00:00:00Z", "2000-10-10T09:00:00Z", "2030-02-02T00:00:00Z"))
  expect_identical(core_terms(members, first_commits),
                   data.frame(name = members$name, from = c("", "2000-10-10", "", "2030-02-02", NA),
                              left = c(NA, NA, "2001-05", NA, NA)))
})
