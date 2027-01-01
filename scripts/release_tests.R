# R's own tests in a release: how many scripts, their lines, the calls in them that check something,
# and the files with the output that is expected. The scripts are only parsed. Nothing here runs them.

# The folder tests/ of R, or that of one of its packages.
TESTS_FOLDER <- "^(src/library/([^/]+)/)?tests/"
# The scripts lie in the folder itself. Those in folders below it are for other tests to use: small
# packages to install, and what programs in C call. R makes its .Rin files into scripts when it runs
# the tests, and runs the .RR files of the package parallel when asked to.
TEST_SCRIPT <- paste0(TESTS_FOLDER, "[^/]+[.](R|Rin|RR)$")
# Output, as text or as a plot, and the plots that grDevices keeps in folders of their own.
SAVED_OUTPUT <- paste0(TESTS_FOLDER, "(.*[.]save|ref[^/]*/[^/]+)$")

# The functions that stop a script when something is wrong: stopifnot(), and all those whose names
# start with assert, such as tools::assertError() and what the scripts make of it for themselves.
CHECKS <- "^(stopifnot$|assert)"

file_text <- function(path) rawToChar(readBin(path, "raw", file.size(path)))

text_lines <- function(text) strsplit(gsub("\r\n?", "\n", text, useBytes = TRUE), "\n", fixed = TRUE, useBytes = TRUE)[[1L]]

# How many lines are neither blank nor a comment.
code_lines <- function(text) sum(!grepl("^[[:space:]]*(#|$)", text_lines(text), useBytes = TRUE))

# A script's code. R reads a test script as if somebody typed it. So the lines after a call to
# readLines(n = 2) are what that call reads, and an expression that the script never finishes is never
# run. Both are left out when the script cannot be parsed with them.
parse_script <- function(text) {
  read <- function(lines) tryCatch(suppressWarnings(parse_r_code(paste(lines, collapse = "\n"))), error = identity)
  lines <- text_lines(if (validUTF8(text)) text else iconv(text, "latin1", "UTF-8"))
  got <- read(lines)
  if (!inherits(got, "error")) return(got)
  call <- regmatches(lines, regexec("\\breadLines\\(n *= *([0-9]+)L?\\)", lines))
  for (i in which(lengths(call) > 0L)) lines[i + seq_len(as.integer(call[[i]][2L]))] <- ""
  lines <- lines[!is.na(lines)]
  got <- read(lines)
  n <- length(lines)
  while (n > 0L && inherits(got, "error") && grepl("unexpected end of input", conditionMessage(got), fixed = TRUE)) {
    n <- n - 1L
    got <- read(lines[seq_len(n)])
  }
  if (inherits(got, "error")) stop(got)
  got
}

# How many calls in a script check something, or NA when it cannot be parsed. One inside a function
# counts once, however often the function is called.
count_checks <- function(text) {
  name <- function(f) {
    if (is.call(f) && length(f) == 3L && (identical(f[[1L]], quote(`::`)) || identical(f[[1L]], quote(`:::`)))) f <- f[[3L]]
    if (is.name(f)) as.character(f) else ""
  }
  count <- function(e) {
    n <- if (is.call(e)) grepl(CHECKS, name(e[[1L]])) else 0L
    for (i in seq_along(e)) if (is.call(e[[i]]) || is.pairlist(e[[i]])) n <- n + count(e[[i]])
    n
  }
  code <- tryCatch(parse_script(text), error = function(e) NULL)
  if (is.null(code)) NA_integer_ else as.integer(count(code))
}

#' Count a release's tests, from its tarball.
#' @return data.frame(r_version, place, files, lines, checks, saved_outputs). `place` is "r" for R's own
#'   folder, which always has a row, or the name of a package. `checks` is NA when a script in the folder
#'   cannot be parsed.
read_release_tests <- function(path, r_version) {
  members <- list_members(path)
  members <- members[grepl(TESTS_FOLDER, member_path(members)) & !endsWith(members, "/")]
  inner <- member_path(members)
  folder <- sub(paste0(TESTS_FOLDER, ".*$"), "\\2", inner)
  place <- ifelse(folder == "", "r", folder)
  script <- grepl(TEST_SCRIPT, inner)
  exdir <- tempfile("tests-")
  dir.create(exdir)
  on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  text <- vapply(extract_members(path, members[script], exdir), file_text, "")
  lines <- vapply(text, code_lines, 1L)
  checks <- vapply(text, count_checks, 1L)
  for (file in inner[script][is.na(checks)]) message(sprintf("R %s: %s could not be parsed", r_version, file))

  places <- c("r", sort(setdiff(unique(place), "r"), method = "radix"))
  total <- function(x, of) vapply(places, function(p) sum(x[of == p]), 1L, USE.NAMES = FALSE)
  data.frame(r_version = r_version, place = places, files = total(script, place),
             lines = total(lines, place[script]), checks = total(checks, place[script]),
             saved_outputs = total(grepl(SAVED_OUTPUT, inner), place))
}
