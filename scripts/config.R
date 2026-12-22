# Where R's source tarballs live, one folder per major version (R-0, R-1 and so on).
CRAN_BASE <- "https://cloud.r-project.org/src/base"

# The packages that ship in R itself (the "base" priority).
BASE_PACKAGES <- c("base", "compiler", "datasets", "graphics", "grDevices", "grid",
                   "methods", "parallel", "splines", "stats", "stats4", "tcltk",
                   "tools", "utils")

# The oldest R release whose every base package the analyzer reads; releases
# before it get release rows but no code rows. See the README, "Code tables".
FIRST_ANALYSED <- "0.49"

# Constants the copied analyzer bridge (binary.R) and writers (export.R) read.
# The analyzer is given an unpacked tarball, not a git checkout.
ANALYZER_INPUT_KIND <- "release"
ANALYZER_MEMORY_LIMIT_MB <- {
  mb <- trimws(Sys.getenv("ANALYZER_MEMORY_LIMIT_MB", unset = ""))
  if (grepl("^[0-9]+$", mb) && as.numeric(mb) <= .Machine$integer.max) as.integer(mb) else 3072L
}
SUMMARY_TABLE <- "rbase_code_summary"
FP_ALGO_VERSION <- 3L
MAX_DATASET_COLUMNS_BYTES <- 4 * 1024^2
RELEASE_TEXT_FIELD_MAX_BYTES <- 16384L
DESCRIPTION_FIELDS_TABLE <- "rbase_description_fields"
RELEASE_NOTES_TABLE <- "rbase_release_notes"

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0L || (length(a) == 1L && is.na(a))) b else a
}

# A call that hits R's elapsed-time limit is tried once more.
.time_limit_msg <- function() gettext("reached elapsed time limit", domain = "R")
.is_time_limit <- function(e) grepl(.time_limit_msg(), conditionMessage(e), fixed = TRUE)
.retry_after_time_limit <- function(expr, error) {
  ex  <- substitute(expr)
  env <- parent.frame()
  tryCatch(eval(ex, env), error = function(e) {
    if (.is_time_limit(e)) tryCatch(eval(ex, env), error = error) else error(e)
  })
}
