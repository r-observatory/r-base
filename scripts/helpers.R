# Small helpers the daily run's three scripts share: prior.R, update.R and publish.R.

file_sha256 <- function(path) tolower(digest::digest(file = path, algo = "sha256"))

now_utc <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# f()'s value, from the first of `attempts` calls that does not fail. pause(n) runs
# after the n-th failure; the last failure is raised.
with_retries <- function(f, attempts = 3L, pause = function(n) Sys.sleep(10 * n)) {
  for (i in seq_len(attempts)) {
    got <- tryCatch(list(value = f()), error = function(e) e)
    if (!inherits(got, "error")) return(got$value)
    if (i < attempts) {
      message(sprintf("attempt %d of %d failed: %s", i, attempts, conditionMessage(got)))
      pause(i)
    }
  }
  stop(got)
}

# Add lines to the GitHub job summary; does nothing when `path` is "".
add_to_summary <- function(path, ...) {
  if (nzchar(path)) cat(..., file = path, sep = "\n", append = TRUE)
  invisible(NULL)
}

#' Run f() for its effect.
#' @return 0, or 1 when f() stops; the log and the job summary then say why.
exit_status <- function(title, summary_path, f) {
  tryCatch({
    f()
    0L
  }, error = function(e) {
    message(title, ": ", conditionMessage(e))
    add_to_summary(summary_path, paste("##", title), "", "```", conditionMessage(e), "```")
    1L
  })
}
