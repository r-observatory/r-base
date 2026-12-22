# What the workflows promise and only their text can show.

workflow <- function(name) readLines(test_path("..", "..", ".github", "workflows", name))

# The lines of every run: script, without the env: blocks beside them.
run_lines <- function(lines) {
  indent <- function(x) attr(regexpr("^ *", x), "match.length")
  at <- grep("^ *(- )?run:", lines)
  unlist(lapply(at, function(i) {
    after <- seq_along(lines) > i
    ends <- which(after & nzchar(trimws(lines)) & indent(lines) <= indent(lines[i]))
    lines[i:(min(ends, length(lines) + 1L) - 1L)]
  }))
}

test_that("the releases to read again reach the script as an environment variable only", {
  yml <- workflow("update.yml")
  uses <- grep("reread", yml, value = TRUE, ignore.case = TRUE)
  expect_true("          REREAD: ${{ inputs.reread }}" %in% uses)
  expect_true(any(grepl("^      reread:$", yml)))
  scripts <- run_lines(yml)
  expect_true(any(grepl("scripts/update.R", scripts)))
  expect_false(any(grepl("${{", scripts, fixed = TRUE)))
})

test_that("no workflow step decides by gh release view whether the release is there", {
  scripts <- run_lines(workflow("update.yml"))
  expect_false(any(grepl("gh release view", scripts)))
  expect_true(any(grepl("scripts/prior.R out", scripts)))
  expect_true(any(grepl("scripts/publish.R out", scripts)))
})

test_that("the test workflow can only read, and ends", {
  yml <- workflow("test.yml")
  at <- which(yml == "permissions:")
  expect_length(at, 1L)
  expect_identical(yml[at + 1:2], c("  contents: read", ""))
  expect_match(yml, "^    timeout-minutes: [0-9]+$", all = FALSE)
})
