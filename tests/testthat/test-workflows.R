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

# The lines of one job of a workflow.
job_lines <- function(yml, job) {
  starts <- grep("^  [a-z]+:$", yml)
  from <- which(yml == paste0("  ", job, ":"))
  yml[from:(min(starts[starts > from], length(yml) + 1L) - 1L)]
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

test_that("both workflows run one build of the analyser, and the README asks what another one read", {
  pin <- function(file) {
    sub("^  RPKG_ANALYZER_VERSION: v", "", grep("^  RPKG_ANALYZER_VERSION: ", workflow(file), value = TRUE))
  }
  expect_identical(pin("update.yml"), "0.5.5")
  expect_identical(pin("test.yml"), pin("update.yml"))
  readme <- readLines(test_path("..", "..", "README.md"))
  asked <- grep("analyzer_version <>", readme, value = TRUE)
  expect_identical(gsub("^.*analyzer_version <> '|'.*$", "", asked), pin("update.yml"))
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

PUBLISHES <- "if: github.ref == 'refs/heads/main' && inputs.publish != 'no'"
TRIAL <- "if: github.ref != 'refs/heads/main' || inputs.publish == 'no'"

test_that("only a run from main publishes, and not when it is told not to", {
  yml <- workflow("update.yml")
  # A scheduled run has no inputs, so what it compares is empty, and it publishes.
  at <- grep("run: Rscript scripts/publish.R out", yml, fixed = TRUE)
  expect_length(at, 1L)
  step <- yml[max(grep("^      - ", yml[seq_len(at)])):at]
  expect_identical(trimws(step[2L]), PUBLISHES)
  # A trial keeps its files, is named as one, and the guard looks past it.
  kept <- grep(TRIAL, yml, fixed = TRUE)
  expect_match(yml[kept + 1L], "uses: actions/upload-artifact@")
  name <- grep("^run-name: ", yml, value = TRUE)
  expect_match(name, sub("^if: ", "", TRIAL), fixed = TRUE)
  expect_match(name, "&& 'Trial, ", fixed = TRUE)
  expect_match(yml, 'displayTitle | startswith(\\"Trial\\") | not', fixed = TRUE, all = FALSE)
  # A trial from another branch does not take the place of a run from main that waits.
  expect_true("  group: r-base-update-${{ github.ref }}" %in% yml)
  # The timestamp that keeps the schedule alive is for main too.
  expect_match(job_lines(yml, "keepalive"), "^    if: github.ref == 'refs/heads/main' && ", all = FALSE)
})

test_that("a step that fails stops the update job, so nothing is published after a failed build", {
  yml <- workflow("update.yml")
  job <- yml[which(yml == "  update:"):(which(yml == "  keepalive:") - 1L)]
  starts <- grep("^      - ", job)
  steps <- unname(split(job, findInterval(seq_along(job), starts)))[-1]
  at <- function(script) which(vapply(steps, function(s) any(grepl(paste0("run: Rscript ", script, " out$"), s)), NA))
  build <- at("scripts/update.R")
  publish <- at("scripts/publish.R")
  expect_identical(c(length(build), length(publish)), c(1L, 1L))
  expect_identical(at("scripts/prior.R"), build - 1L)
  expect_identical(publish, build + 1L)
  # Without a word such as always() or failure() in its `if:` a step runs only after success. The two
  # here say only from which branch and with which input, and nothing makes a failure pass.
  expect_identical(trimws(grep("^ *(- )?if:", unlist(steps), value = TRUE)), c(PUBLISHES, TRIAL))
  expect_length(grep("continue-on-error", yml), 0L)
})

test_that("update.R sources every script but the workflow's other two steps", {
  code <- parse(test_path("..", "..", "scripts", "update.R"), keep.source = FALSE)
  main <- Filter(function(e) is.call(e) && identical(e[[1L]], quote(`if`)) &&
                   identical(e[[2L]], quote(sys.nframe() == 0L)), as.list(code))
  expect_length(main, 1L)
  # The names in the for() loops at its start, which source scripts/<name>.R.
  loops <- Filter(function(e) is.call(e) && identical(e[[1L]], quote(`for`)), as.list(main[[1L]][[3L]]))
  sourced <- unlist(lapply(loops, function(e) if (identical(e[[3L]][[1L]], quote(c))) eval(e[[3L]])))
  scripts <- sub("[.]R$", "", list.files(test_path("..", "..", "scripts"), pattern = "[.]R$"))
  expect_setequal(sourced, setdiff(scripts, c("update", "prior", "publish")))
})

test_that("the job that runs R's data scripts leaves no token on the disk, and needs none", {
  job <- job_lines(workflow("update.yml"), "update")
  at <- grep("uses: actions/checkout@", job)
  expect_length(at, 1L)
  expect_identical(job[at + 1:2], c("        with:", "          persist-credentials: false"))
  expect_false(any(grepl("\\bgit (push|fetch|pull|commit)\\b", run_lines(job))))
  # The job that commits keeps git's credential, and runs no script of R's.
  other <- job_lines(workflow("update.yml"), "keepalive")
  expect_false(any(grepl("persist-credentials|Rscript", other)))
})
