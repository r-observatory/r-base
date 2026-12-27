# The order releases are read in, failures on the way and later repairs leave no trace:
# the tables are those of one run that reads every release once, oldest first.

# Six releases with what makes order matter: packages that come and go, a change to a
# NAMESPACE, and a dataset that two releases share.
RELEASES <- c("1.6.2", "1.7.0", "4.5.0", "4.5.1", "4.6.0", "4.6.2")
world <- function(..., env = parent.frame()) {
  fake_io(releases = RELEASES, packages = c("base", "grid", "stats"), commits = 2L,
          exports = list("1.6.2" = c("a", "b"), "1.7.0" = "a", "4.5.0" = c("a", "c"),
                         "4.5.1" = c("a", "c", "d"), "4.6.0" = c("c", "d"), "4.6.2" = c("c", "e")),
          no_namespace = "1.6.2", without = list("1.6.2" = "grid", "4.5.1" = "grid"),
          same_data = c("4.6.2" = "4.5.1"), offers = list("4.5.1" = "e", "4.6.0" = "a"),
          subjects = c("thanks to Flo Fir", "from Eve Elm"),
          core = list("4.5.1" = "Bob Jones", "4.6.0" = c("Alice Smith", "Bob Jones"), "4.6.2" = "Bob Jones"),
          core_lists = fake_core_lists(c("Alice Smith", "Bob Jones", "Carol White", "Dan Brown"), "2020-01-01",
                                       "1.7.0", "4.5.0"),
          ..., env = env)
}

# The tables after the runs `days`, each a list of run_day()'s arguments.
tables_after <- function(...) {
  release <- withr::local_tempdir()
  for (day in list(...)) do.call(run_day, c(day[1], list(release), day[-1]))
  all_tables(release)
}
in_order <- tables_after(list(world()))

expect_same_tables <- function(got, want = in_order, label = "the tables") {
  expect_identical(names(got), names(want), label = label)
  for (t in names(want)) expect_identical(got[[t]], want[[t]], label = paste(label, "in", t))
}

test_that("the fixture holds rows in every table a release fills", {
  filled <- names(Filter(function(t) length(t$rows) > 0L, in_order))
  expect_setequal(setdiff(names(in_order), filled),
                  c("rbase_code_churn", "rbase_call_edges", "rbase_release_notes", "rbase_recommended"))
  # e is new to 4.6.2, and a leaves 4.6.0 as a function only.
  expect_true(any(grepl('["e"]', in_order$rbase_api_history$rows, fixed = TRUE)))
  expect_false(any(grepl('["a"]', in_order$rbase_api_history$rows, fixed = TRUE)))
})

test_that("a budget of one release a run gives the same tables", {
  expect_same_tables(do.call(tables_after, rep(list(list(world(), budget_releases = 1L)), length(RELEASES))))
})

test_that("a failed download filled in a later run gives the same tables", {
  for (v in RELEASES) {
    expect_same_tables(tables_after(list(world(download_fails = v)), list(world())), label = v)
  }
  expect_same_tables(tables_after(list(world(download_fails = RELEASES[c(2, 3, 6)])),
                                  list(world(download_fails = RELEASES[3])), list(world())))
})

test_that("a release added to the list later gives the same tables", {
  # The fixture's dates are those r-hub would give.
  dates <- sprintf("2020-01-%02d", seq_along(RELEASES))
  for (i in seq_along(RELEASES)) {
    late <- function(...) world(not_in_rhub = RELEASES[i], ..., env = parent.frame())
    line <- fake_extra_releases(RELEASES[i], dates[i])
    expect_same_tables(tables_after(list(late()), list(late(extra_releases = line))), label = RELEASES[i])
  }
})

test_that("a failed analyser run and a re-read give the same tables", {
  for (v in RELEASES) {
    expect_same_tables(tables_after(list(world(analyzer_fails = v)), list(world(), reread = v)), label = v)
    expect_same_tables(tables_after(list(world(partly_fails = stats::setNames(list("stats"), v))),
                                    list(world(), reread = v)), label = paste("part of", v))
  }
  expect_same_tables(tables_after(list(world(analyzer_fails = RELEASES[4:6])),
                                  list(world(), reread = RELEASES[5]),
                                  list(world(), reread = RELEASES[c(6, 4)])))
})

test_that("reading again a release that was read well changes nothing", {
  for (v in RELEASES) expect_same_tables(tables_after(list(world()), list(world(), reread = v)), label = v)
  expect_same_tables(tables_after(list(world()), list(world(), reread = RELEASES)))
})

test_that("a re-read that fails stops the run, and the published tables are what they were", {
  release <- withr::local_tempdir()
  run_day(world(), release)
  fails <- function(io, v) expect_error(run_day(io, release, reread = v), "nothing is published", label = v)
  for (v in RELEASES) {
    fails(world(analyzer_fails = v), v)
    fails(world(partly_fails = stats::setNames(list(c("base", "stats")), v)), v)
    fails(world(download_fails = v), v)
  }
  expect_same_tables(all_tables(release))
})

test_that("any mix of failures, budgets and repairs gives the same tables", {
  some <- function(p = 0.35) RELEASES[stats::runif(length(RELEASES)) < p]
  # Each release's outcome in the published database, and the releases that have code.
  state <- function(release) {
    if (!file.exists(file.path(release, "r-base.db"))) return(list(outcome = c(none = "")[0], code = character()))
    s <- query(release, "SELECT r_version, outcome FROM rbase_read_state")
    con <- update_db(release)
    on.exit(DBI::dbDisconnect(con))
    list(outcome = stats::setNames(s$outcome, s$r_version), code = stored_code(con)$version)
  }
  withr::local_seed(20261222)
  days <- character()
  for (trial in 1:8) {
    release <- withr::local_tempdir()
    for (day in 1:4) {
      before <- state(release)$outcome
      reread <- intersect(some(0.25), names(before))
      partly <- some()
      got <- tryCatch(
        run_day(world(download_fails = some(), analyzer_fails = some(),
                      partly_fails = stats::setNames(rep(list("base"), length(partly)), partly)),
                release, budget_releases = sample(1:4, 1), reread = reread),
        error = function(e) conditionMessage(e))
      days <- c(days, if (length(reread) == 0L) "ordinary" else if (is.list(got)) "read again" else "stopped")
      after <- state(release)
      # What was read well stays so, and no release with code is ever published as unread.
      well <- before[before == "ok"]
      expect_identical(after$outcome[names(well)], well)
      expect_length(setdiff(after$code, names(after$outcome)), 0L)
      if (is.character(got)) {
        expect_match(got, "nothing is published")
        expect_gt(length(reread), 0L)
      }
    }
    # Repair: read what is unread, then again what failed.
    run_day(world(), release)
    failed <- vapply(read_manifest_of(release)$analyser_failures, `[[`, "", "r_version")
    run_day(world(), release, reread = sample(failed))
    expect_same_tables(all_tables(release), label = paste("trial", trial))
    expect_length(read_manifest_of(release)$analyser_failures, 0L)
    expect_true(read_manifest_of(release)$complete)
  }
  expect_setequal(days, c("ordinary", "read again", "stopped"))
})
