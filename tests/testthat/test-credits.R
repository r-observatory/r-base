# Who the subjects of R's commits credit, and what is taken out of the subjects first.

# The credits in some subjects, as "name (words)".
credits_in <- function(...) {
  subjects <- c(...)
  got <- read_credits(seq_along(subjects), subjects)
  sprintf("%s (%s)", got$name, got$words)
}

test_that("a first and last name after words that give credit is a credit, with those words", {
  expect_identical(
    credits_in("fix typo, thanks to Ana Alder", "Reported by Ben Birch.", "patch from Cy Cedar (PR#1)",
               "Suggested by Di Date on R-devel", "typo; thanks Eve Elm", "Fixes for PR#2, from Flo Fir.",
               "tweaks. By Gus Gorse.", "Thanks again to Hal Holly", "courtesy of Ida Ivy",
               "pointed out by Jo Juniper", "suggestion of Kay Kapok", "Fixed (with Lee Larch).",
               "acknowledge Meg Maple's contribution", "speedups from Ned Nutmeg`s PR#3",
               "Patch form Oda Oak", "thanks to Dr. Pat Palm"),
    c("Ana Alder (thanks to)", "Ben Birch (reported by)", "Cy Cedar (patch from)",
      "Di Date (suggested by)", "Eve Elm (thanks)", "Flo Fir (from)", "Gus Gorse (by)",
      "Hal Holly (thanks again to)", "Ida Ivy (courtesy of)", "Jo Juniper (pointed out by)",
      "Kay Kapok (suggestion of)", "Lee Larch (with)", "Meg Maple (acknowledge)",
      "Ned Nutmeg (speedups from)", "Oda Oak (patch form)", "Pat Palm (thanks to)"))
})

test_that("each name in a list is a credit", {
  expect_identical(credits_in("From Ana Alder, Ben Birch and Cy Cedar; see Di Date"),
                   c("Ana Alder (from)", "Ben Birch (from)", "Cy Cedar (from)"))
  expect_identical(credits_in("checks (from Ana Alder via Ben Birch)."),
                   c("Ana Alder (from)", "Ben Birch (from)"))
})

test_that("a name keeps its particles, initials, accents and capitals inside a word", {
  names <- c("Ana van der Alder", "Ben B. Birch", "\u00d8ystein C\u00e9dre", "Ei-ji Date", "Flo O'Fir",
             "Gus McGorse", "Hal Holly-Ivy", "Ida Maria Ivy", "I\u00f1aki \u017dakas")
  got <- read_credits(seq_along(names), paste0("thanks to ", names, "'s patch"))
  expect_identical(got$name, names)
})

test_that("initials, one name alone, capitals and names in other places are no credits", {
  expect_identical(credits_in("thanks to A.B.", "patch from Ana", "thanks to Ana A.", "from J. Alder",
                              "add BUG FIXES from NEWS", "DOS-style CRLFs", "Updated from Autoconf CVS.",
                              "Ana Alder's patch", "Update email address of Ana Alder.",
                              "add Ana Alder to the list", "standby Ana Alder"),
                   character())
})

test_that("an address goes, with its brackets when a name stands before it", {
  expect_identical(
    without_addresses(c("Spotted by Ana Alder <ana@example.org>.", "(spotted by Ben Birch <b.b@mail.example.org>).",
                        "Fixed [Suggested by Cy Cedar (cy@example.com)].", "By Di Date <di@example.org>>",
                        "patch from eve@example.org to improve", "Spotted by <flo@example.org>.",
                        "thanks to e-mail from  gus@...kr")),
    c("Spotted by Ana Alder.", "(spotted by Ben Birch).", "Fixed [Suggested by Cy Cedar].", "By Di Date",
      "patch from [address removed] to improve", "Spotted by [address removed].",
      "thanks to e-mail from  [address removed]"))
})

test_that("an @ that is no address stays", {
  kept <- c("use x@Dim and x@.Data", "document @param and \\@R{}", "Authors@R. Then", "mail to R-core@... twice",
            "ftp://user:pass@foo", "`@<-`(x)", "@CRAN@ and en@quot", "root@host", "genfun@default", "pkg@1.2.3")
  expect_identical(without_addresses(kept), kept)
})

test_that("a name in brackets after an address is a credit", {
  text <- without_addresses("Bug reported by ana@example.org (Ana Alder) fixed.")
  expect_identical(text, "Bug reported by [address removed] (Ana Alder) fixed.")
  expect_identical(credits_in(text), "Ana Alder (reported by)")
})

test_that("a name that is left out is replaced wherever it stands, and no other", {
  text <- c("Thanks to Ana Alder.", "Ana  Alder's patch", "from Ana Alderson", "from Joana Alder", "from A. Alder")
  expect_identical(without_names(text, "Ana Alder"),
                   c("Thanks to [name removed].", "[name removed]'s patch", text[3:5]))
  expect_identical(without_names(text, character()), text)
  expect_identical(without_names("by Ana A. (x)", "Ana A."), "by [name removed] (x)")
})

test_that("the others in a list keep their credit when one of them is left out", {
  text <- without_names("from Ana Alder, Ben Birch and Cy Cedar", c("Ana Alder", "Ben Birch"))
  expect_identical(credits_in(text), "Cy Cedar (from)")
})

no_terms <- data.frame(name = character(), from = character(), left = character())
no_corrections <- data.frame(found = character(), name = character())
commits_of <- function(..., date = "2020-05-15T10:00:00Z") {
  subject <- c(...)
  data.frame(revision = seq_along(subject), committed_at = date, subject = subject)
}

test_that("a correction gives a person one name, and drops what is no person", {
  corrections <- data.frame(found = c("Annie Alder", "Sun Studio"), name = c("Ana Alder", ""))
  got <- commit_credits(commits_of("from Annie Alder", "warnings from Sun Studio", "from Ana Alder and Annie Alder"),
                        corrections, no_terms)
  expect_identical(got, data.frame(revision = c(1L, 3L), name = "Ana Alder", words = "from"))
})

test_that("a member of R Core is credited only for commits before and after", {
  terms <- data.frame(name = c("Ana Alder", "Ben Birch", "Cy Cedar"), from = c("2020-05-10", "", NA),
                      left = c("2021-03", NA, NA))
  on <- function(date) commit_credits(commits_of("from Ana Alder, Ben Birch, Cy Cedar and Di Date", date = date),
                                      no_corrections, terms)$name
  expect_identical(on("2020-05-09T23:00:00Z"), c("Ana Alder", "Cy Cedar", "Di Date"))
  expect_identical(on("2020-05-10T01:00:00Z"), c("Cy Cedar", "Di Date"))
  expect_identical(on("2021-03-31T23:00:00Z"), c("Cy Cedar", "Di Date"))
  expect_identical(on("2021-04-01T01:00:00Z"), c("Ana Alder", "Cy Cedar", "Di Date"))
})

test_that("the file of corrections names each finding once, with a reason", {
  a <- credit_corrections("../../data/credit-names.tsv")
  expect_identical(names(a), c("found", "name", "why"))
  expect_false(anyDuplicated(a$found) > 0)
  expect_true(all(nzchar(a$found) & nzchar(a$why)))
  expect_false(any(a$name %in% a$found))
})

test_that("the list of people left out is read without its instructions and blank lines", {
  path <- withr::local_tempfile(lines = c("# How to", "", "Ana Alder ", "  # more", "Ben Birch"))
  expect_identical(left_out_names(path), c("Ana Alder", "Ben Birch"))
  # The real one can be read, and starts with how it is used.
  expect_type(left_out_names("../../data/not-listed.txt"), "character")
  expect_match(readLines("../../data/not-listed.txt")[1], "^# ")
})

# The daily run, with commits whose subjects are given.
credits_of <- function(release) {
  query(release, "SELECT revision, name, words FROM rbase_commit_credits ORDER BY revision, name")
}
subjects_of <- function(release) query(release, "SELECT subject FROM rbase_commits ORDER BY revision")$subject
file_holds <- function(release, text) {
  bytes <- readBin(file.path(release, "r-base.db"), "raw", file.size(file.path(release, "r-base.db")))
  length(grepRaw(text, bytes, fixed = TRUE)) > 0L
}

test_that("a run stores the credits, with the corrections, and no address", {
  release <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.2", commits = 3L,
                  subjects = c("fix, thanks to Annie Alder <annie@example.org>", "typo",
                               "from Ben Birch and Sun Studio"),
                  corrections = data.frame(found = c("Annie Alder", "Sun Studio"), name = c("Ana Alder", ""))), release)
  expect_identical(credits_of(release), data.frame(revision = c(1L, 3L), name = c("Ana Alder", "Ben Birch"),
                                                   words = c("thanks to", "from")))
  expect_identical(subjects_of(release)[1], "fix, thanks to Annie Alder")
  expect_false(file_holds(release, "annie@example.org"))
})

test_that("a member of R Core is no credit from the first release that lists them, or their own first commit", {
  thanks <- "thanks to Alice Smith, Bob Jones and Dan Brown"
  # Dan Brown left in 2019. The fake releases are of January 2020 and the commits of December 2026.
  one <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.2", core = list("4.6.2" = "Bob Jones"), commits = 1L, subjects = thanks), one)
  expect_identical(credits_of(one)$name, c("Alice Smith", "Dan Brown"))
  two <- withr::local_tempdir()
  run_day(fake_io(releases = "4.6.2", core = list("4.6.2" = "Bob Jones"), commits = 3L,
                  subjects = thanks, accounts_of = c("ripley", "alice", "ripley")), two)
  expect_identical(credits_of(two)[1:2], data.frame(revision = c(1L, 1L, 2L, 3L),
                                                    name = c("Alice Smith", "Dan Brown", "Dan Brown", "Dan Brown")))
})

# A database as it was published before there were credits: no such table, the old columns,
# and an address in a subject.
publish_old <- function(release, io) {
  run_day(io, release)
  con <- update_db(release)
  on.exit(DBI::dbDisconnect(con))
  for (sql in c("DROP TABLE rbase_commit_credits", "DROP TABLE rbase_core_listed", "DROP TABLE rbase_accounts",
                "DROP TABLE rbase_core_members",
                "CREATE TABLE rbase_accounts (account TEXT NOT NULL PRIMARY KEY, name TEXT)",
                'CREATE TABLE rbase_core_members (name TEXT NOT NULL, given TEXT, family TEXT,
                   status TEXT, "left" TEXT)',
                "UPDATE rbase_commits SET subject = 'from Ana Alder <ana@example.org>' WHERE revision = 1")) {
    DBI::dbExecute(con, sql)
  }
}

test_that("the first run after the change publishes the new tables and cleans the old rows, reading no release again", {
  release <- withr::local_tempdir()
  io <- fake_io(releases = "4.6.2", commits = 2L,
                core_lists = data.frame(name = "Bob Jones", first_release = "4.6.2", last_release = "4.6.2"))
  publish_old(release, io)
  expect_true(file_holds(release, "ana@example.org"))
  read <- length(io$downloaded())
  # The commits fetched each day are those of the last week, so an old one is not fetched again.
  io$commits <- function(since_date) parse_git_log(character())
  expect_true(run_day(io, release)$changed)
  expect_length(io$downloaded(), read)
  expect_identical(subjects_of(release), c("from Ana Alder", "fix"))
  expect_identical(credits_of(release)$name, "Ana Alder")
  expect_identical(query(release, "SELECT first_r_version AS v FROM rbase_core_members WHERE name = 'Bob Jones'")$v,
                   "4.6.2")
  expect_identical(sum(query(release, "SELECT shared FROM rbase_accounts")$shared), 1L)
  # Neither the rows nor the space they left hold the address any more.
  expect_false(file_holds(release, "ana@example.org"))
  expect_false(run_day(io, release)$changed)
})

test_that("who asks not to be listed goes from the credits and the subjects, however the name is written", {
  release <- withr::local_tempdir()
  io <- function(left_out, env = parent.frame()) {
    fake_io(releases = "4.6.2", commits = 3L, left_out = left_out, env = env,
            subjects = c("thanks to Annie Alder and Ben Birch", "Ana Alder's patch", "from Ana Alder"),
            corrections = data.frame(found = "Annie Alder", name = "Ana Alder"))
  }
  run_day(io(character()), release)
  expect_identical(credits_of(release)$name, c("Ana Alder", "Ben Birch", "Ana Alder"))
  for (name in c("Ana Alder", "Annie Alder")) {
    left <- withr::local_tempdir()
    file.copy(list.files(release, full.names = TRUE), left)
    expect_true(run_day(io(name), left)$changed)
    expect_identical(credits_of(left)$name, "Ben Birch")
    expect_identical(subjects_of(left),
                     c("thanks to [name removed] and Ben Birch", "[name removed]'s patch", "from [name removed]"))
    expect_false(file_holds(left, "Alder"))
    expect_false(run_day(io(name), left)$changed)
  }
})

test_that("a correction made later changes the rows already published", {
  release <- withr::local_tempdir()
  io <- function(..., env = parent.frame()) {
    fake_io(releases = "4.6.2", commits = 1L, subjects = "from Annie Alder", ..., env = env)
  }
  run_day(io(), release)
  expect_true(run_day(io(corrections = data.frame(found = "Annie Alder", name = "Ana Alder")), release)$changed)
  expect_identical(credits_of(release)$name, "Ana Alder")
})

test_that("the job summary names who is credited for the first time, and accounts not in the file", {
  summary_of <- function(...) {
    release <- withr::local_tempdir()
    run_day(fake_io(releases = "4.6.2", ...), release)
    path <- withr::local_tempfile(lines = character())
    summarise_people(path, release)
    readLines(path)
  }
  expect_identical(summary_of(commits = 2L), character())
  # The commits are of 11 to 21 December: a name is new for the week before the newest one.
  text <- summary_of(commits = 11L, accounts_of = c(rep("ripley", 10), "newone"),
                     subjects = c("from Ana Alder", rep("fix", 8), "from Ana Alder and Ben Birch", "by Cy Cedar"))
  expect_true(all(c("Ben Birch: r10, from Ana Alder and Ben Birch", "Cy Cedar: r11, by Cy Cedar") %in% text))
  expect_false(any(startsWith(text, "Ana Alder")))
  expect_true(any(grepl("data/credit-names.tsv", text, fixed = TRUE)))
  expect_true(any(grepl("data/accounts.tsv: newone", text, fixed = TRUE)))
  expect_no_error(summarise_people("", withr::local_tempdir()))
})
