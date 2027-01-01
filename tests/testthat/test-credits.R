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
               "Patch form Oda Oak", "Fix fron Quin Quince", "thanks to Dr. Pat Palm"),
    c("Ana Alder (thanks to)", "Ben Birch (reported by)", "Cy Cedar (patch from)",
      "Di Date (suggested by)", "Eve Elm (thanks)", "Flo Fir (from)", "Gus Gorse (by)",
      "Hal Holly (thanks again to)", "Ida Ivy (courtesy of)", "Jo Juniper (pointed out by)",
      "Kay Kapok (suggestion of)", "Lee Larch (with)", "Meg Maple (acknowledge)",
      "Ned Nutmeg (speedups from)", "Oda Oak (patch form)", "Quin Quince (fix fron)", "Pat Palm (thanks to)"))
})

test_that("someone credited elsewhere counts in brackets, at the end and before what they gave", {
  known <- c("Ana Alder", "Ben Birch")
  more <- function(...) {
    subjects <- c(...)
    got <- read_known_credits(seq_along(subjects), subjects, known)
    sprintf("%d %s (%s)", got$revision, got$name, got$words)
  }
  expect_identical(
    more("Ana Alder's suggested changes in checks", "test for Ben Birch`s patch", "Applied Ana Alder's patch-vec",
         "based on Ben Birch PR#15239", "Ana Alder pointed out that", "Another Ben Birch bug",
         "1-letter typo (Ana Alder)", "clean up (Ben Birch, PR#17652 # c31)", "[Ana Alder]; use switch()",
         "small typo; Ben Birch", "earlier - PR#18811, Ana Alder."),
    c("1 Ana Alder (suggested changes)", "2 Ben Birch (patch)", "3 Ana Alder (patch)", "4 Ben Birch (pr#15239)",
      "5 Ana Alder (pointed out)", "6 Ben Birch (bug)", "7 Ana Alder ()", "8 Ben Birch ()", "9 Ana Alder ()",
      "10 Ben Birch ()", "11 Ana Alder ()"))
  expect_identical(
    more("allow for OS X 10.11 (El Capitan)", "Merged Martin's changes", "- Ana Alder", "email address of Ana Alder",
         "removed Ana Alder attribution", "(Ana Alderson)", "Cy Cedar's patch", "Ana Alder retires"),
    character())
  expect_identical(nrow(read_known_credits(1L, "(Ana Alder)", character())), 0L)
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
                        "thanks to e-mail from  gus@...kr", "by jos\u00e9@example.edu.Then", "from HAL@EXAMPLE.COM",
                        "by Ida Ivy <ida@example.name>", "from jo@example.one")),
    c("Spotted by Ana Alder.", "(spotted by Ben Birch).", "Fixed [Suggested by Cy Cedar].", "By Di Date",
      "patch from [address removed] to improve", "Spotted by [address removed].",
      "thanks to e-mail from  [address removed]", "by [address removed].Then", "from [address removed]",
      "by Ida Ivy", "from [address removed]"))
})

test_that("an @ that is no address stays", {
  kept <- c("use x@Dim and x@.Data", "document @param and \\@R{}", "Authors@R. Then", "mail to R-core@... twice",
            "ftp://user:pass@foo", "`@<-`(x)", "@CRAN@ and en@quot", "root@host", "genfun@default", "pkg@1.2.3",
            "fit@cov.unscaled", "x@p.value", "slot x@Dim.names, too")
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

test_that("nothing of the name stays: capitals, the longer spelling, a family name that goes on", {
  names <- c("Ana Mar\u00eda", "Ana Mar\u00eda Alder")
  expect_identical(without_names(c("by Ana Mar\u00eda ALDER", "ana mar\u00eda alder's", "ANA MAR\u00cdA",
                                   "from Ana Mar\u00eda."), names),
                   c("by [name removed]", "[name removed]'s", "[name removed]", "from [name removed]."))
  expect_identical(without_names(c("typo thanks to Ben Birch de B.", "from Ben Birch van der Berg, too",
                                   "Ben Birch de facto"), "Ben Birch"),
                   c("typo thanks to [name removed].", "from [name removed], too", "[name removed] de facto"))
})

test_that("a name inside a longer one is another person's, on both sides", {
  longer <- c("from Ben Birch-Jones", "by Al-Ben Birch", "from Ben Birch'Alder", "by D\u2019Ben Birch",
              "by Joben Birch")
  expect_identical(without_names(longer, "Ben Birch"), longer)
  expect_identical(without_names(c("Ben Birch's patch", "BEN BIRCH'S", "Ben Birch\u2019s", "Ben Birch' patch",
                                   "'Ben Birch'", "typo -Ben Birch- again"), "Ben Birch"),
                   c("[name removed]'s patch", "[name removed]'S", "[name removed]\u2019s", "[name removed]' patch",
                     "'[name removed]'", "typo -[name removed]- again"))
})

test_that("the others in a list keep their credit when one of them is left out", {
  text <- without_names("from Ana Alder, Ben Birch and Cy Cedar", c("Ana Alder", "Ben Birch"))
  expect_identical(credits_in(text), "Cy Cedar (from)")
})

no_terms <- data.frame(name = character(), from = character(), left = character())
no_corrections <- fake_corrections()
commits_of <- function(..., date = "2020-05-15T10:00:00Z") {
  subject <- c(...)
  data.frame(revision = seq_along(subject), committed_at = date, subject = subject)
}

test_that("a correction gives a person one name, and drops what is no person", {
  corrections <- fake_corrections(c("Annie Alder", "Sun Studio"), c("Ana Alder", ""))
  got <- commit_credits(commits_of("from Annie Alder", "warnings from Sun Studio", "from Ana Alder and Annie Alder"),
                        corrections, no_terms)
  expect_identical(got, data.frame(revision = c(1L, 3L), name = "Ana Alder", words = "from"))
})

test_that("a correction for one revision changes that one only, and goes before one for all", {
  corrections <- fake_corrections(c("Ana Alder", "Annie Alder", "Annie Alder"), c("", "Ana Alder", "Eve Elm"),
                                  c("2", "", "3"))
  got <- commit_credits(commits_of("from Ana Alder", "with Ana Alder's permission", "by Annie Alder", "by Annie Alder"),
                        corrections, no_terms)
  expect_identical(got[1:2], data.frame(revision = c(1L, 3L, 4L), name = c("Ana Alder", "Eve Elm", "Ana Alder")))
})

test_that("who is credited elsewhere counts in the other places too, and what is no person does not", {
  got <- commit_credits(commits_of("typo (Annie Alder)", "from Annie Alder", "Annie Alder's patch, thanks to Ana Alder",
                                   "from Sun Studio", "crash (Sun Studio)"),
                        fake_corrections(c("Annie Alder", "Sun Studio"), c("Ana Alder", "")), no_terms)
  expect_identical(got, data.frame(revision = 1:3, name = "Ana Alder", words = c("", "from", "thanks to")))
})

test_that("a member of R Core is credited only for commits before and after", {
  terms <- data.frame(name = c("Ana Alder", "Ben Birch", "Cy Cedar"), from = c("2020-05-10", "", "2022-01-01"),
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
  expect_identical(names(a), c("found", "name", "revision", "why"))
  expect_false(anyDuplicated(a[c("found", "revision")]) > 0)
  expect_true(all(nzchar(a$found) & nzchar(a$why)))
  expect_match(a$revision, "^[0-9]*$")
  expect_false(any(a$name %in% a$found[a$revision == ""]))
})

test_that("the list of people left out is read without its instructions and blank lines", {
  path <- withr::local_tempfile(lines = c("# How to", "", "Ana Alder ", "  # more", "Ben  Birch # asked in May"))
  expect_identical(left_out_names(path), data.frame(line = c(3L, 5L), name = c("Ana Alder", "Ben Birch")))
  # The real one can be read, and starts with how it is used.
  expect_identical(names(left_out_names("../../data/not-listed.txt")), c("line", "name"))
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
                  corrections = fake_corrections(c("Annie Alder", "Sun Studio"), c("Ana Alder", ""))), release)
  expect_identical(credits_of(release), data.frame(revision = c(1L, 3L), name = c("Ana Alder", "Ben Birch"),
                                                   words = c("thanks to", "from")))
  expect_identical(subjects_of(release)[1], "fix, thanks to Annie Alder")
  expect_false(file_holds(release, "annie@example.org"))
})

test_that("a member of R Core is no credit from the day they were added, or their own first commit", {
  # Dan Brown left in 2019. The commits are of 11, 12 and 13 December 2026.
  credited <- function(...) {
    release <- withr::local_tempdir()
    run_day(fake_io(releases = "4.6.2", commits = 3L, subjects = "thanks to Alice Smith, Bob Jones and Dan Brown",
                    core_lists = fake_core_lists(c("Alice Smith", "Bob Jones", "Dan Brown"),
                                                 c("2026-12-13", "2026-12-12", "2010-01-01"), "4.6.2"),
                    ...), release)
    with(credits_of(release), paste(revision, name))
  }
  expect_identical(credited(), c("1 Alice Smith", "1 Bob Jones", "1 Dan Brown", "2 Alice Smith", "2 Dan Brown",
                                 "3 Dan Brown"))
  expect_identical(credited(accounts_of = c("ripley", "alice", "ripley")),
                   c("1 Alice Smith", "1 Bob Jones", "1 Dan Brown", "2 Dan Brown", "3 Dan Brown"))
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
                core_lists = fake_core_lists("Bob Jones", "2020-01-01", "4.6.2"))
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
    fake_io(releases = "4.6.2", commits = 4L, left_out = left_out, env = env,
            subjects = c("thanks to Annie Alder and Ben Birch", "Ana Alder's patch", "from Ana Alder",
                         "by Annie ALDER"),
            corrections = fake_corrections(c("Annie Alder", "Annie"), "Ana Alder"))
  }
  run_day(io(character()), release)
  expect_identical(credits_of(release)$name, c("Ana Alder", "Ben Birch", "Ana Alder", "Ana Alder"))
  for (name in c("Ana Alder", "Annie Alder", "ANA alder")) {
    left <- withr::local_tempdir()
    file.copy(list.files(release, full.names = TRUE), left)
    expect_true(run_day(io(name), left)$changed)
    expect_identical(credits_of(left)$name, "Ben Birch")
    expect_identical(subjects_of(left), c("thanks to [name removed] and Ben Birch", "[name removed]'s patch",
                                          "from [name removed]", "by [name removed]"))
    expect_false(file_holds(left, "Alder"))
    expect_false(file_holds(left, "ALDER"))
    expect_false(run_day(io(name), left)$changed)
  }
})

told <- function(notes) grep("^- Line", unlist(strsplit(notes, "\n")), value = TRUE)

test_that("a run says what each line did, by its number and not by the name", {
  release <- withr::local_tempdir()
  io <- function(left_out, env = parent.frame()) {
    fake_io(releases = "4.6.2", commits = 3L, subjects = c("from Ana Alder", "fix"), left_out = left_out, env = env)
  }
  run_day(io(character()), release)
  # Each commit is stored and fetched again, and counts once.
  notes <- run_day(io(c("Ana Alder", "Ben Brich")), release)$notes
  expect_identical(told(notes), c("- Line 1: name taken out of 2 subjects.",
                                  "- Line 2: nothing to take out in this run."))
  expect_no_match(notes, "Alder|Brich")
  # Later, when no commit of the last week has the name.
  later <- io("Ana Alder")
  later$commits <- function(since_date) parse_git_log(character())
  got <- run_day(later, release)
  expect_false(got$changed)
  expect_identical(told(got$notes), "- Line 1: nothing to take out in this run.")
  expect_match(got$notes, "earlier run", all = FALSE)
})

test_that("a line with a single word is not applied, and the run warns and goes on", {
  release <- withr::local_tempdir()
  expect_output(
    got <- run_day(fake_io(releases = "4.6.2", commits = 2L, subjects = c("Mark it as experimental", "from Ana Alder"),
                           left_out = c("mark", "Ana Alder")), release),
    "::warning::data/not-listed.txt, line 1: not applied. A full name is needed", fixed = TRUE)
  expect_true(got$changed)
  expect_identical(subjects_of(release), c("Mark it as experimental", "from [name removed]"))
  expect_identical(told(got$notes), c("- Line 1: not applied. A full name is needed, not a single word.",
                                      "- Line 2: name taken out of 1 subject."))
})

test_that("a line taken out again brings the name back in the commits that are read again, and in no older one", {
  release <- withr::local_tempdir()
  io <- function(left_out, env = parent.frame()) {
    out <- fake_io(releases = "4.6.2", commits = 3L, subjects = "from Ana Alder", left_out = left_out, env = env)
    all <- out$commits(NULL)$commits
    all$committed_at[1] <- "2026-12-01T10:00:00+00:00"
    out$commits <- function(since_date) {
      new <- as.Date(substr(all$committed_at, 1, 10)) >= (if (is.null(since_date)) "1997-01-01" else since_date)
      list(commits = all[new, ], touched = data.frame(revision = all$revision[new], package = "stats"),
           lines = data.frame(revision = all$revision[new], kind = "r", files = 1L, added = 1L, deleted = 0L))
    }
    out
  }
  run_day(io("Ana Alder"), release)
  expect_identical(credits_of(release)$revision, integer())
  expect_true(run_day(io(character()), release)$changed)
  expect_identical(subjects_of(release), c("from [name removed]", "from Ana Alder", "from Ana Alder"))
  expect_identical(credits_of(release)$revision, 2:3)
})

test_that("a correction made later changes the rows already published", {
  release <- withr::local_tempdir()
  io <- function(..., env = parent.frame()) {
    fake_io(releases = "4.6.2", commits = 1L, subjects = "from Annie Alder", ..., env = env)
  }
  run_day(io(), release)
  expect_true(run_day(io(corrections = fake_corrections("Annie Alder", "Ana Alder")), release)$changed)
  expect_identical(credits_of(release)$name, "Ana Alder")
})

test_that("a run tells who is credited for the first time since the one before, and accounts not in the file", {
  release <- withr::local_tempdir()
  io <- function(n, env = parent.frame()) {
    fake_io(releases = "4.6.2", commits = n, env = env, accounts_of = c("ripley", "ripley", "ripley", "newone"),
            subjects = c("from Ana Alder", "from Ana Alder and Ben Birch", "by `Cy Cedar`, Cy Cedar", "from Di Date"))
  }
  # The first run finds everybody, and tells of nobody.
  expect_identical(run_day(io(1L), release)$notes, character())
  expect_identical(run_day(io(1L), release)$notes, character())
  notes <- unlist(strsplit(run_day(io(4L), release)$notes, "\n"))
  expect_true(any(grepl("data/credit-names.tsv", notes, fixed = TRUE)))
  expect_true(all(c("Ben Birch: r2, from Ana Alder and Ben Birch", "Di Date: r4, from Di Date") %in% notes))
  expect_false(any(startsWith(notes, "Ana Alder")))
  expect_true(any(grepl("data/accounts.tsv: newone", notes, fixed = TRUE)))
  # A run that published has told it.
  expect_false(any(grepl("Ben Birch", run_day(io(4L), release)$notes)))
})

core_of <- function(release) query(release, "SELECT name, added, first_r_version FROM rbase_core_members ORDER BY name")

test_that("a member with a new spelling keeps the stored dates, and the run tells of it until the file has it", {
  release <- withr::local_tempdir()
  lists <- fake_core_lists(c("Alice Smith", "Bob Jones", "Carol White", "Dan Brown"), "2020-01-01", "4.6.2")
  io <- function(lists, authors = FAKE_AUTHORS, env = parent.frame()) {
    out <- fake_io(releases = "4.6.2", core_lists = lists, env = env)
    out$authors_text <- function() authors
    out
  }
  run_day(io(lists), release)
  before <- core_of(release)
  respelt <- sub("Alice Smith", "Alice Smyth", FAKE_AUTHORS)
  got <- run_day(io(lists, respelt), release)
  expect_false(got$changed)
  expect_match(got$notes, "Alice Smyth.*Alice Smith.*data/core-lists.tsv", all = FALSE)
  expect_identical(core_of(release), before)

  lists$name[1] <- "Alice Smyth"
  got <- run_day(io(lists, respelt), release)
  expect_true(got$changed)
  expect_identical(got$notes, character())
  expect_identical(core_of(release)[1, ],
                   data.frame(name = "Alice Smyth", added = "2020-01-01", first_r_version = "4.6.2"))
})

test_that("a new member needs no line in the file, and keeps the day a run first saw them", {
  release <- withr::local_tempdir()
  lists <- fake_core_lists(c("Bob Jones", "Carol White", "Dan Brown"), "2020-01-01", "4.6.1")
  run_day(fake_io(releases = "4.6.1", core_lists = lists), release)
  expect_identical(core_of(release)$added[1], substr(now_utc(), 1, 10))
  con <- update_db(release)
  DBI::dbExecute(con, "UPDATE rbase_core_members SET added = '2026-02-02' WHERE name = 'Alice Smith'")
  DBI::dbDisconnect(con)
  got <- run_day(fake_io(releases = c("4.6.1", "4.6.2"), core_lists = lists,
                         core = list("4.6.2" = c("Alice Smith", "Bob Jones"))), release)
  expect_identical(got$notes, character())
  expect_identical(core_of(release)[1, ],
                   data.frame(name = "Alice Smith", added = "2026-02-02", first_r_version = "4.6.2"))
})

test_that("an AUTHORS that cannot be read holds up nothing, and is read again by the next run", {
  release <- withr::local_tempdir()
  lists <- fake_core_lists(c("Bob Jones", "Carol White", "Dan Brown"), "2020-01-01", "4.6.1")
  io <- function(core, env = parent.frame()) {
    fake_io(releases = c("4.6.1", "4.6.2"), core_lists = lists, core = list("4.6.2" = core), env = env)
  }
  got <- run_day(io(NA), release)
  expect_identical(got[1:2], list(changed = TRUE, remaining = 0L))
  expect_match(got$notes, "R 4.6.2.*AUTHORS.*currently consisting of", all = FALSE)
  expect_identical(core_of(release)$first_r_version[1], NA_character_)
  # The file has the lists up to 4.6.1, so nothing is asked of that release.
  expect_identical(query(release, "SELECT r_version FROM rbase_releases ORDER BY seq")$r_version, c("4.6.1", "4.6.2"))
  expect_false(any(grepl("4.6.1", got$notes, fixed = TRUE)))

  again <- io(c("Alice Smith", "Bob Jones"))
  got <- run_day(again, release)
  expect_true(got$changed)
  expect_identical(got$notes, character())
  expect_identical(again$downloaded(), "R-4.6.2.tar.gz")
  expect_identical(core_of(release)$first_r_version[1], "4.6.2")
  quiet <- io(c("Alice Smith", "Bob Jones"))
  expect_false(run_day(quiet, release)$changed)
  expect_identical(quiet$downloaded(), character())
})
