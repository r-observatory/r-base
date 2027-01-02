#!/usr/bin/env Rscript
# scripts/update.R: the daily run. It opens the prior r-base.db in out_dir (prior.R
# fetches it, with its manifest.json, from the `current` release; the first run has
# none), brings R Core, the accounts and the commits up to date, reads the releases
# not yet read, and writes the manifest.json to publish.
# Run: Rscript scripts/update.R out
#
# A release is read in three steps that cannot share one transaction (the copied
# writers open their own): its code rows, then its release rows, and last its read
# state. A run that dies in between reads the release again, and each step
# replaces what the one before it wrote.

UPDATE_DB <- "r-base.db"
UPDATE_MANIFEST <- "manifest.json"

# The tables this script owns. The copied writers create the code, dataset and
# text tables. Four are pipeline state, like rbase_read_state: rbase_attached, the
# packages each release attaches at start-up, kept so rbase_packages can be rebuilt
# from the stored releases; rbase_offered, the names a package offers in a release as
# a JSON array, which compare_exports() reads; rbase_core_listed, the members of R Core
# that the releases after those in data/core-lists.tsv list; and rbase_line_rules, the id
# of the rules that the lines in rbase_commit_lines were counted by.
ensure_update_tables <- function(con) {
  for (sql in c(
    'CREATE TABLE IF NOT EXISTS rbase_releases (r_version TEXT NOT NULL PRIMARY KEY,
       released TEXT, seq INTEGER, tarball TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_package_releases (package TEXT NOT NULL,
       r_version TEXT NOT NULL, title TEXT, description TEXT, license TEXT, depends TEXT,
       imports TEXT, suggests TEXT, enhances TEXT, needs_compilation TEXT, author TEXT,
       maintainer TEXT, PRIMARY KEY (package, r_version))',
    'CREATE TABLE IF NOT EXISTS rbase_recommended (r_version TEXT NOT NULL,
       package TEXT NOT NULL, version TEXT, bundle TEXT, PRIMARY KEY (r_version, package))',
    'CREATE TABLE IF NOT EXISTS rbase_attached (r_version TEXT NOT NULL,
       package TEXT NOT NULL, PRIMARY KEY (r_version, package))',
    'CREATE TABLE IF NOT EXISTS rbase_offered (package TEXT NOT NULL,
       version TEXT NOT NULL, names TEXT NOT NULL, PRIMARY KEY (package, version))',
    'CREATE TABLE IF NOT EXISTS rbase_packages (name TEXT NOT NULL PRIMARY KEY, title TEXT,
       description TEXT, license TEXT, first_r_version TEXT, first_released TEXT,
       attached INTEGER, current_r_version TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_authors (package TEXT NOT NULL, given TEXT, family TEXT,
       role TEXT, comment TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_core_members (name TEXT NOT NULL, given TEXT, family TEXT,
       status TEXT, "left" TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_core_listed (r_version TEXT NOT NULL,
       name TEXT NOT NULL, PRIMARY KEY (r_version, name))',
    'CREATE TABLE IF NOT EXISTS rbase_accounts (account TEXT NOT NULL PRIMARY KEY, name TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_commits (revision INTEGER NOT NULL PRIMARY KEY,
       sha TEXT, committed_at TEXT, account TEXT, subject TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_commit_packages (revision INTEGER NOT NULL,
       package TEXT NOT NULL, PRIMARY KEY (revision, package))',
    'CREATE TABLE IF NOT EXISTS rbase_commit_credits (revision INTEGER NOT NULL,
       name TEXT NOT NULL, words TEXT, PRIMARY KEY (revision, name))',
    'CREATE TABLE IF NOT EXISTS rbase_commit_lines (revision INTEGER NOT NULL, kind TEXT NOT NULL,
       files INTEGER, added INTEGER, deleted INTEGER, PRIMARY KEY (revision, kind))',
    'CREATE TABLE IF NOT EXISTS rbase_line_rules (rules TEXT NOT NULL PRIMARY KEY)',
    'CREATE TABLE IF NOT EXISTS rbase_release_tests (r_version TEXT NOT NULL, place TEXT NOT NULL,
       files INTEGER, lines INTEGER, checks INTEGER, saved_outputs INTEGER, PRIMARY KEY (r_version, place))')) {
    DBI::dbExecute(con, sql)
  }
  # Added later, so a database published before lacks them.
  add <- function(table, columns) {
    for (col in setdiff(names(columns), DBI::dbListFields(con, table))) {
      DBI::dbExecute(con, sprintf("ALTER TABLE %s ADD COLUMN %s %s", table, col, columns[[col]]))
    }
  }
  add("rbase_core_members", c(added = "TEXT", first_r_version = "TEXT", first_released = "TEXT",
                              last_r_version = "TEXT", last_released = "TEXT", on_first_list = "INTEGER"))
  add("rbase_accounts", c(shared = "INTEGER"))
  invisible(NULL)
}

# Replace the whole table.
replace_table <- function(con, table, df) {
  DBI::dbExecute(con, sprintf('DELETE FROM "%s"', table))
  if (!is.null(df) && nrow(df) > 0L) DBI::dbAppendTable(con, table, df)
  invisible(NULL)
}

# Replace the rows of the releases in `versions`.
replace_releases <- function(con, table, df, versions) {
  DBI::dbExecute(con, sprintf('DELETE FROM "%s" WHERE r_version = ?', table),
                 params = list(as.character(versions)))
  if (!is.null(df) && nrow(df) > 0L) DBI::dbAppendTable(con, table, df)
  invisible(NULL)
}

# Insert or replace commits by revision, and replace each one's packages and lines. With `rules`, the
# commits are all there are, and their lines, counted by these rules, replace the whole table.
upsert_commits <- function(con, commits, touched, lines, rules = NULL) {
  if (nrow(commits) == 0L) return(invisible(NULL))
  if (!is.null(rules) && nrow(lines) == 0L) {
    stop("the whole log was read and git listed no line in any of ", nrow(commits), " commits")
  }
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "INSERT OR REPLACE INTO rbase_commits
                         (revision, sha, committed_at, account, subject) VALUES (?, ?, ?, ?, ?)",
                   params = unname(as.list(commits[, c("revision", "sha", "committed_at",
                                                       "account", "subject")])))
    DBI::dbExecute(con, "DELETE FROM rbase_commit_packages WHERE revision = ?",
                   params = list(commits$revision))
    if (nrow(touched) > 0L) {
      DBI::dbExecute(con, "INSERT OR IGNORE INTO rbase_commit_packages (revision, package)
                           VALUES (?, ?)",
                     params = unname(as.list(touched[, c("revision", "package")])))
    }
    if (is.null(rules)) {
      DBI::dbExecute(con, "DELETE FROM rbase_commit_lines WHERE revision = ?", params = list(commits$revision))
    } else {
      replace_table(con, "rbase_commit_lines", NULL)
      replace_table(con, "rbase_line_rules", data.frame(rules = rules))
    }
    if (nrow(lines) > 0L) DBI::dbAppendTable(con, "rbase_commit_lines", lines)
  })
  invisible(NULL)
}

# Clean the subjects stored by earlier runs too, which had other rules or a shorter list of
# people left out.
# @return whether any was changed.
clean_stored_subjects <- function(con, clean) {
  stored <- DBI::dbGetQuery(con, "SELECT revision, subject FROM rbase_commits")
  now <- clean(stored$subject)
  changed <- which(now != stored$subject)
  if (length(changed)) {
    DBI::dbWithTransaction(con, DBI::dbExecute(
      con, "UPDATE rbase_commits SET subject = ? WHERE revision = ?",
      params = list(now[changed], stored$revision[changed])))
  }
  length(changed) > 0L
}

# What each line of data/not-listed.txt did in this run, by its number and not by the name,
# because the job summary is public too.
# @param commits data.frame(revision, subject), the stored and the fetched ones as they were.
left_out_notes <- function(left_out, corrections, commits) {
  if (nrow(left_out) == 0L) return(character())
  did <- vapply(seq_len(nrow(left_out)), function(i) {
    if (!is_full_name(left_out$name[i])) return("not applied. A full name is needed, not a single word.")
    has <- without_names(commits$subject, all_spellings(left_out$name[i], corrections)) != commits$subject
    n <- length(unique(commits$revision[has]))
    if (n == 0L) return("nothing to take out in this run.")
    sprintf("name taken out of %d subject%s.", n, if (n == 1L) "" else "s")
  }, "")
  refused <- startsWith(did, "not applied")
  cat(sprintf("::warning::data/not-listed.txt, line %d: %s\n", left_out$line[refused], did[refused]), sep = "")
  paste(c("What data/not-listed.txt did in this run. A line that did its work in an earlier run has nothing left to",
          "take out, and that is no fault. If a line is new, look at how the name is written.",
          "", sprintf("- Line %d: %s", left_out$line, did)), collapse = "\n")
}

# The commits run's start: a week before the newest stored one, or NULL for all history, when none
# is stored or the lines of those stored were not counted by these rules.
commits_since <- function(con, rules) {
  counted_by <- DBI::dbGetQuery(con, "SELECT rules FROM rbase_line_rules")$rules
  if (!identical(counted_by, rules)) return(NULL)
  newest <- DBI::dbGetQuery(con, "SELECT MAX(committed_at) AS m FROM rbase_commits")$m
  if (is.na(newest)) return(NULL)
  as.Date(substr(newest, 1, 10)) - 7
}

json_array <- function(x) as.character(jsonlite::toJSON(sort(unique(as.character(x))), auto_unbox = FALSE))

# The newest of some R versions by number.
newest_version <- function(v) v[which.max(numeric_version(v))]

# The releases each package has code for: data.frame(package, version).
stored_code <- function(con) {
  if (!"rbase_code_summary" %in% DBI::dbListTables(con)) {
    return(data.frame(package = character(), version = character()))
  }
  DBI::dbGetQuery(con, "SELECT package, version FROM rbase_code_summary")
}

# Each package's newest release with code, named by package.
newest_code <- function(con) {
  code <- stored_code(con)
  vapply(split(code$version, code$package), newest_version, character(1))
}

# Remove what an earlier read of a release wrote to the code tables, once a new read of it
# has worked: a package it no longer has code for would keep its old rows. The latest-only
# rows go when they are this release's. A release never read has none, and is left at the
# first line.
clear_code_rows <- function(con, version) {
  if (!version %in% stored_code(con)$version) return(invisible(NULL))
  keys <- data.frame(package = BASE_PACKAGES, version = version)
  DBI::dbWithTransaction(con, {
    for (t in c("rbase_code_summary", "rbase_functions", "rbase_call_edges", "rbase_code_churn",
                "rbase_api_history", "rbase_offered", "rbase_dataset_versions")) {
      .delete_by_version(con, t, keys)
    }
    for (t in c(DESCRIPTION_FIELDS_TABLE, RELEASE_NOTES_TABLE)) .delete_by_version(con, t, keys)
    DBI::dbExecute(con, "DELETE FROM rbase_datasets WHERE current_version = ?", params = list(version))
    .gc_dataset_contents(con)
  })
  invisible(NULL)
}

# One release's code rows, with which packages it is the newest release of. The exports
# added and removed are filled in later, by compare_exports().
write_code_rows <- function(con, a, version) {
  s <- a$summary
  if (nrow(s) == 0L) return(invisible(NULL))
  stored <- stored_code(con)
  packages <- unique(s$package)

  # The newest release each package has code for, this one included. The code of an
  # older release read later never replaces a newer release's latest-only rows.
  newest <- vapply(packages, function(p) {
    newest_version(c(stored$version[stored$package == p], version))
  }, character(1))
  latest <- packages[newest == version]

  keys <- unique(s[, c("package", "version")])
  upsert_versions(con, s, a$churn, a$api, a$functions, a$edges, keys, latest_pkgs = latest,
                  description_df = a$description_fields,
                  analyzer_version = if ("analyzer_version" %in% names(s)) s$analyzer_version[1] else NA_character_)
  DBI::dbAppendTable(con, "rbase_offered", a$offered)
  # Datasets come marked current for the release read. Only the newest analysed
  # release of a package stays so; the writer clears the others' links and writes
  # identity rows from whatever is marked current.
  ds <- a$datasets
  ds$is_current <- as.integer(ds$package %in% latest)
  upsert_dataset_versions(con, ds, row_keys = keys,
                          newest = stats::setNames(newest, packages), latest_pkgs = latest)
  invisible(NULL)
}

#' Work out the exports added and removed again, for the releases in `around` and for the
#' next newer release of each package after each of them. Everything comes from what is
#' stored, so the order releases are read in makes no difference.
#'
#' A release is compared with the package's previous one that has code. Added are the
#' functions it exports whose names the previous one did not offer, and removed those the
#' previous one exported whose names it does not offer. A function that becomes a
#' primitive or an alias, or that is exported again from another package, leaves the list
#' of functions and is still offered, so it is neither.
#'
#' Both arrays stay NULL when there is no release to compare with, when one of the two has
#' a NAMESPACE (n_exports known) and the other does not (the helpers it hides would read as
#' removed functions), and when a release between the two could name another one: it is
#' unread, or it shipped the package and the analyser failed on it.
#'
#' @param listed every release, oldest first.
#' @return how many rows changed.
compare_exports <- function(con, listed, around) {
  if (length(around) == 0L) return(0L)
  api <- DBI::dbGetQuery(con, "SELECT package, version, n_exports, exports_added, exports_removed
                               FROM rbase_api_history")
  shipped <- DBI::dbGetQuery(con, "SELECT package, r_version FROM rbase_package_releases")
  read <- DBI::dbGetQuery(con, "SELECT r_version FROM rbase_read_state")$r_version
  exported <- function(package, version) {
    DBI::dbGetQuery(con, "SELECT name FROM rbase_functions
                          WHERE package = ? AND version = ? AND exported = 1",
                    params = list(package, version))$name
  }
  offered <- function(package, version) {
    names <- DBI::dbGetQuery(con, "SELECT names FROM rbase_offered WHERE package = ? AND version = ?",
                             params = list(package, version))$names
    if (length(names)) as.character(jsonlite::fromJSON(names))
  }
  # Releases are handled by their place in `listed`.
  at <- function(versions) match(versions, listed)
  around <- at(around)
  changed <- 0L
  for (p in unique(api$package)) {
    rows <- api[api$package == p, , drop = FALSE]
    code <- at(rows$version)
    gaps <- setdiff(at(c(setdiff(listed, read), shipped$r_version[shipped$package == p])), code)
    newer <- vapply(around, function(r) min(code[code > r], Inf), numeric(1))
    for (i in which(code %in% c(around, newer))) {
      added <- removed <- NA_character_
      prev <- max(code[code < code[i]], -Inf)
      j <- match(prev, code)
      if (is.finite(prev) && !any(gaps > prev & gaps < code[i]) &&
            is.na(rows$n_exports[i]) == is.na(rows$n_exports[j])) {
        now <- offered(p, rows$version[i])
        was <- offered(p, rows$version[j])
        if (!is.null(now) && !is.null(was)) {
          added <- json_array(setdiff(intersect(exported(p, rows$version[i]), now), was))
          removed <- json_array(setdiff(intersect(exported(p, rows$version[j]), was), now))
        }
      }
      if (identical(c(added, removed), c(rows$exports_added[i], rows$exports_removed[i]))) next
      DBI::dbExecute(con, "UPDATE rbase_api_history SET exports_added = ?, exports_removed = ?
                           WHERE package = ? AND version = ?",
                     params = list(added, removed, p, rows$version[i]))
      changed <- changed + 1L
    }
  }
  changed
}

# The releases whose outcome is a failure of the analyser, whole or for some packages,
# oldest first. "not analysed: before X" is a choice, not a failure.
analyser_failures <- function(con) {
  f <- DBI::dbGetQuery(con, "SELECT r_version, outcome FROM rbase_read_state
                             WHERE outcome <> 'ok' AND outcome NOT LIKE 'not analysed:%'")
  f <- f[order(numeric_version(f$r_version)), , drop = FALSE]
  rownames(f) <- NULL
  f
}

# The versions in a workflow input, separated by commas or spaces.
split_versions <- function(text) {
  v <- strsplit(text, "[,[:space:]]+")[[1]]
  v[nzchar(v)]
}

# Everything that is rebuilt from the stored releases.
rebuild_from_releases <- function(con) {
  rels <- DBI::dbGetQuery(con, "SELECT r_version, released, seq, tarball FROM rbase_releases ORDER BY seq")
  pr <- DBI::dbGetQuery(con, "SELECT * FROM rbase_package_releases")
  rec <- DBI::dbGetQuery(con, "SELECT * FROM rbase_recommended ORDER BY r_version, package")
  att <- DBI::dbGetQuery(con, "SELECT * FROM rbase_attached ORDER BY r_version, package")
  if (nrow(rels) == 0L) return(invisible(NULL))
  reads <- lapply(rels$r_version, function(v) {
    r <- rec[rec$r_version == v, , drop = FALSE]
    list(packages = pr[pr$r_version == v, PACKAGE_COLUMNS, drop = FALSE],
         recommended = r[, c("r_version", "package", "version"), drop = FALSE],
         attached = att$package[att$r_version == v],
         bundled = r$package[!is.na(r$bundle)])
  })
  t <- tarball_tables(reads, rels)
  DBI::dbWithTransaction(con, {
    replace_table(con, "rbase_packages", t$rbase_packages)
    replace_table(con, "rbase_authors", if (nrow(pr)) package_authors(pr))
  })
  invisible(NULL)
}

# Read who is in R Core from each release after those in data/core-lists.tsv that has no list
# yet. A release whose AUTHORS cannot be read is stored without one, and tried again by every
# run. This downloads a new release a second time, once.
# @return what a person has to look at.
read_core_lists <- function(con, io, releases, lists) {
  covered <- lists$last_release[nzchar(lists$last_release)]
  if (length(covered) == 0L) return(character())
  open <- DBI::dbGetQuery(con, "SELECT r_version, tarball FROM rbase_releases
                                WHERE r_version NOT IN (SELECT r_version FROM rbase_core_listed) ORDER BY seq")
  open <- open[numeric_version(open$r_version) > max(numeric_version(covered)), ]
  unlist(lapply(seq_len(nrow(open)), function(i) {
    v <- open$r_version[i]
    tryCatch({
      path <- download_with_retries(io, open$tarball[i])
      on.exit(unlink(path))
      replace_releases(con, "rbase_core_listed", data.frame(r_version = v, name = read_core(path)), v)
      NULL
    }, error = function(e) {
      sprintf("R %s: the members of R Core could not be read from its AUTHORS, and the next run tries again: %s",
              v, one_line(conditionMessage(e)))
    })
  }))
}

# Count the tests of the releases that were stored before tests were counted. A release that cannot
# be read is tried again by every run. This downloads each of them once more. CRAN's mirror turns
# away whoever asks for many tarballs in a row (HTTP 429), so there is a wait between two.
# @return what a person has to look at.
read_missing_tests <- function(con, io) {
  open <- DBI::dbGetQuery(con, "SELECT r_version, tarball FROM rbase_releases
                                WHERE r_version NOT IN (SELECT r_version FROM rbase_release_tests) ORDER BY seq")
  unlist(lapply(seq_len(nrow(open)), function(i) {
    v <- open$r_version[i]
    if (i > 1L && !is.null(io$rest)) io$rest()
    tryCatch({
      path <- download_with_retries(io, open$tarball[i])
      on.exit(unlink(path))
      replace_releases(con, "rbase_release_tests", read_release_tests(path, v), v)
      NULL
    }, error = function(e) {
      sprintf("R %s: its tests could not be counted, and the next run tries again: %s", v, one_line(conditionMessage(e)))
    })
  }))
}

# Rewrite R Core and the credits, which need the releases and the commits stored.
# R's AUTHORS has never dropped a member: one who leaves is listed as a former one. So when a stored
# name is gone and another is new, it is most likely the same person with a new spelling, and
# the stored rows stay until data/core-lists.tsv has it.
# @return what a person has to look at.
write_people <- function(con, members, files, releases) {
  stored <- DBI::dbGetQuery(con, "SELECT * FROM rbase_core_members")
  gone <- setdiff(stored$name, members$name)
  new <- setdiff(members$name, c(files$core_lists$name, stored$name))
  notes <- character()
  if (length(gone) && length(new)) {
    members <- stored
    notes <- one_line(sprintf(paste(
      "R's AUTHORS has %s, whom the data do not know, and no longer has %s. rbase_core_members stays as it",
      "was. For a new spelling, change the name in data/core-lists.tsv and data/accounts.tsv. For a new",
      "member, add a line."),
      paste(new, collapse = ", "), paste(gone, collapse = ", ")))
  } else {
    listed <- DBI::dbGetQuery(con, "SELECT r_version, name FROM rbase_core_listed")
    members <- members_listed(members, files$core_lists, listed, releases, stored)
  }
  first_commits <- DBI::dbGetQuery(con, "SELECT a.name, MIN(c.committed_at) AS date FROM rbase_accounts a
                                         JOIN rbase_commits c ON c.account = a.account
                                         WHERE a.name IS NOT NULL GROUP BY a.name")
  commits <- DBI::dbGetQuery(con, "SELECT revision, committed_at, subject FROM rbase_commits ORDER BY revision")
  credits <- commit_credits(commits, files$corrections, core_terms(members, first_commits))
  credited <- DBI::dbGetQuery(con, "SELECT DISTINCT name FROM rbase_commit_credits")$name
  DBI::dbWithTransaction(con, {
    replace_table(con, "rbase_core_members", members)
    replace_table(con, "rbase_commit_credits", credits)
  })
  c(notes, people_to_check(con, credited))
}

# Who is credited and was not among `credited` before, so that a wrong name is seen, and the
# accounts that data/accounts.tsv does not have. The first run finds everybody, and says nothing.
people_to_check <- function(con, credited) {
  # SQLite takes `subject` from the row that MIN() found.
  first <- DBI::dbGetQuery(con, "SELECT k.name, MIN(k.revision) AS revision, c.subject
                                 FROM rbase_commit_credits k JOIN rbase_commits c ON c.revision = k.revision
                                 GROUP BY k.name ORDER BY k.name")
  first <- first[!first$name %in% credited, ]
  unknown <- DBI::dbGetQuery(con, "SELECT DISTINCT account FROM rbase_commits
                                   WHERE account NOT IN (SELECT account FROM rbase_accounts) ORDER BY account")$account
  c(if (length(credited) && nrow(first)) {
      paste(c("Credited for the first time. If one is no person, or a person who has another spelling here,",
              "add a line to data/credit-names.tsv.",
              "", "```", one_line(sprintf("%s: r%d, %s", first$name, first$revision, first$subject)), "```"),
            collapse = "\n")
    },
    if (length(unknown)) {
      paste("Accounts that are not in data/accounts.tsv:", one_line(paste(unknown, collapse = ", ")))
    })
}

# What decides whether the database is worth publishing: the tables rewritten every
# run, the subjects of the commits, how many packages they touched, their lines, and the
# tests of the releases. Read state is left out; it changes only when a release is read,
# and that counts on its own.
change_snapshot <- function(con) {
  read <- function(t) DBI::dbGetQuery(con, sprintf("SELECT * FROM %s ORDER BY rowid", t))
  c(lapply(c("rbase_releases", "rbase_package_releases", "rbase_recommended", "rbase_packages",
             "rbase_authors", "rbase_core_members", "rbase_core_listed", "rbase_accounts",
             "rbase_commit_credits", "rbase_line_rules"), read),
    DBI::dbGetQuery(con, "SELECT subject FROM rbase_commits ORDER BY revision"),
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM rbase_commit_packages"),
    DBI::dbGetQuery(con, "SELECT * FROM rbase_commit_lines ORDER BY revision, kind"),
    DBI::dbGetQuery(con, "SELECT * FROM rbase_release_tests ORDER BY r_version, place"))
}

# Stop when today's list is short: it holds no release, or lacks one that is stored.
# `seq`, the current release and `complete` all come from the list, so a short one would
# be published as a shorter history.
check_release_list <- function(con, releases) {
  if (nrow(releases) == 0L) stop("no release in CRAN's folders is in r-hub's list or data/extra-releases.tsv")
  stored <- DBI::dbGetQuery(con, "SELECT r_version FROM rbase_releases
                                  UNION SELECT r_version FROM rbase_read_state")$r_version
  gone <- setdiff(stored, releases$r_version)
  if (length(gone)) {
    stop("stored already, and missing today from CRAN's folders, or from both r-hub's list and ",
         "data/extra-releases.tsv: R ", paste(gone[order(numeric_version(gone))], collapse = ", "))
  }
  invisible(NULL)
}

#' One daily run.
#'
#' @param io list of functions the run reads the outside world through, so tests can
#'   replace them: rhub(), listings(majors), download(file) -> local path, authors_text(),
#'   commits(since_date) -> list(commits, touched, lines), analyzer(path, r_version, released),
#'   and optionally extra_releases() (default the function of that name), accounts()
#'   (default account_names()), people() (default people_files()),
#'   line_rules() (default the function of that name), pause(n), the wait after a download's
#'   n-th failure, rest(), the wait between the downloads for the tests, and dictionary(),
#'   the rows of data_dictionary (default none).
#' @param out_dir where the published r-base.db and manifest.json are (if any) and
#'   where this run's are left.
#' @param budget_releases the most releases to read this run.
#' @param reread releases to read again in this run, whatever the budget. A name that is
#'   not in the list of releases stops the run at once; one that cannot be read again stops
#'   it after the last release, with no manifest and so nothing to publish.
#' @return list(changed, remaining, notes): whether the database differs from the prior
#'   one, how many releases are still unread, and what a person has to look at, as
#'   paragraphs for the job summary.
run_update <- function(io, out_dir, budget_releases = 40L, reread = character()) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  db_path <- file.path(out_dir, UPDATE_DB)
  existed <- file.exists(db_path)
  # What is published, described before this run opens the file and rewrites it. Its
  # manifest is taken out of out_dir until this run writes one: scripts/publish.R needs a
  # manifest, so what a stopped run leaves behind cannot be published.
  prior <- if (existed) describe_db(db_path)
  published <- take_manifest(out_dir)
  con <- open_or_init_db(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .ensure_dataset_tables(con)
  ensure_update_tables(con)
  before <- change_snapshot(con)

  # The network-bound parts first, the release list before all: if one fails, no
  # release has been read yet.
  rhub <- io$rhub()
  listing <- io$listings(release_majors(rhub))$listing
  extra <- if (!is.null(io$extra_releases)) io$extra_releases() else extra_releases()
  releases <- r_releases(listing, rhub, extra)
  notes <- sprintf("data/extra-releases.tsv: CRAN has no tarball of R %s, so its line does nothing.",
                   extra_without_tarball(extra, listing, rhub))
  cat(sprintf("::warning::%s\n", notes), sep = "")
  check_release_list(con, releases)
  reread <- unique(reread)
  unknown <- setdiff(reread, releases$r_version)
  if (length(unknown)) {
    stop("asked to read again, and not in the list of releases: ", paste(unknown, collapse = ", "))
  }
  members <- parse_authors_file(io$authors_text())
  accounts <- if (!is.null(io$accounts)) io$accounts() else account_names()
  replace_table(con, "rbase_accounts", accounts[, c("account", "name", "shared")])
  people <- if (!is.null(io$people)) io$people() else people_files()
  left_out <- all_spellings(Filter(is_full_name, people$left_out$name), people$corrections)
  clean <- function(text) without_names(without_addresses(text), left_out)
  rules <- if (!is.null(io$line_rules)) io$line_rules() else line_rules()
  since <- commits_since(con, rules)
  got <- io$commits(since)
  notes <- c(notes, left_out_notes(people$left_out, people$corrections,
                                   rbind(DBI::dbGetQuery(con, "SELECT revision, subject FROM rbase_commits"),
                                         got$commits[c("revision", "subject")])))
  # The stored ones first: the commits of the last week come again, and replace theirs.
  cleaned <- clean_stored_subjects(con, clean)
  got$commits$subject <- clean(got$commits$subject)
  upsert_commits(con, got$commits, got$touched, got$lines, rules = if (is.null(since)) rules)

  # r_releases numbers the full list; keep stored releases in step.
  stored <- DBI::dbGetQuery(con, "SELECT r_version FROM rbase_releases")$r_version
  known <- releases[releases$r_version %in% stored, , drop = FALSE]
  if (nrow(known)) {
    DBI::dbExecute(con, "UPDATE rbase_releases SET seq = ? WHERE r_version = ?",
                   params = list(as.integer(known$seq), known$r_version))
  }
  # To be read again is to be unread. A run that cannot read one of these stops below, so
  # no database is published in which a release has lost the mark that it was read.
  forget <- function(versions) {
    if (length(versions)) {
      DBI::dbExecute(con, "DELETE FROM rbase_read_state WHERE r_version = ?", params = list(versions))
    }
  }
  forget(reread)
  unread <- function() {
    setdiff(releases$r_version, DBI::dbGetQuery(con, "SELECT r_version FROM rbase_read_state")$r_version)
  }
  pending <- unread()
  asked <- pending %in% reread
  todo <- pending[asked | cumsum(!asked) <= budget_releases - sum(asked)]

  n_read <- 0L
  because <- character()   # the release asked for that led to reading another, named by the other
  failed <- character()    # why a release could not be read again, named by the release
  while (length(todo)) {
    v <- todo[1]
    todo <- todo[-1]
    rel <- releases[releases$r_version == v, , drop = FALSE]
    got <- fetch_release(io, rel)
    if (is.null(got$failed)) {
      got <- c(got, store_release(con, io, rel, got))
      unlink(got$paths)
    } else if (!v %in% c(reread, names(because))) {
      message(sprintf("R %s: %s; left for the next run", v, got$failed))
      next
    }
    if (!is.null(got$failed)) {
      message(sprintf("R %s: could not be read again: %s", v, got$failed))
      failed[v] <- got$failed
      next
    }
    n_read <- n_read + 1L
    # When the newest code of a package has gone with this read, the release before it
    # is the newest again. Its latest-only rows are not stored, so it is read again too.
    fallback <- setdiff(got$fallback, names(failed))
    forget(fallback)
    because[setdiff(fallback, reread)] <- if (v %in% names(because)) because[[v]] else v
    pending <- union(pending, fallback)
    todo <- union(todo, fallback)
  }
  if (length(failed)) stop_unread(failed, because)

  rebuild_from_releases(con)
  notes <- c(notes, read_missing_tests(con, io), read_core_lists(con, io, releases, people$core_lists),
             write_people(con, members, people, releases))
  # SQLite keeps an old text in the space its row leaves, so write the file anew.
  if (cleaned) DBI::dbExecute(con, "VACUUM")
  compared <- compare_exports(con, releases$r_version, around = pending)
  remaining <- length(unread())
  failures <- analyser_failures(con)
  changed <- !existed || n_read > 0L || compared > 0L || !identical(before, change_snapshot(con))
  # A changed description goes out with the next database that is published. It is no reason
  # to publish one.
  if (changed) write_dictionaries(stats::setNames(list(con), UPDATE_DB), io$dictionary)
  DBI::dbDisconnect(con)
  on.exit()
  write_manifest(out_dir, published, prior, changed = changed, complete = remaining == 0L,
                 failures = failures)
  list(changed = changed, remaining = remaining, notes = notes)
}

# Stop the run for the releases that could not be read again, naming each with its reason.
# simpleError(), because stop() cuts a long message short.
stop_unread <- function(failed, because) {
  failed <- failed[order(numeric_version(names(failed)))]
  why <- ifelse(names(failed) %in% names(because),
                sprintf(" (read again because of R %s)", because[names(failed)]), "")
  stop(simpleError(paste(c(
    "a release could not be read again, so nothing is published and the published rows stay as they are.",
    sprintf("R %s%s: %s", names(failed), why, one_line(failed)),
    paste("To go on, run the workflow again without them in `reread`. For one read again because of",
          "another, leave out the other.")), collapse = "\n")))
}

# Try a download three times.
download_with_retries <- function(io, file) {
  pause <- if (is.null(io$pause)) function(n) NULL else io$pause
  with_retries(function() io$download(file), attempts = 3L, pause = pause)
}

# Download a release and read its tarball.
# @return list(paths, read, tests), or list(failed), why it could not be.
fetch_release <- function(io, rel) {
  paths <- character()
  tryCatch({
    paths <- download_with_retries(io, rel$tarball)
    if (!is.na(rel$recommended_tarball)) paths <- c(paths, download_with_retries(io, rel$recommended_tarball))
    list(paths = paths, read = read_tarball(paths[1], rel$r_version, paths[2]),
         tests = read_release_tests(paths[1], rel$r_version))
  }, error = function(e) {
    unlink(paths)
    list(failed = paste("could not be downloaded or read:", conditionMessage(e)))
  })
}

# The datasets kept as R scripts that have values stored for a release and none in `datasets`, a
# new read of it: their script failed, or did not make them this time. Named package::name.
lost_script_values <- function(con, version, datasets) {
  stored <- DBI::dbGetQuery(con, "SELECT package || '::' || name AS name FROM rbase_dataset_versions
                                  WHERE version = ? AND format = 'script' AND content_id IS NOT NULL
                                  ORDER BY package, name", params = list(version))$name
  read <- datasets[!is.na(datasets$content_fp), , drop = FALSE]
  setdiff(stored, paste0(read$package, "::", read$name))
}

# Analyse one fetched release and replace all its rows: code, release tables, read state.
# A release that has code keeps every row when the analyser fails on it or on one of its
# packages, or when a script that gave a dataset its values gives none; one that has no code
# gets the failure as its outcome.
# @return list(failed), why the release was kept as it was, or list(fallback), the releases
#   that became the newest with code of a package, because this one no longer has code for it.
store_release <- function(con, io, rel, got) {
  v <- rel$r_version
  was_newest <- names(which(newest_code(con) == v))
  a <- NULL
  state <- data.frame(r_version = v, read_at = now_utc(), analyzer_version = NA_character_,
                      outcome = "ok", stringsAsFactors = FALSE)
  if (numeric_version(v) < numeric_version(FIRST_ANALYSED)) {
    state$outcome <- sprintf("not analysed: before %s", FIRST_ANALYSED)
  } else {
    a <- tryCatch(io$analyzer(got$paths[1], v, rel$released), error = function(e) e)
    if (inherits(a, "condition")) {
      state$outcome <- paste("analyser failed:", conditionMessage(a))
      a <- NULL
    } else {
      state <- a$read_state
    }
    if (state$outcome != "ok" && v %in% stored_code(con)$version) return(list(failed = state$outcome))
    lost <- lost_script_values(con, v, a$datasets)
    if (length(lost)) {
      return(list(failed = sprintf("no values any more for %s; the log says which data script could not be run",
                                   paste(lost, collapse = ", "))))
    }
  }
  clear_code_rows(con, v)
  if (!is.null(a)) write_code_rows(con, a, v)

  t <- tarball_tables(list(got$read), rel)
  DBI::dbWithTransaction(con, {
    replace_releases(con, "rbase_releases", t$rbase_releases, v)
    replace_releases(con, "rbase_package_releases", t$rbase_package_releases, v)
    rec <- t$rbase_recommended
    rec$bundle <- as.character(rec$bundle)
    replace_releases(con, "rbase_recommended", rec, v)
    replace_releases(con, "rbase_attached", if (length(got$read$attached)) {
      data.frame(r_version = v, package = unique(got$read$attached), stringsAsFactors = FALSE)
    }, v)
    replace_releases(con, "rbase_release_tests", got$tests, v)
  })
  write_read_state(con, state[, .READ_STATE_COLS])
  now <- newest_code(con)
  list(fallback = setdiff(unname(now[names(now) %in% was_newest]), v))
}

# A database file's size, hash and rows per table, read without changing it.
describe_db <- function(db_path) {
  con <- DBI::dbConnect(RSQLite::SQLite(), db_path, flags = RSQLite::SQLITE_RO)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  names <- DBI::dbGetQuery(con, "SELECT name FROM sqlite_master
                                 WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name")$name
  tables <- lapply(stats::setNames(names, names), function(t) {
    DBI::dbGetQuery(con, sprintf('SELECT COUNT(*) AS n FROM "%s"', t))$n
  })
  list(db_bytes = file.size(db_path), db_sha256 = file_sha256(db_path), tables = tables)
}

# Read the manifest in out_dir and remove it.
# @return its fields, or NULL when there is none or it cannot be read.
take_manifest <- function(out_dir) {
  path <- file.path(out_dir, UPDATE_MANIFEST)
  got <- tryCatch(jsonlite::read_json(path), error = function(e) NULL, warning = function(w) NULL)
  unlink(path)
  got
}

#' Write the manifest to publish. It describes the database that will be on the release
#' after this run: this run's when it changed, and otherwise the published one, `prior`,
#' which this run's file no longer matches byte for byte. An unchanged run keeps the
#' published manifest, `published`, or writes a new one when that is missing or describes
#' another file, as after a publish that stopped between the two uploads.
write_manifest <- function(out_dir, published, prior, changed, complete, failures) {
  now <- now_utc()
  describe <- function(db) c(list(db_filename = UPDATE_DB), db, list(generated_at = now))
  manifest <- if (changed) {
    describe(describe_db(file.path(out_dir, UPDATE_DB)))
  } else if (is.list(published) && identical(published$db_sha256, prior$db_sha256)) {
    published
  } else {
    describe(prior)
  }
  manifest$complete <- complete
  manifest$analyser_failures <- failures
  manifest$changed <- changed
  manifest$last_checked <- now
  jsonlite::write_json(manifest, file.path(out_dir, UPDATE_MANIFEST), auto_unbox = TRUE, pretty = TRUE)
  invisible(manifest)
}

# Someone else's words, kept to one line of a code block in the job summary.
one_line <- function(text) gsub("`", "'", gsub("[[:space:]]+", " ", text), fixed = TRUE)

# Say in the job summary what is left to do: the releases unread, and those a person has
# to ask for.
write_summary <- function(path, out_dir, remaining) {
  add_to_summary(path, sprintf("Releases left to read: %d", remaining))
  failures <- jsonlite::fromJSON(file.path(out_dir, UPDATE_MANIFEST))$analyser_failures
  if (NROW(failures) == 0L) return(invisible(NULL))
  add_to_summary(path, "",
                 sprintf("The analyser failed on %d. To read one again, run the workflow with it in `reread`.",
                         nrow(failures)),
                 "", "```", sprintf("R %s: %s", failures$r_version, one_line(failures$outcome)), "```")
}

# Download a file, or leave none: download.file() only warns when fewer bytes came than
# the server promised.
download_whole <- function(url, dest) {
  failed <- function(e) {
    unlink(dest)
    stop(sprintf("could not download %s: %s", url, conditionMessage(e)), call. = FALSE)
  }
  tryCatch(utils::download.file(url, dest, mode = "wb", quiet = TRUE), error = failed, warning = failed)
  dest
}

# The real outside world.
real_io <- function() {
  options(timeout = max(600, getOption("timeout")))
  list(
    listings = function(majors) read_listings(majors),
    rhub = function() jsonlite::fromJSON(RHUB_VERSIONS_URL, simplifyVector = FALSE),
    download = function(file) {
      major <- sub("\\..*$", "", sub("^R-", "", file))
      download_whole(sprintf("%s/R-%s/%s", CRAN_BASE, major, file), tempfile(fileext = paste0("-", file)))
    },
    pause = function(n) Sys.sleep(15 * n),
    rest = function() Sys.sleep(3),
    authors_text = function() readLines(AUTHORS_URL, warn = FALSE),
    commits = function(since_date) read_commits("https://github.com/wch/r-source", since_date),
    analyzer = analyze_release,
    dictionary = function() stream_dictionary("dictionary.csv", "rbase_"))
}

if (sys.nframe() == 0L) {
  for (f in c("config", "helpers", "releases", "tarball", "people", "credits", "commit_lines", "commits",
              "context", "binary")) {
    source(file.path("scripts", paste0(f, ".R")))
  }
  for (f in sort(list.files("scripts/metrics", pattern = "\\.R$", full.names = TRUE))) source(f)
  for (f in c("release_text", "export", "r_code", "release_tests", "data_scripts", "analyze",
              "dictionary", "analyzer_dictionary")) source(file.path("scripts", paste0(f, ".R")))
  args <- commandArgs(trailingOnly = TRUE)
  out <- if (length(args) >= 1L) args[1L] else "out"
  summary_path <- Sys.getenv("GITHUB_STEP_SUMMARY")
  quit(save = "no", status = exit_status("The daily run stopped", summary_path, function() {
    res <- run_update(real_io(), out, reread = split_versions(Sys.getenv("REREAD")))
    cat(sprintf("changed: %s; releases left to read: %d\n", res$changed, res$remaining))
    write_summary(summary_path, out, res$remaining)
    if (length(res$notes)) add_to_summary(summary_path, paste0("\n", res$notes))
  }))
}
