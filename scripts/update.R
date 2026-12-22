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

# The tables this script owns. The copied writers create the code, dataset and
# text tables. rbase_attached is pipeline state, like rbase_read_state: the
# packages each release attaches at start-up, kept so rbase_packages can be
# rebuilt from the stored releases.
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
    'CREATE TABLE IF NOT EXISTS rbase_packages (name TEXT NOT NULL PRIMARY KEY, title TEXT,
       description TEXT, license TEXT, first_r_version TEXT, first_released TEXT,
       attached INTEGER, current_r_version TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_authors (package TEXT NOT NULL, given TEXT, family TEXT,
       role TEXT, comment TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_core_members (name TEXT NOT NULL, given TEXT, family TEXT,
       status TEXT, "left" TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_accounts (account TEXT NOT NULL PRIMARY KEY, name TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_commits (revision INTEGER NOT NULL PRIMARY KEY,
       sha TEXT, committed_at TEXT, account TEXT, subject TEXT)',
    'CREATE TABLE IF NOT EXISTS rbase_commit_packages (revision INTEGER NOT NULL,
       package TEXT NOT NULL, PRIMARY KEY (revision, package))')) {
    DBI::dbExecute(con, sql)
  }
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

# Insert or replace commits by revision, and replace each one's packages.
upsert_commits <- function(con, commits, touched) {
  if (nrow(commits) == 0L) return(invisible(NULL))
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
  })
  invisible(NULL)
}

# The commits run's start: a week before the newest stored one, or NULL for all history.
commits_since <- function(con) {
  newest <- DBI::dbGetQuery(con, "SELECT MAX(committed_at) AS m FROM rbase_commits")$m
  if (is.na(newest)) return(NULL)
  as.Date(substr(newest, 1, 10)) - 7
}

json_array <- function(x) as.character(jsonlite::toJSON(sort(unique(as.character(x))), auto_unbox = FALSE))

# The newest of some R versions by number.
newest_version <- function(v) v[which.max(numeric_version(v))]

# One release's code rows, with the four things one tarball cannot know. Reads
# what is stored for the package's other releases. `unread` holds the listed
# releases not yet read.
write_code_rows <- function(con, a, version, unread = character()) {
  s <- a$summary
  if (nrow(s) == 0L) return(invisible(NULL))
  has <- function(t) t %in% DBI::dbListTables(con)
  stored <- if (has("rbase_code_summary")) {
    DBI::dbGetQuery(con, "SELECT package, version FROM rbase_code_summary")
  } else {
    data.frame(package = character(), version = character())
  }
  packages <- unique(s$package)

  # The newest release each package has code for, this one included. The code of an
  # older release read later never replaces a newer release's latest-only rows.
  newest <- vapply(packages, function(p) {
    newest_version(c(stored$version[stored$package == p], version))
  }, character(1))
  latest <- packages[newest == version]

  # Exports added and removed against the package's previous analysed release.
  # Both stay NULL on its first, when a newer release is already stored, when a
  # release between the two is still unread, and when one of the two has a
  # NAMESPACE (n_exports known) and the other does not: the helpers it hides
  # would read as removed functions.
  api <- a$api
  for (i in seq_len(nrow(api))) {
    p <- api$package[i]
    before <- stored$version[stored$package == p]
    if (any(numeric_version(before) > numeric_version(version))) next
    before <- before[numeric_version(before) < numeric_version(version)]
    if (!length(before)) next
    prev <- newest_version(before)
    gap <- numeric_version(unread) > numeric_version(prev) &
      numeric_version(unread) < numeric_version(version)
    if (any(gap)) next
    prev_n <- if (has("rbase_api_history")) {
      DBI::dbGetQuery(con, "SELECT n_exports FROM rbase_api_history WHERE package = ? AND version = ?",
                      params = list(p, prev))$n_exports
    } else {
      integer()
    }
    if (length(prev_n) != 1L || is.na(prev_n) != is.na(api$n_exports[i])) next
    was <- DBI::dbGetQuery(con, "SELECT name FROM rbase_functions
                                 WHERE package = ? AND version = ? AND exported = 1",
                           params = list(p, prev))$name
    now <- a$functions$name[a$functions$package == p & a$functions$exported %in% TRUE]
    api$exports_added[i] <- json_array(setdiff(now, was))
    api$exports_removed[i] <- json_array(setdiff(was, now))
  }

  keys <- unique(s[, c("package", "version")])
  upsert_versions(con, s, a$churn, api, a$functions, a$edges, keys, latest_pkgs = latest,
                  description_df = a$description_fields,
                  analyzer_version = if ("analyzer_version" %in% names(s)) s$analyzer_version[1] else NA_character_)
  # Datasets come marked current for the release read. Only the newest analysed
  # release of a package stays so; the writer clears the others' links and writes
  # identity rows from whatever is marked current.
  ds <- a$datasets
  ds$is_current <- as.integer(ds$package %in% latest)
  upsert_dataset_versions(con, ds, row_keys = keys,
                          newest = stats::setNames(newest, packages), latest_pkgs = latest)
  invisible(NULL)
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

# What decides whether the database is worth publishing: the tables rewritten
# every run, and how many commits there are. Read state is left out; it changes
# only when a release is read, and that counts on its own.
change_snapshot <- function(con) {
  read <- function(t) DBI::dbGetQuery(con, sprintf("SELECT * FROM %s ORDER BY rowid", t))
  c(lapply(c("rbase_releases", "rbase_package_releases", "rbase_recommended", "rbase_packages",
             "rbase_authors", "rbase_core_members", "rbase_accounts"), read),
    lapply(c("rbase_commits", "rbase_commit_packages"), function(t) {
      DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", t))$n
    }))
}

# Stop when today's list is short: it holds no release, or lacks one that is stored.
# `seq`, the current release and `complete` all come from the list, so a short one would
# be published as a shorter history.
check_release_list <- function(con, releases) {
  if (nrow(releases) == 0L) stop("no release is in both CRAN's folders and r-hub's list")
  stored <- DBI::dbGetQuery(con, "SELECT r_version FROM rbase_releases
                                  UNION SELECT r_version FROM rbase_read_state")$r_version
  gone <- setdiff(stored, releases$r_version)
  if (length(gone)) {
    stop("stored already, and missing from today's list of CRAN's folders and r-hub: R ",
         paste(gone[order(numeric_version(gone))], collapse = ", "))
  }
  invisible(NULL)
}

#' One daily run.
#'
#' @param io list of functions the run reads the outside world through, so tests can
#'   replace them: rhub(), listings(majors), download(file) -> local path, authors_text(),
#'   commits(since_date) -> list(commits, touched), analyzer(path, r_version, released),
#'   and optionally accounts() (default account_names()).
#' @param out_dir where the published r-base.db and manifest.json are (if any) and
#'   where this run's are left.
#' @param budget_releases the most releases to read this run.
#' @return list(changed, remaining): whether the database differs from the prior
#'   one, and how many releases are still unread.
run_update <- function(io, out_dir, budget_releases = 40L) {
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  db_path <- file.path(out_dir, UPDATE_DB)
  existed <- file.exists(db_path)
  # What is published, described before this run opens the file and rewrites it.
  prior <- if (existed) describe_db(db_path)
  con <- open_or_init_db(db_path)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  .ensure_dataset_tables(con)
  ensure_update_tables(con)
  before <- change_snapshot(con)

  # The network-bound parts first, the release list before all: if one fails, no
  # release has been read yet.
  rhub <- io$rhub()
  releases <- r_releases(io$listings(release_majors(rhub))$listing, rhub)
  check_release_list(con, releases)
  members <- parse_authors_file(io$authors_text())
  replace_table(con, "rbase_core_members", members[, c("name", "given", "family", "status", "left")])
  accounts <- if (!is.null(io$accounts)) io$accounts() else account_names()
  replace_table(con, "rbase_accounts", accounts[, c("account", "name")])
  got <- io$commits(commits_since(con))
  upsert_commits(con, got$commits, got$touched)

  # r_releases numbers the full list; keep stored releases in step.
  stored <- DBI::dbGetQuery(con, "SELECT r_version FROM rbase_releases")$r_version
  known <- releases[releases$r_version %in% stored, , drop = FALSE]
  if (nrow(known)) {
    DBI::dbExecute(con, "UPDATE rbase_releases SET seq = ? WHERE r_version = ?",
                   params = list(as.integer(known$seq), known$r_version))
  }
  read_versions <- DBI::dbGetQuery(con, "SELECT r_version FROM rbase_read_state")$r_version
  pending <- releases[!releases$r_version %in% read_versions, , drop = FALSE]
  todo <- utils::head(pending, budget_releases)

  n_read <- 0L
  for (i in seq_len(nrow(todo))) {
    rel <- todo[i, , drop = FALSE]
    v <- rel$r_version
    paths <- character()
    done <- tryCatch({
      path <- io$download(rel$tarball)
      paths <- path
      rec_path <- NA_character_
      if (!is.na(rel$recommended_tarball)) {
        rec_path <- io$download(rel$recommended_tarball)
        paths <- c(paths, rec_path)
      }
      read <- read_tarball(path, v, rec_path)
      TRUE
    }, error = function(e) {
      message(sprintf("R %s: could not be downloaded or read, left for the next run: %s",
                      v, conditionMessage(e)))
      FALSE
    })
    if (!done) {
      unlink(paths)
      next
    }

    state <- data.frame(r_version = v, read_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                        analyzer_version = NA_character_, outcome = "ok", stringsAsFactors = FALSE)
    if (numeric_version(v) < numeric_version(FIRST_ANALYSED)) {
      state$outcome <- sprintf("not analysed: before %s", FIRST_ANALYSED)
    } else {
      a <- tryCatch(io$analyzer(path, v, rel$released), error = function(e) e)
      if (inherits(a, "condition")) {
        state$outcome <- paste("analyser failed:", conditionMessage(a))
      } else {
        # A download that failed, in this run or an earlier one, has no read state.
        write_code_rows(con, a, v, unread = setdiff(releases$r_version, read_versions))
        state <- a$read_state
      }
    }

    unlink(paths)
    t <- tarball_tables(list(read), rel)
    DBI::dbWithTransaction(con, {
      replace_releases(con, "rbase_releases", t$rbase_releases, v)
      replace_releases(con, "rbase_package_releases", t$rbase_package_releases, v)
      rec <- t$rbase_recommended
      rec$bundle <- as.character(rec$bundle)
      replace_releases(con, "rbase_recommended", rec, v)
      replace_releases(con, "rbase_attached", if (length(read$attached)) {
        data.frame(r_version = v, package = unique(read$attached), stringsAsFactors = FALSE)
      }, v)
    })
    write_read_state(con, state[, .READ_STATE_COLS])
    read_versions <- c(read_versions, v)
    n_read <- n_read + 1L
  }

  rebuild_from_releases(con)
  remaining <- nrow(pending) - n_read
  changed <- !existed || n_read > 0L || !identical(before, change_snapshot(con))
  DBI::dbDisconnect(con)
  on.exit()
  write_manifest(out_dir, prior, changed = changed, complete = remaining == 0L)
  list(changed = changed, remaining = as.integer(remaining))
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

#' Write the manifest to publish. It describes the database that will be on the release
#' after this run: this run's when it changed, and otherwise the published one, `prior`,
#' which this run's file no longer matches byte for byte. An unchanged run keeps the
#' published manifest, or writes a new one when that is missing or describes another
#' file, as after a publish that stopped between the two uploads.
write_manifest <- function(out_dir, prior, changed, complete) {
  path <- file.path(out_dir, "manifest.json")
  now <- now_utc()
  describe <- function(db) c(list(db_filename = UPDATE_DB), db, list(generated_at = now))
  manifest <- if (changed) {
    describe(describe_db(file.path(out_dir, UPDATE_DB)))
  } else {
    published <- tryCatch(jsonlite::read_json(path), error = function(e) NULL, warning = function(w) NULL)
    if (is.list(published) && identical(published$db_sha256, prior$db_sha256)) published else describe(prior)
  }
  manifest$complete <- complete
  manifest$changed <- changed
  manifest$last_checked <- now
  jsonlite::write_json(manifest, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(manifest)
}

# The real outside world.
real_io <- function() {
  options(timeout = max(600, getOption("timeout")))
  list(
    listings = function(majors) read_listings(majors),
    rhub = function() jsonlite::fromJSON(RHUB_VERSIONS_URL, simplifyVector = FALSE),
    download = function(file) {
      major <- sub("\\..*$", "", sub("^R-", "", file))
      dest <- tempfile(fileext = paste0("-", file))
      utils::download.file(sprintf("%s/R-%s/%s", CRAN_BASE, major, file), dest, mode = "wb",
                           quiet = TRUE)
      dest
    },
    authors_text = function() readLines(AUTHORS_URL, warn = FALSE),
    commits = function(since_date) read_commits("https://github.com/wch/r-source", since_date),
    analyzer = analyze_release)
}

if (sys.nframe() == 0L) {
  for (f in c("config", "helpers", "releases", "tarball", "people", "commits", "context", "binary")) {
    source(file.path("scripts", paste0(f, ".R")))
  }
  for (f in sort(list.files("scripts/metrics", pattern = "\\.R$", full.names = TRUE))) source(f)
  for (f in c("release_text", "export", "analyze")) source(file.path("scripts", paste0(f, ".R")))
  args <- commandArgs(trailingOnly = TRUE)
  out <- if (length(args) >= 1L) args[1L] else "out"
  summary_path <- Sys.getenv("GITHUB_STEP_SUMMARY")
  quit(save = "no", status = exit_status("The daily run stopped", summary_path, function() {
    res <- run_update(real_io(), out)
    cat(sprintf("changed: %s; releases left to read: %d\n", res$changed, res$remaining))
    add_to_summary(summary_path, sprintf("Releases left to read: %d", res$remaining))
  }))
}
