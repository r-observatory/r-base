# A stand-in for the outside world of run_update(): CRAN's listing, r-hub, the
# tarballs, doc/AUTHORS, the commits and the analyser. Nothing here uses the network.

FAKE_AUTHORS <- c(
  "R is a project ... The R Core Team is currently consisting of", "",
  "Alice Smith", "Bob Jones", "",
  "plus Carol White up to March 2020 and Dan Brown up to May 2019.")

# `releases` are the versions CRAN lists. `exports` maps a version to the names the
# analyser finds exported (default "f"); a version in `no_namespace` has no
# NAMESPACE, so its n_exports is NA. A version in `download_fails` cannot be
# downloaded; one named in `flaky` can after that many failures; one in `damaged` comes
# cut short. `partly_fails` maps a version to the packages the analyser fails on there.
# `without` maps a version to the packages it does not ship. Every tarball holds base, as
# R's do; the analyser finds code in `packages` only. A version in `same_data` holds the
# dataset of the version it maps to. `offers` maps a version to names its packages offer
# that are no function of their R code, such as a primitive. `commits` is how many commits trunk has,
# `subjects` their first lines and `accounts_of` their accounts. `core` maps a version to the members of
# R Core in its doc/AUTHORS, and `files` to more files in its tarball, such as tests. `line_rules` stands
# for the rules that lines are counted by. `corrections`, `left_out`, `core_lists` and `extra_releases` stand for the
# files in data/. r-hub lists every release but those in `not_in_rhub`. The tarballs are kept until the
# test of `env` ends.
# `downloaded()` lists the tarballs asked for so far, `rested()` counts the waits between two downloads, `since()` the since_date each
# commits() call was given, `majors()` the major versions whose folders were asked for.
fake_io <- function(releases, packages = c("base", "stats"), analyzer_fails = character(),
                    commits = 0L, exports = list(), no_namespace = character(),
                    download_fails = character(), damaged = character(), flaky = integer(),
                    partly_fails = list(), without = list(), same_data = character(), offers = list(),
                    subjects = "fix", accounts_of = "ripley", core = list(),
                    corrections = fake_corrections(), left_out = character(), core_lists = fake_core_lists(),
                    not_in_rhub = character(), extra_releases = fake_extra_releases(),
                    files = list(), line_rules = "the rules",
                    env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  log <- new.env()
  log$files <- character()
  log$since <- list()
  log$paused <- integer()
  log$rested <- 0L
  shipped <- function(version) setdiff(packages, without[[version]])
  listing <- data.frame(r_version = releases, tarball = paste0("R-", releases, ".tar.gz"),
                        recommended_tarball = NA_character_, stringsAsFactors = FALSE)
  rhub <- lapply(seq_along(releases), function(i) {
    list(version = releases[[i]], date = sprintf("2020-01-%02dT00:00:00Z", i))
  })[!releases %in% not_in_rhub]
  list(
    listings = function(majors) {
      log$majors <- majors
      list(listing = listing, html = "")
    },
    rhub = function() rhub,
    extra_releases = function() extra_releases,
    download = function(file) {
      log$files <- c(log$files, file)
      version <- sub("^R-(.*)\\.tar\\.gz$", "\\1", file)
      tries <- sum(log$files == file)
      if (version %in% download_fails || tries <= sum(flaky[names(flaky) == version])) {
        stop("the download failed")
      }
      path <- make_r_tarball(dir, version, union("base", shipped(version)), core = core[[version]], files = files[[version]])
      if (version %in% damaged) {
        writeBin(readBin(path, "raw", file.size(path) %/% 2), path)
      }
      path
    },
    pause = function(n) log$paused <- c(log$paused, n),
    paused = function() log$paused,
    rest = function() log$rested <- log$rested + 1L,
    rested = function() log$rested,
    line_rules = function() line_rules,
    authors_text = function() FAKE_AUTHORS,
    accounts = function() data.frame(account = c("ripley", "alice", "root"),
                                     name = c("Brian Ripley", "Alice Smith", NA), shared = c(0L, 0L, 1L)),
    people = function() list(corrections = corrections, core_lists = core_lists,
                             left_out = data.frame(line = seq_along(left_out), name = left_out)),
    commits = function(since_date) {
      log$since <- c(log$since, list(since_date))
      i <- seq_len(commits)
      list(commits = data.frame(revision = i, sha = sprintf("sha%d", i),
                                committed_at = sprintf("2026-12-%02dT10:00:00+00:00", 10L + i),
                                account = rep_len(accounts_of, length(i)), subject = rep_len(subjects, length(i)),
                                stringsAsFactors = FALSE),
           touched = data.frame(revision = i, package = rep("stats", length(i)),
                                stringsAsFactors = FALSE),
           lines = data.frame(revision = rep(i, 2L), kind = rep(c("r", "help"), each = length(i)),
                              files = rep(1L, 2L * length(i)), added = rep(2:1, each = length(i)),
                              deleted = rep(1:0, each = length(i))))
    },
    analyzer = function(path, r_version, released = NA) {
      if (r_version %in% analyzer_fails) stop("cannot read this release")
      fns <- exports[[r_version]] %||% "f"
      failed <- intersect(partly_fails[[r_version]], shipped(r_version))
      each <- function(f) do.call(rbind, lapply(setdiff(shipped(r_version), failed), f)) %||% data.frame()
      ds <- .empty_datasets_df()[1, ]
      ds$name <- "d"; ds$file <- "data/d.rda"; ds$internal <- FALSE; ds$class <- "data.frame"
      ds$kind <- "table"; ds$confidence <- "exact"; ds$row_sketch <- "[]"
      ds$content_fp <- paste0("cf", if (r_version %in% names(same_data)) same_data[[r_version]] else r_version)
      ds$schema_fp <- "sf"; ds$nrow <- 1L; ds$ncol <- 1L; ds$columns <- "[]"
      list(summary = each(function(p) data.frame(package = p, version = r_version,
                                                 released = released, loc_r = 1L,
                                                 stringsAsFactors = FALSE)),
           functions = each(function(p) data.frame(
             package = p, version = r_version, lang = "R", name = fns, exported = TRUE,
             file = "R/code.R", line = 1L, loc = 1L, n_params = 0L, cyclocomp = 1L,
             stringsAsFactors = FALSE)),
           edges = .empty_edges_df(), churn = .empty_churn_df(),
           api = each(function(p) data.frame(package = p, version = r_version,
                                             exports_added = NA_character_,
                                             exports_removed = NA_character_,
                                             n_exports = if (r_version %in% no_namespace) NA_integer_
                                                         else length(fns),
                                             stringsAsFactors = FALSE)),
           offered = each(function(p) data.frame(
             package = p, version = r_version, names = json_array(c(fns, offers[[r_version]])),
             stringsAsFactors = FALSE)),
           datasets = each(function(p) cbind(package = p, version = r_version, is_current = 1L,
                                             fp_algo_version = FP_ALGO_VERSION, ds,
                                             stringsAsFactors = FALSE)),
           description_fields = each(function(p) data.frame(
             package = p, version = r_version, field = "RoxygenNote",
             value = paste0("v", r_version), value_truncated = 0L, stringsAsFactors = FALSE)),
           read_state = data.frame(r_version = r_version, read_at = "2026-12-17T00:00:00Z",
                                   analyzer_version = "stub",
                                   outcome = if (length(failed)) {
                                     paste0(failed, ": cannot read this package", collapse = "; ")
                                   } else "ok",
                                   stringsAsFactors = FALSE))
    },
    downloaded = function() log$files,
    since = function() log$since,
    majors = function() log$majors)
}

# Rows of data/credit-names.tsv, data/core-lists.tsv and data/extra-releases.tsv.
fake_corrections <- function(found = character(), name = character(), revision = rep("", length(found))) {
  data.frame(found = found, name = name, revision = revision)
}
fake_core_lists <- function(name = character(), added = character(), first_release = character(),
                            last_release = first_release) {
  data.frame(name = name, added = added, first_release = first_release, last_release = last_release)
}
fake_extra_releases <- function(r_version = character(), released = character()) {
  data.frame(r_version = r_version, released = released, source = rep("its VERSION_DATE", length(r_version)))
}

update_db <- function(out) DBI::dbConnect(RSQLite::SQLite(), file.path(out, "r-base.db"))

query <- function(out, sql) {
  con <- update_db(out)
  on.exit(DBI::dbDisconnect(con))
  DBI::dbGetQuery(con, sql)
}

# Some rows of a table, numbered anew as a query numbers them.
rows_of <- function(df, i) `rownames<-`(df[i, , drop = FALSE], NULL)

api_history <- function(out) {
  query(out, "SELECT version, n_exports, exports_added, exports_removed
              FROM rbase_api_history ORDER BY version")
}

# One day of the workflow, with the directory `release` for the `current` release: fetch
# what is published, run, and put back the files the run says to publish.
run_day <- function(io, release, ...) {
  out <- withr::local_tempdir()
  file.copy(list.files(release, full.names = TRUE), out)
  res <- suppressMessages(run_update(io, out, ...))
  files <- c(if (res$changed) "r-base.db", "manifest.json")
  file.copy(file.path(out, files), release, overwrite = TRUE)
  res
}

read_manifest_of <- function(release) jsonlite::read_json(file.path(release, "manifest.json"))

# Change some fields of a published manifest, as if it had been written then.
edit_manifest <- function(release, ...) {
  path <- file.path(release, "manifest.json")
  jsonlite::write_json(utils::modifyList(jsonlite::read_json(path), list(...)), path, auto_unbox = TRUE)
}

# Every rbase_* table as text, with columns and rows in one order, to compare databases
# built in different ways. read_at is left out. content_id is only the order in which the
# contents were first met, so each is written as the content it stands for.
all_tables <- function(dir) {
  con <- update_db(dir)
  on.exit(DBI::dbDisconnect(con))
  names <- grep("^rbase_", DBI::dbListTables(con), value = TRUE)
  ids <- DBI::dbGetQuery(con, "SELECT content_id, profile_fp, fp_algo_version FROM rbase_dataset_contents")
  lapply(stats::setNames(names, names), function(t) {
    df <- DBI::dbGetQuery(con, sprintf('SELECT * FROM "%s"', t))
    df <- df[setdiff(sort(names(df)), "read_at")]
    for (k in intersect(names(df), c("content_id", "current_content_id"))) {
      df[[k]] <- paste(ids$profile_fp, ids$fp_algo_version)[match(df[[k]], ids$content_id)]
    }
    rows <- do.call(paste, c(lapply(df, function(x) ifelse(is.na(x), "<NA>", as.character(x))), sep = " | "))
    list(columns = names(df), rows = sort(rows, method = "radix"))
  })
}

# The workflow's three steps against the fake gh, each run only when the one before it
# succeeded, as Actions does (test-workflows.R checks that nothing there says otherwise).
# A step that did not run has the status NA. `summary` is the text of the job summary.
run_steps <- function(io, ..., env = parent.frame()) {
  out <- file.path(withr::local_tempdir(.local_envir = env), "out")
  path <- withr::local_tempfile(lines = character(), .local_envir = env)
  status <- c(prior = NA_integer_, build = NA_integer_, publish = NA_integer_)
  log <- with_log({
    status["prior"] <- fetch_prior(out, PUB_REPO, pause = no_pause, summary_path = path)
    if (status[["prior"]] == 0L) {
      status["build"] <- exit_status("The daily run stopped", path, function() run_update(io, out, ...))
    }
    if (identical(status[["build"]], 0L)) {
      status["publish"] <- publish_release(out, PUB_REPO, pause = no_pause, summary_path = path)
    }
  })$log
  list(status = status, out = out, log = log, summary = paste(readLines(path), collapse = "\n"))
}
RAN     <- c(prior = 0L, build = 0L, publish = 0L)
STOPPED <- c(prior = 0L, build = 1L, publish = NA)

# What the fake release holds: each file's asset id and hash.
published_files <- function(gh) {
  lapply(stats::setNames(nm = sort(gh$names())), function(n) c(gh$id(n), file_sha256(gh$path(n))))
}

# all_tables() of the published database.
published_tables <- function(gh) {
  dir <- withr::local_tempdir()
  file.copy(gh$path(PUB_DB), file.path(dir, "r-base.db"))
  all_tables(dir)
}
