# Each base package at one R release, read by rpkg-analyzer into the same
# tables bioc-code-metrics writes for Bioconductor (named rbase_*), so the
# viewer's shared readers work for R. R releases are tarballs, so there is no
# git walk: one call reads one release.

# The folders of R's own sources that make up the base package, beside its R code.
BASE_SOURCE_DIRS <- c("main", "nmath", "appl", "unix")

# A copy of src/library/<package> from an unpacked R source tree, ready for the
# analyzer: DESCRIPTION written from DESCRIPTION.in with @VERSION@ replaced, a
# bare one when the release has none (R 0.49). For base, the interpreter's C
# code (src/main, src/nmath, src/appl, src/unix) is copied in as src/main and so on.
package_dir <- function(src_root, package, r_version) {
  dir <- tempfile(paste0("rbase_", package, "_"))
  dir.create(dir, recursive = TRUE)
  from <- file.path(src_root, "src", "library", package)
  file.copy(list.files(from, all.files = TRUE, no.. = TRUE, full.names = TRUE), dir,
            recursive = TRUE)
  desc <- file.path(dir, "DESCRIPTION")
  template <- c(file.path(dir, "DESCRIPTION.in"), desc)
  template <- template[file.exists(template)]
  lines <- if (length(template)) {
    readLines(template[[1L]], warn = FALSE)
  } else {
    c(paste("Package:", package), "Version: @VERSION@")
  }
  writeLines(gsub("@VERSION@", r_version, lines, fixed = TRUE), desc, useBytes = TRUE)
  unlink(file.path(dir, "DESCRIPTION.in"))
  if (identical(package, "base")) {
    for (d in BASE_SOURCE_DIRS) {
      src <- file.path(src_root, "src", d)
      if (!dir.exists(src)) next
      dir.create(file.path(dir, "src"), showWarnings = FALSE)
      file.copy(src, file.path(dir, "src"), recursive = TRUE)
    }
  }
  dir
}

.empty_functions_df <- function() {
  data.frame(package = character(0L), version = character(0L), lang = character(0L),
             name = character(0L), exported = logical(0L), file = character(0L),
             line = integer(0L), loc = integer(0L), n_params = integer(0L),
             cyclocomp = integer(0L), stringsAsFactors = FALSE)
}

.empty_edges_df <- function() {
  data.frame(package = character(0L), version = character(0L), graph = character(0L),
             from = character(0L), to = character(0L), stringsAsFactors = FALSE)
}

.empty_churn_df <- function() {
  data.frame(package = character(0L), version = character(0L), file = character(0L),
             added = integer(0L), deleted = integer(0L), stringsAsFactors = FALSE)
}

# Zero-row dataset frame, columns in the order of the stamped dataset rows.
.empty_datasets_df <- function() {
  data.frame(
    package = character(0L), version = character(0L),
    is_current = integer(0L), fp_algo_version = integer(0L),
    name = character(0L), file = character(0L), internal = logical(0L),
    format = character(0L), format_version = integer(0L),
    compression = character(0L), class = character(0L), kind = character(0L),
    nrow = integer(0L), ncol = integer(0L), length = integer(0L),
    n_cols = integer(0L), n_missing_total = integer(0L),
    schema_fp = character(0L), shape_fp = character(0L),
    content_fp = character(0L), s4_package = character(0L),
    confidence = character(0L), notes = character(0L),
    columns = character(0L), row_sketch = character(0L),
    stringsAsFactors = FALSE)
}

# The summary columns that split the R functions by `exported`.
EXPORT_SPLIT_COLS <- c("n_fns_r_exported", "n_fns_r_not_exported",
                       "loc_per_fn_exported_mean", "loc_per_fn_exported_median",
                       "loc_per_fn_internal_mean", "loc_per_fn_internal_median",
                       "npars_exported_mean", "npars_exported_median")

# What the NAMESPACE in `dir` declares: the names export() lists and the
# exportPattern() expressions. NULL when there is no NAMESPACE, and then R
# exports everything (base, and every package before R 1.7).
.declared_exports <- function(dir) {
  ns_file <- file.path(dir, "NAMESPACE")
  if (!file.exists(ns_file)) return(NULL)
  x <- parse_namespace(paste(readLines(ns_file, warn = FALSE), collapse = "\n"))$exports
  pattern <- startsWith(x, "pattern:")
  list(names = unique(x[!pattern]), patterns = sub("^pattern:", "", x[pattern]))
}

# Which of `names` any of `patterns` matches. A pattern R cannot compile matches
# nothing.
.matches_any <- function(names, patterns) {
  hit <- logical(length(names))
  for (p in patterns) {
    hit <- hit | tryCatch(suppressWarnings(grepl(p, names)), error = function(e) FALSE)
  }
  hit
}

# EXPORT_SPLIT_COLS for a package that exports all its R functions, computed as rpkg-analyzer
# does. It has no internal function, so the mean and median of those are NA.
.all_exported_splits <- function(loc, n_params) {
  avg <- function(x) sum(x) / length(x)
  mid <- function(x) as.numeric(stats::median(x))
  stats::setNames(list(length(loc), 0L, avg(loc), mid(loc), NA_real_, NA_real_,
                       avg(n_params), mid(n_params)), EXPORT_SPLIT_COLS)
}

# How many names of R functions a package keeps to itself, from its R function rows. A function
# defined twice, once for each platform, is one name. NA when it is not known of a function
# whether it is exported.
.count_internal <- function(names, exported) {
  if (anyNA(exported)) NA_integer_ else length(unique(names[!exported]))
}

# The summary columns that count help pages.
HELP_COLS <- c("n_help_topics", "n_help_topics_data", "n_help_topics_internal", "n_help_topics_package",
               "help_pages_with_examples", "rd_example_pages")

# Whether a package folder has help the analyser cannot read: files in man/, and none of
# them Rd. R 0.49 wrote its help with other macros, TITLE(abline @@ ...).
.help_is_not_rd <- function(dir) {
  files <- list.files(file.path(dir, "man"), recursive = TRUE)
  length(files) > 0L && !any(grepl("\\.[Rr][Dd]$", files))
}

# One package's rows at one release, from the analyzer's metrics.
.package_rows <- function(metrics, package, r_version, released, dir) {
  if (is.null(metrics[["analyzer_version"]])) {
    metrics[["analyzer_version"]] <- rpkg_analyzer_version()
  }
  fns <- attr(metrics, "functions")
  eg  <- attr(metrics, "edges")
  ds  <- attr(metrics, "datasets")
  text <- .release_text_rows(package, r_version, attr(metrics, "dcf"), NULL,
                             metrics[["analyzer_version"]])

  metrics[["package"]]  <- package
  metrics[["version"]]  <- r_version
  metrics[["released"]] <- released
  summary <- lapply(metrics, function(x) if (is.null(x) || length(x) != 1L) NA else x)
  if (.help_is_not_rd(dir)) summary[HELP_COLS] <- NA_integer_

  functions <- if (!is.null(fns) && nrow(fns) > 0L) {
    data.frame(package = package, version = r_version, lang = fns$lang, name = fns$name,
               exported = fns$exported, file = fns$file, line = fns$line, loc = fns$loc,
               n_params = fns$n_params, cyclocomp = fns$cyclocomp, stringsAsFactors = FALSE)
  } else {
    .empty_functions_df()
  }
  # Without a NAMESPACE R exports every function, and the analyzer says that none is.
  declared <- .declared_exports(dir)
  r <- functions$lang %in% "r"
  if (is.null(declared)) {
    functions$exported[r] <- TRUE
    if (any(r)) {
      summary[EXPORT_SPLIT_COLS] <- .all_exported_splits(functions$loc[r], functions$n_params[r])
    }
  }
  # The analyzer's own count finds every function only in a package with an exportPattern(), so
  # it would jump in the release where a pattern comes or goes.
  summary[["n_internal"]] <- if (is.null(fns) && !is.null(declared)) {
    NA_integer_
  } else {
    .count_internal(functions$name[r], functions$exported[r])
  }
  edges <- if (!is.null(eg) && nrow(eg) > 0L) {
    data.frame(package = package, version = r_version, graph = eg$graph, from = eg$from,
               to = eg$to, stringsAsFactors = FALSE)
  } else {
    .empty_edges_df()
  }
  # is_current is for this call's release; the write marks older ones not current.
  datasets <- if (!is.null(ds) && nrow(ds) > 0L) {
    cbind(package = package, version = r_version, is_current = 1L,
          fp_algo_version = FP_ALGO_VERSION, ds, stringsAsFactors = FALSE)
  } else {
    .empty_datasets_df()
  }

  # Added and removed need the release before, which one tarball does not have.
  # n_exports counts declared exports: the names export() lists and the functions
  # a pattern matches. With no NAMESPACE nothing is declared, so it is unknown.
  n_exports <- if (is.null(declared)) {
    NA_integer_
  } else {
    length(union(declared$names, functions$name[r & .matches_any(functions$name, declared$patterns)]))
  }
  # The analyzer also counts what a pattern matches that is no function: keep one count.
  summary[["n_exports"]] <- as.integer(n_exports)
  api <- data.frame(package = package, version = r_version, exports_added = NA_character_,
                    exports_removed = NA_character_, n_exports = as.integer(n_exports),
                    stringsAsFactors = FALSE)
  list(summary = summary, functions = functions, edges = edges, datasets = datasets,
       api = api, text = text)
}

.bind_summary <- function(rows) {
  if (!length(rows)) return(data.frame())
  cols <- unique(unlist(lapply(rows, names)))
  do.call(rbind, lapply(rows, function(r) {
    row <- lapply(cols, function(cn) if (is.null(r[[cn]])) NA else r[[cn]])
    names(row) <- cols
    as.data.frame(row, stringsAsFactors = FALSE)
  }))
}

#' Read every base package of one R release with rpkg-analyzer.
#'
#' @param tarball_path Path to the release's source tarball.
#' @param r_version    The release's version, which is the version of each base package.
#' @param released     The release's date, kept in the summary's `released` column.
#' @return list(summary, functions, edges, churn, api, offered, datasets,
#'   description_fields, read_state), each in the shape of its bioc_* table with
#'   version = r_version. churn is empty (a tarball has no history), api holds n_exports
#'   only, and offered holds the names each package offers, as one JSON array.
#'   read_state is the one rbase_read_state row of the release: outcome "ok" when
#'   every package present was read, otherwise each failed package with the
#'   analyzer's error. A package that fails contributes no rows.
analyze_release <- function(tarball_path, r_version, released = NA_character_) {
  exdir <- tempfile("release")
  dir.create(exdir)
  on.exit(unlink(exdir, recursive = TRUE, force = TRUE), add = TRUE)
  unreadable <- function(why) {
    stop(sprintf("could not read the R tarball %s: %s", tarball_path, why), call. = FALSE)
  }
  # untar() reports a failing tar as a warning; a truncated or corrupt download
  # must stop here rather than be analysed as an empty release.
  members <- tryCatch(utils::untar(tarball_path, list = TRUE),
                      error = function(e) unreadable(conditionMessage(e)),
                      warning = function(w) unreadable(conditionMessage(w)))
  top <- setdiff(unique(sub("/.*$", "", members)), c(".", ""))
  if (!length(top)) unreadable("it lists no members")
  top <- top[[1L]]
  tryCatch(utils::untar(tarball_path, exdir = exdir),
           error = function(e) unreadable(conditionMessage(e)),
           warning = function(w) unreadable(conditionMessage(w)))
  src_root <- file.path(exdir, top)
  present <- BASE_PACKAGES[dir.exists(file.path(src_root, "src", "library", BASE_PACKAGES))]

  limit <- .analyzer_limit()
  read <- list()
  failed <- character()
  not_run <- character()
  for (package in present) {
    dir <- package_dir(src_root, package, r_version)
    r_names <- name_r_files(dir)
    metrics <- tryCatch({
      code <- read_r_code(dir, package)
      m <- analyze_with_binary(dir, kind = ANALYZER_INPUT_KIND, protect = TRUE, limit = limit)
      check_r_code_seen(m, code)
      scripts <- measure_data_scripts(attr(m, "datasets"), dir, limit = limit)
      attr(m, "datasets") <- scripts$datasets
      m
    }, error = function(e) e)
    if (inherits(metrics, "condition")) {
      failed <- c(failed, paste0(package, ": ", conditionMessage(metrics)))
    } else {
      rows <- .package_rows(metrics, package, r_version, released, dir)
      renamed <- rows$functions$file %in% names(r_names)
      rows$functions$file[renamed] <- r_names[rows$functions$file[renamed]]
      rows$offered <- data.frame(package = package, version = r_version, names = json_array(code$offered),
                                 stringsAsFactors = FALSE)
      read[[package]] <- rows
      if (length(scripts$not_run)) not_run <- c(not_run, paste(package, scripts$not_run))
    }
    unlink(dir, recursive = TRUE, force = TRUE)
  }
  if (length(not_run)) {
    message(sprintf("R %s: data scripts that could not be run, whose datasets stay without values: %s",
                    r_version, paste(not_run, collapse = "; ")))
  }

  stack <- function(name, empty) {
    parts <- lapply(read, `[[`, name)
    if (length(parts)) do.call(rbind, unname(parts)) else empty
  }
  text <- .release_text_collect(lapply(read, `[[`, "text"), r_version)
  list(summary = .bind_summary(lapply(read, `[[`, "summary")),
       functions = stack("functions", .empty_functions_df()),
       edges = stack("edges", .empty_edges_df()),
       churn = .empty_churn_df(),
       api = stack("api", data.frame(package = character(0L), version = character(0L),
                                     exports_added = character(0L),
                                     exports_removed = character(0L),
                                     n_exports = integer(0L), stringsAsFactors = FALSE)),
       offered = stack("offered", data.frame(package = character(0L), version = character(0L),
                                             names = character(0L), stringsAsFactors = FALSE)),
       datasets = .rbind_datasets(lapply(read, `[[`, "datasets")) %||% .empty_datasets_df(),
       description_fields = text$description_latest,
       read_state = data.frame(
         r_version = r_version,
         read_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
         analyzer_version = as.character(rpkg_analyzer_version()),
         outcome = if (length(failed)) paste(failed, collapse = "; ") else "ok",
         stringsAsFactors = FALSE))
}
