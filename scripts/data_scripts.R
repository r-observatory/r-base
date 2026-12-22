# The datasets a package keeps as R scripts, data/iris.R for one. rpkg-analyzer reads files and
# cannot run R, so it lists them without values. Here each script is run the way data() runs it,
# in an R process of its own, and the analyser reads the objects that were saved.

# How long one script may take. R's own take milliseconds; the rest is for a busy machine.
DATA_SCRIPT_SECONDS <- 120L

.rscript <- function() file.path(R.home("bin"), "Rscript")

# The names a list of scripts goes by while it is run.
data_script_ids <- function(files) sprintf("%04d", seq_along(files))

# What the R process runs: each of `files` (named by id) in turn, as utils::data() and the build
# of R's own packages do. A script's objects are saved in out/<id>.rda, which is there only when
# it is whole. log/<id>.txt says that the script is done, and holds the error when it failed. Only
# base functions: the code is written to a file. Format 2 of save() writes every vector out,
# whatever R holds it as.
.data_script_job <- function(files, out, log) {
  file.create(file.path(log, "started"))
  for (id in names(files)) {
    failed <- tryCatch({
      made <- new.env(hash = TRUE, parent = asNamespace("utils"))
      sys.source(files[[id]], envir = made, chdir = TRUE, keep.source = FALSE)
      names <- ls(made, all.names = TRUE)
      if (length(names) == 0L) stop("it makes no object")
      part <- file.path(out, "part")
      save(list = names, envir = made, file = part, version = 2)
      if (!file.rename(part, file.path(out, paste0(id, ".rda")))) stop("its objects could not be saved")
      character()
    }, error = function(e) gsub("[[:space:]]+", " ", conditionMessage(e)))
    writeLines(failed, file.path(log, paste0(id, ".txt")))
  }
}

# Run an R file in a new process, with nothing of this one's environment but PATH, so no token.
# --vanilla reads no user's file. The C locale is the one R builds its own packages in; it
# decides the order of a factor's levels. The package datasets is not attached: a script that
# needs a dataset of today's R fails rather than gets today's values.
# @return the exit status, 124 when the time was up.
.run_apart <- function(file, home, seconds) {
  vars <- c(PATH = Sys.getenv("PATH"), HOME = home, TMPDIR = home, LC_ALL = "C", TZ = "UTC")
  suppressWarnings(system2("env", c(
    "-i", shQuote(paste0(names(vars), "=", vars)), shQuote(.rscript()), "--vanilla",
    "--default-packages=methods,grDevices,graphics,stats,utils", shQuote(file)),
    stdout = FALSE, stderr = FALSE, stdin = "/dev/null", timeout = seconds))
}

#' Run data scripts and save what each one makes.
#'
#' One process runs them all. When it ends before the last one, another goes on from the script
#' it was at, so each script that is given up has had a whole process, and all of `seconds`.
#' @param files the scripts' paths.
#' @param out   a folder for the objects: <id>.rda for each script that ran, data_script_ids(files).
#' @return for each script why it could not be run, NA when it was. An error when R does not start.
run_data_scripts <- function(files, out, seconds = DATA_SCRIPT_SECONDS) {
  log <- tempfile("data_scripts_")
  dir.create(log)
  on.exit(unlink(log, recursive = TRUE, force = TRUE), add = TRUE)
  log <- normalizePath(log)
  code <- file.path(log, "run.R")
  todo <- stats::setNames(normalizePath(files), data_script_ids(files))
  why <- stats::setNames(rep(NA_character_, length(files)), names(todo))
  while (length(todo)) {
    unlink(file.path(log, "started"))
    writeLines(c("run <-", deparse(.data_script_job), "run(", deparse(todo), ",",
                 deparse(normalizePath(out)), ",", deparse(log), ")"), code)
    status <- .run_apart(code, log, seconds)
    if (!file.exists(file.path(log, "started"))) {
      stop(sprintf("R could not be started to run the data scripts (exit status %d)", status), call. = FALSE)
    }
    done <- file.exists(file.path(log, paste0(names(todo), ".txt")))
    if (!any(done)) {
      why[names(todo)[1L]] <- if (status == 124L) {
        sprintf("it took more than %d seconds", as.integer(seconds))
      } else {
        "R stopped while running it"
      }
      done[1L] <- TRUE
    }
    todo <- todo[!done]
  }
  for (id in names(why)[is.na(why)]) {
    said <- readLines(file.path(log, paste0(id, ".txt")), warn = FALSE)
    if (length(said)) why[id] <- said[1L]
  }
  unname(why)
}

#' Give the datasets that a package keeps as scripts their values.
#'
#' The analyser reads the saved objects in a folder of their own, beside the package's help, so
#' what it said of the package itself stands. A script then has one record per object, as
#' data() gives one dataset per object, in place of the record of the script. The record keeps
#' R's file and its format, and `notes` says that the values come from running it.
#' @param datasets the analyser's dataset records of the package.
#' @param dir      the package's folder, as package_dir() makes it.
#' @return list(datasets, not_run): the records, and the scripts whose record stays as it was,
#'   each with the reason.
measure_data_scripts <- function(datasets, dir, limit = .analyzer_limit()) {
  scripts <- which(datasets$format %in% "script")
  if (!length(scripts)) return(list(datasets = datasets, not_run = character()))
  copy <- tempfile("rbase_objects_")
  dir.create(file.path(copy, "data"), recursive = TRUE)
  on.exit(unlink(copy, recursive = TRUE, force = TRUE), add = TRUE)
  beside <- file.path(dir, c("DESCRIPTION", "man"))
  file.copy(beside[file.exists(beside)], copy, recursive = TRUE)

  files <- datasets$file[scripts]
  why <- run_data_scripts(file.path(dir, files), file.path(copy, "data"))
  made <- attr(analyze_with_binary(copy, kind = ANALYZER_INPUT_KIND, protect = TRUE, limit = limit), "datasets")
  from <- match(made$file, sprintf("data/%s.rda", data_script_ids(files)))
  # A record without a format is a file the analyser could not read.
  unread <- is.na(made$format)
  why[from[unread]] <- made$notes[unread]
  # data(x) takes the file named x, also when another script makes an x.
  own <- names_own_file(made$name, files[from])
  taken <- datasets$name[!datasets$internal & names_own_file(datasets$name, datasets$file)]
  keep <- !unread & (own | !made$name %in% taken)
  made <- made[keep, , drop = FALSE]
  from <- scripts[from[keep]]

  of_file <- c("file", "format", "format_version", "compression", "compressed_bytes")
  made[of_file] <- datasets[from, of_file]
  ran <- paste("values from running the script in R", getRversion())
  made$notes <- ifelse(is.na(made$notes), ran, paste(ran, made$notes, sep = "; "))

  rest <- setdiff(seq_len(nrow(datasets)), scripts[is.na(why)])
  all <- .rbind_datasets(list(datasets[rest, , drop = FALSE], made))
  all <- all[order(c(rest, from)), , drop = FALSE]
  rownames(all) <- NULL
  failed <- !is.na(why)
  list(datasets = all, not_run = sprintf("%s (%s)", files[failed], vapply(why[failed], short_reason, "")))
}

# A script's error, cut to a length that fits in a line of the log.
short_reason <- function(text, bytes = 200L) {
  paste0(.head_bytes(text, bytes), if (nchar(text, type = "bytes") > bytes) "...")
}

# Whether a file is named after the dataset: data/stack.x.R, data/rock.tab.gz.
names_own_file <- function(name, file) {
  name == tools::file_path_sans_ext(basename(file), compression = TRUE)
}
