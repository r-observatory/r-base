# A small R source tarball for tests. Members sit under R-<version>/ as in CRAN's.
# A "VR" entry in `recommended` becomes VR_<ver>.tar.gz. With
# `separate_recommended`, the recommended files go in R-<version>-recommended.tgz.
# `r_code` is a named list: each name's text goes in src/library/<pkg>/R/code.R.
# `defaults_in` is where the default-packages code goes, relative to src/library
# (NULL for nowhere); `common_lines` replaces the default code written to it; `latin1` adds a Latin-1 byte to that file. `bare` packages
# get a folder holding only an INDEX file, no DESCRIPTION. `unversioned` names
# become <name>.tgz links beside the versioned recommended files. `core` names the members of
# R Core in its doc/AUTHORS (NULL for no such file, NA for one in other words). `files` are more
# files, named by their path in the tarball.
make_r_tarball <- function(dir, version, packages, recommended = character(),
                           vr = NULL, separate_recommended = FALSE,
                           defaults_in = "profile/Common.R", bare = character(),
                           unversioned = character(), latin1 = FALSE, common_lines = NULL,
                           r_code = list(), namespace = list(), core = NULL, files = list()) {
  if (!is.null(vr)) recommended <- c(recommended, VR = vr)
  stage <- withr::local_tempdir(.local_envir = parent.frame())
  top <- file.path(stage, paste0("R-", version))
  lib <- file.path(top, "src", "library")
  for (p in packages) {
    dir.create(file.path(lib, p), recursive = TRUE)
    writeLines(c(paste("Package:", p), "Version: @VERSION@", "Priority: base",
                 paste("Title: The", p, "package"), "Author: R Core Team and contributors",
                 "Maintainer: R Core Team <do-use-Contact-address@r-project.org>",
                 "Description: Description of the package.", "License: Part of R @VERSION@",
                 "Imports: utils", "NeedsCompilation: yes"),
               file.path(lib, p, "DESCRIPTION.in"))
  }
  if (!is.null(core)) {
    dir.create(file.path(top, "doc"))
    writeLines(if (anyNA(core)) "In other words" else c("The group is currently consisting of", "", core, "", "plus Old Oak up to May 2019."),
               file.path(top, "doc", "AUTHORS"))
  }
  for (p in names(r_code)) {
    dir.create(file.path(lib, p, "R"), recursive = TRUE, showWarnings = FALSE)
    writeLines(r_code[[p]], file.path(lib, p, "R", "code.R"))
  }
  for (f in names(files)) {
    dir.create(dirname(file.path(top, f)), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[f]], file.path(top, f))
  }
  for (p in names(namespace)) writeLines(namespace[[p]], file.path(lib, p, "NAMESPACE"))
  if ("base" %in% packages) {
    dir.create(file.path(top, "src", "main"))
    writeLines(TINY_NAMES_C, file.path(top, "src", "main", "names.c"))
  }
  for (p in bare) {
    dir.create(file.path(lib, p), recursive = TRUE)
    writeLines("INDEX", file.path(lib, p, "INDEX"))
  }
  dir.create(file.path(lib, "profile"), recursive = TRUE)
  if (!is.null(defaults_in)) {
    dir.create(dirname(file.path(lib, defaults_in)), recursive = TRUE, showWarnings = FALSE)
    writeLines(if (!is.null(common_lines)) common_lines else c("local({",
               "    dp <- Sys.getenv(\"R_DEFAULT_PACKAGES\")",
               "    if(identical(dp, \"\")) # marginally faster to do this",
               "        dp <- c(\"datasets\", \"utils\", \"grDevices\", \"graphics\",",
               "                \"stats\", \"methods\")",
               "    options(defaultPackages = dp)",
               "})"),
             file.path(lib, defaults_in))
    if (latin1) {
      con <- file(file.path(lib, defaults_in), "ab")
      writeBin(as.raw(c(0x23, 0x20, 0xe9, 0x0a)), con)   # "# <e acute>" in Latin-1
      close(con)
    }
  }
  rec_dir <- if (separate_recommended) file.path(stage, "rec", "recommended") else
    file.path(lib, "Recommended")
  dir.create(rec_dir, recursive = TRUE)
  for (i in seq_along(recommended)) {
    file.create(file.path(rec_dir, sprintf("%s_%s.tar.gz", names(recommended)[i], recommended[[i]])))
  }
  for (n in unversioned) file.create(file.path(rec_dir, paste0(n, ".tgz")))
  pack <- function(path, from, members) {
    withr::with_dir(from, utils::tar(path, members, compression = "gzip", tar = "internal"))
    path
  }
  out <- file.path(dir, paste0("R-", version, ".tar.gz"))
  pack(out, stage, paste0("R-", version))
  if (separate_recommended) {
    pack(file.path(dir, paste0("R-", version, "-recommended.tgz")),
         file.path(stage, "rec"), "recommended")
  }
  out
}

# A release tarball holding these files, named by their path in it.
tarball_of <- function(version, files, env = parent.frame()) {
  stage <- withr::local_tempdir()
  for (f in names(files)) {
    path <- file.path(stage, paste0("R-", version), f)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[f]], path)
  }
  out <- file.path(withr::local_tempdir(.local_envir = env), paste0("R-", version, ".tar.gz"))
  withr::with_dir(stage, utils::tar(out, paste0("R-", version), compression = "gzip", tar = "internal"))
  out
}

# A src/main/names.c with one primitive, which every release needs for base.
TINY_NAMES_C <- c("FUNTAB R_FunTab[] =", "{", "{\"max\", do_max, 0, 1, -1, PP_FUNCALL, 0},", "{NULL, NULL, 0, 0, 0}", "};")
