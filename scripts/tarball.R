# What one release tarball says: its base packages, the recommended packages
# it ships, the packages R attaches at start-up, and the members of R Core.

# The four packages that ship together in the VR bundle.
VR_PACKAGES <- c("MASS", "class", "nnet", "spatial")

PACKAGE_COLUMNS <- c("package", "r_version", "title", "description", "license", "depends",
                     "imports", "suggests", "enhances", "needs_compilation", "author",
                     "maintainer")

# A member's path inside the R-<version>/ folder; members of the separate
# recommended tarball keep their own path.
member_path <- function(members) sub("^[^/]+/", "", members)

# utils::untar(), with its warnings as errors: a failing tar is only a warning there,
# and a damaged tarball lists what it can, or nothing.
strict_untar <- function(path, ...) {
  unreadable <- function(e) {
    stop(sprintf("could not read %s: %s", basename(path), conditionMessage(e)), call. = FALSE)
  }
  tryCatch(utils::untar(path, ...), error = unreadable, warning = unreadable)
}

# A tarball's members; one that lists none is damaged.
list_members <- function(path) {
  members <- strict_untar(path, list = TRUE)
  if (!length(members)) stop(sprintf("could not read %s: it lists no files", basename(path)), call. = FALSE)
  members
}

extract_members <- function(path, members, exdir) {
  if (length(members)) strict_untar(path, files = members, exdir = exdir)
  file.path(exdir, members)
}

# One DESCRIPTION field, or NA when the file lacks it.
dcf_field <- function(dcf, field) {
  if (field %in% colnames(dcf)) unname(dcf[1, field]) else NA_character_
}

read_description <- function(file, r_version) {
  dcf <- read.dcf(file)
  text <- function(field) {
    value <- dcf_field(dcf, field)
    gsub("\\s+", " ", gsub("@VERSION@", r_version, value, fixed = TRUE))
  }
  data.frame(package = text("Package"), r_version = r_version, title = text("Title"),
             description = text("Description"), license = text("License"),
             depends = text("Depends"), imports = text("Imports"),
             suggests = text("Suggests"), enhances = text("Enhances"),
             needs_compilation = text("NeedsCompilation"), author = text("Author"),
             maintainer = text("Maintainer"), stringsAsFactors = FALSE)
}

# The recommended packages and their versions, from the file names of the
# <name>_<version>.tar.gz files; a VR bundle stands for its four packages.
recommended_from_names <- function(files, r_version) {
  files <- basename(files)
  hit <- grepl("^[^_]+_[^_]+\\.(tar\\.gz|tgz)$", files)
  files <- files[hit]
  name <- sub("_.*$", "", files)
  version <- sub("\\.(tar\\.gz|tgz)$", "", sub("^[^_]+_", "", files))
  vr <- name == "VR"
  out <- data.frame(r_version = rep(r_version, sum(!vr) + sum(vr) * length(VR_PACKAGES)),
                    package = c(name[!vr], rep(VR_PACKAGES, sum(vr))),
                    version = c(version[!vr], rep(version[vr], each = length(VR_PACKAGES))),
                    stringsAsFactors = FALSE)
  out <- out[order(out$package, method = "radix"), , drop = FALSE]
  rownames(out) <- NULL
  list(recommended = out, bundled = if (any(vr)) VR_PACKAGES else character())
}

# The packages named in a Common.R-style default-packages assignment.
default_packages <- function(lines) {
  # Bytes, since old files hold Latin-1 that is invalid in a UTF-8 locale.
  text <- paste(lines, collapse = " ")
  hit <- regmatches(text, regexpr("c\\([^()]*\"datasets\"[^()]*\\)", text, useBytes = TRUE),
                    invert = FALSE)
  if (!length(hit)) return(character())
  gsub("\"", "", unlist(regmatches(hit, gregexpr("\"[^\"]+\"", hit, useBytes = TRUE))),
       useBytes = TRUE)
}

# Quoted names inside a string such as `"a", "b"`.
quoted_names <- function(text) {
  gsub("\"", "", unlist(regmatches(text, gregexpr("\"[^\"]+\"", text, useBytes = TRUE))),
       useBytes = TRUE)
}

# The default packages as Common.R has set them: the first uncommented
# `dp <- c(...)`, which may span lines; failing that the packages `require()`d
# there (R 1.6 and earlier); otherwise none.
common_defaults <- function(lines) {
  text <- paste(lines[!grepl("^\\s*#", lines, useBytes = TRUE)], collapse = " ")
  dp <- regmatches(text, regexpr("\\bdp\\s*<-\\s*c\\([^()]*\\)", text, useBytes = TRUE))
  if (length(dp)) return(quoted_names(dp))
  req <- regmatches(text, gregexpr("require\\(\\s*\"[^\"]+\"", text, useBytes = TRUE))[[1]]
  quoted_names(req)
}

# The members of R Core that the AUTHORS of a release, 1.2.0 or later, lists as current.
read_core <- function(path) {
  members <- list_members(path)
  file <- members[grepl("^(doc/)?AUTHORS$", member_path(members))]
  if (length(file) != 1L) stop("it has no AUTHORS, or more than one", call. = FALSE)
  exdir <- tempfile("tarball")
  dir.create(exdir)
  on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
  people <- parse_authors_file(readLines(extract_members(path, file, exdir), encoding = "UTF-8", warn = FALSE))
  people$name[people$status == "current"]
}

# One release's packages, recommended packages and attached packages. A tarball that
# cannot be read whole, or holds no base package, is an error, so the release is left
# for the next run instead of being stored with what could be read.
read_tarball <- function(path, r_version, recommended_path = NA) {
  members <- list_members(path)
  inner <- member_path(members)
  if (!any(grepl("^src/library/base(/|$)", inner))) {
    stop(sprintf("could not read %s: it has no src/library/base", basename(path)), call. = FALSE)
  }
  exdir <- tempfile("tarball")
  dir.create(exdir)
  on.exit(unlink(exdir, recursive = TRUE), add = TRUE)

  # A base package is present when the tarball has any member under its folder;
  # its DESCRIPTION (or DESCRIPTION.in) may be missing in the earliest releases.
  folder <- sub("^src/library/([^/]+)(/.*)?$", "\\1", inner[grepl("^src/library/[^/]+", inner)])
  present <- BASE_PACKAGES[BASE_PACKAGES %in% folder]
  desc <- grepl("^src/library/[^/]+/DESCRIPTION(\\.in)?$", inner)
  desc_files <- extract_members(path, members[desc], exdir)
  descs <- lapply(desc_files, read_description, r_version = r_version)
  described <- do.call(rbind, descs)
  packages <- do.call(rbind, lapply(present, function(p) {
    row <- if (!is.null(described)) described[described$package == p, , drop = FALSE]
    if (is.null(row) || !nrow(row)) {
      row <- as.data.frame(stats::setNames(as.list(rep(NA_character_, length(PACKAGE_COLUMNS))),
                                           PACKAGE_COLUMNS), stringsAsFactors = FALSE)
      row$package <- p
      row$r_version <- r_version
    }
    row[1, , drop = FALSE]
  }))
  packages <- packages[, PACKAGE_COLUMNS, drop = FALSE]
  rownames(packages) <- NULL

  # Common.R first; other files under profile/ or base/R/ only when it gives none.
  attached <- character()
  for (file in extract_members(path, members[grepl("^src/library/profile/Common\\.R$", inner)], exdir)) {
    attached <- common_defaults(readLines(file, warn = FALSE))
  }
  if (!length(attached)) {
    others <- members[grepl("^src/library/(profile|base/R)/[^/]+$", inner) &
                        !grepl("Common\\.R$", inner)]
    for (file in extract_members(path, others, exdir)) {
      if (!length(attached)) attached <- default_packages(readLines(file, warn = FALSE))
    }
  }

  rec_files <- basename(members[grepl("^src/library/Recommended/[^/]+$", inner)])
  if (!is.na(recommended_path)) {
    rec_files <- c(rec_files, basename(list_members(recommended_path)))
  }
  rec <- recommended_from_names(rec_files, r_version)
  list(packages = packages, recommended = rec$recommended, attached = attached,
       bundled = rec$bundled)
}

# The tables the site reads. `reads` are read_tarball() results, one per row of
# `releases` (r_version, released, seq, tarball), in the same order.
tarball_tables <- function(reads, releases) {
  versions <- releases$r_version
  packages <- do.call(rbind, lapply(seq_along(reads), function(i) {
    p <- reads[[i]]$packages
    p$r_version <- rep(versions[[i]], nrow(p))
    p
  }))
  recommended <- do.call(rbind, lapply(seq_along(reads), function(i) {
    r <- reads[[i]]$recommended
    r$r_version <- rep(versions[[i]], nrow(r))
    r$bundle <- ifelse(r$package %in% reads[[i]]$bundled, "VR", NA_character_)
    r
  }))

  order_of <- match(packages$r_version, versions)
  names_all <- unique(packages$package)
  rows <- lapply(names_all, function(name) {
    at <- which(packages$package == name)
    first <- at[which.min(order_of[at])]
    newest <- at[which.max(order_of[at])]
    attached_in <- reads[[match(packages$r_version[newest], versions)]]$attached
    data.frame(name = name, title = packages$title[newest],
               description = packages$description[newest], license = packages$license[newest],
               first_r_version = packages$r_version[first],
               first_released = releases$released[match(packages$r_version[first], versions)],
               attached = as.integer(name == "base" || name %in% attached_in),
               current_r_version = packages$r_version[newest], stringsAsFactors = FALSE)
  })
  list(rbase_releases = releases[, c("r_version", "released", "seq", "tarball")],
       rbase_package_releases = packages,
       rbase_packages = do.call(rbind, rows),
       rbase_recommended = recommended[, c("r_version", "package", "version", "bundle")])
}
