# R's releases: the tarballs CRAN lists, restricted to the versions r-hub knows and the few
# that its list lacks, in data/extra-releases.tsv.

RHUB_VERSIONS_URL <- "https://api.r-hub.io/rversions/r-versions"

# Every release tarball a CRAN folder listing links to, once each. The
# -recommended tarballs and the signatures are not releases.
release_listing <- function(html) {
  hrefs <- unlist(regmatches(html, gregexpr('href="R-[^"/]+"', html)))
  files <- sub('^href="', "", sub('"$', "", hrefs))
  files <- unique(files[grepl("^R-.+\\.(tgz|tar\\.gz)$", files) &
                          !grepl("-recommended\\.(tgz|tar\\.gz)$", files)])
  data.frame(r_version = sub("\\.(tgz|tar\\.gz)$", "", sub("^R-", "", files)),
             tarball = files, stringsAsFactors = FALSE)
}

# The separate -recommended tarball of a release, or NA when it has none.
recommended_tarball <- function(html, r_version) {
  want <- paste0("R-", r_version, "-recommended.tgz")
  if (grepl(paste0('href="', want, '"'), html, fixed = TRUE)) want else NA_character_
}

# A release is a version made only of digits and dots; alphas such as "0.50-a1" are not.
is_release_version <- function(x) grepl("^[0-9]+(\\.[0-9]+)*$", x)

# The releases r-hub lists and their dates. An empty list is an error: with no dates,
# no tarball counts as a release.
rhub_releases <- function(rhub) {
  versions <- vapply(rhub, function(x) x$version, character(1))
  plain <- is_release_version(versions)
  if (!any(plain)) stop("r-hub's list of R versions has no release in it (", RHUB_VERSIONS_URL, ")")
  list(versions = versions[plain],
       dates = substr(vapply(rhub[plain], function(x) x$date, character(1)), 1, 10))
}

# The major versions whose CRAN folders hold releases: r-hub's, and at least 0 to 4.
release_majors <- function(rhub) {
  sort(union(0:4, as.integer(sub("\\..*$", "", rhub_releases(rhub)$versions))))
}

# The releases on CRAN that r-hub's list lacks: data.frame(r_version, released, source), the
# source being where the day comes from.
extra_releases <- function(path = "data/extra-releases.tsv") {
  utils::read.delim(path, quote = "", colClasses = "character", encoding = "UTF-8")
}

# The versions in `extra` that neither r-hub nor CRAN has, whose lines do nothing.
extra_without_tarball <- function(extra, listing, rhub) {
  known <- c(rhub_releases(rhub)$versions, listing$r_version[is_release_version(listing$r_version)])
  Filter(function(v) !any(numeric_version(known) == numeric_version(v)), extra$r_version)
}

# Listed tarballs that r-hub or `extra` dates, oldest first by version number. r-hub drops
# the final ".0" of early releases ("1.3"), so versions match by number, and r_version
# stays the tarball's own name ("1.3.0"). r-hub comes first, so its date counts when both
# have a version.
r_releases <- function(listing, rhub, extra = NULL) {
  known <- rhub_releases(rhub)
  versions <- c(known$versions, extra$r_version)
  dates <- c(known$dates, extra$released)
  keep <- is_release_version(listing$r_version)
  out <- listing[keep, , drop = FALSE]
  at <- vapply(out$r_version, function(v) {
    hit <- which(numeric_version(versions) == numeric_version(v))
    if (length(hit)) hit[[1]] else NA_integer_
  }, integer(1), USE.NAMES = FALSE)
  out <- out[!is.na(at), , drop = FALSE]
  at <- at[!is.na(at)]
  ord <- order(numeric_version(out$r_version))
  out <- out[ord, , drop = FALSE]
  at <- at[ord]
  if (is.null(out$recommended_tarball)) out$recommended_tarball <- NA_character_
  out$released <- dates[at]
  out$seq <- seq_len(nrow(out))
  out <- out[, c("r_version", "tarball", "recommended_tarball", "released", "seq")]
  rownames(out) <- NULL
  out
}

# The one function here that uses the network: read each major version's R-<major>
# folder. A folder that lists no R tarball is an error, since its releases would be
# missed without a word.
# Returns list(listing = <release_listing data.frame>, html = <character, per folder>).
# The listing carries a recommended_tarball column (NA when a release has none).
read_listings <- function(majors, base = CRAN_BASE,
                          read_page = function(url) paste(readLines(url, warn = FALSE), collapse = "\n")) {
  folders <- paste0("R-", majors)
  html <- vapply(folders, function(d) read_page(paste0(base, "/", d, "/")), character(1))
  empty <- vapply(html, function(h) nrow(release_listing(h)) == 0L, logical(1))
  if (any(empty)) {
    stop("no R tarball is listed in ", paste(folders[empty], collapse = ", "), " of ", base)
  }
  all_html <- paste(html, collapse = "\n")
  listing <- release_listing(all_html)
  listing$recommended_tarball <- vapply(listing$r_version, recommended_tarball,
                                        character(1), html = all_html, USE.NAMES = FALSE)
  list(listing = listing, html = all_html)
}
