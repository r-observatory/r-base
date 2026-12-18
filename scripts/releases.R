# R's releases: the tarballs CRAN lists, restricted to the versions r-hub knows.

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

# Listed tarballs that r-hub dates, oldest first by version number. A release
# is a version made only of digits and dots; alphas such as "0.50-a1" are not.
# r-hub drops the final ".0" of early releases ("1.3"), so versions match by
# number, and r_version stays the tarball's own name ("1.3.0").
r_releases <- function(listing, rhub) {
  versions <- vapply(rhub, function(x) x$version, character(1))
  dates <- substr(vapply(rhub, function(x) x$date, character(1)), 1, 10)
  plain <- grepl("^[0-9]+(\\.[0-9]+)*$", versions)
  versions <- versions[plain]
  dates <- dates[plain]
  keep <- grepl("^[0-9]+(\\.[0-9]+)*$", listing$r_version)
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

# The one function here that uses the network: read each R-0 to R-4 folder.
# Returns list(listing = <release_listing data.frame>, html = <character, per folder>).
# The listing carries a recommended_tarball column (NA when a release has none).
read_listings <- function(base = CRAN_BASE) {
  html <- vapply(paste0("R-", 0:4), function(d) {
    paste(readLines(paste0(base, "/", d, "/"), warn = FALSE), collapse = "\n")
  }, character(1))
  all_html <- paste(html, collapse = "\n")
  listing <- release_listing(all_html)
  listing$recommended_tarball <- vapply(listing$r_version, recommended_tarball,
                                        character(1), html = all_html, USE.NAMES = FALSE)
  list(listing = listing, html = all_html)
}
