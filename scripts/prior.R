#!/usr/bin/env Rscript
# scripts/prior.R: puts the published r-base.db and its manifest.json in out_dir,
# where scripts/update.R continues from them.
# Run: GH_REPO=owner/repo Rscript scripts/prior.R out

#' Fetch what the release holds. A release that is not there (HTTP 404), or that holds
#' no r-base.db, is a first run and leaves out_dir without a database. Anything else that
#' stops the fetch is an error: a run without its database would read R's oldest
#' releases again and publish them over the whole history.
#' @return 0 on success, 1 on any failure; the message and the job summary say why.
fetch_prior <- function(out_dir, repo, tag = PUBLISH_TAG, gh = gh_cli, attempts = 4L,
                        pause = function(n) Sys.sleep(10 * n), summary_path = "") {
  exit_status("Fetching the published database stopped", summary_path, function() {
    if (!nzchar(repo)) stop("GH_REPO is not set")
    if (!release_exists(gh, repo, tag, attempts, pause)) {
      message(sprintf("There is no release '%s' yet; this run starts the history.", tag))
      return()
    }
    rid <- with_retries(function() release_id(gh, repo, tag), attempts, pause)
    assets <- with_retries(function() list_release_assets(gh, repo, rid), attempts, pause)
    db <- uploaded_asset(assets, PUBLISH_DB)
    if (nrow(db) == 0L) {
      message(sprintf("Release '%s' has no %s; this run starts the history.", tag, PUBLISH_DB))
      return()
    }
    dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
    fetch_asset(gh, repo, tag, db, out_dir, attempts, pause)
    manifest <- uploaded_asset(assets, PUBLISH_MANIFEST)
    if (nrow(manifest) == 1L) fetch_asset(gh, repo, tag, manifest, out_dir, attempts, pause)
  })
}

if (sys.nframe() == 0L) {
  for (f in c("helpers", "publish")) source(file.path("scripts", paste0(f, ".R")))
  args <- commandArgs(trailingOnly = TRUE)
  quit(save = "no", status = fetch_prior(
    if (length(args) >= 1L) args[1L] else "out",
    repo = Sys.getenv("GH_REPO"),
    summary_path = Sys.getenv("GITHUB_STEP_SUMMARY")))
}
