# r-base

This pipeline reads the packages that ship with R: each R release and the
base and recommended packages it shipped, their authors, R Core, the commits
to R's sources, and the code of R's own packages. It publishes them as
`r-base.db` on the rolling `current` release of this repository, which the
R Observatory data merge reads.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.

## Code tables

Each base package at each R release is read by [rpkg-analyzer](https://github.com/r-observatory/rpkg-analyzer)
into the tables bioc-code-metrics writes for Bioconductor, named `rbase_*` (`scripts/analyze.R`).
`rbase_read_state` records when each release was read, by which analyzer build, and "ok"
or the analyzer's error; it is pipeline state and the data merge does not copy it.

`FIRST_ANALYSED` in `scripts/config.R` is the oldest release whose every base package
reads. It is 0.49, R's first release: a live check with analyzer 0.5.2 read every
package present in 0.49 (base), 1.0.0 (base, splines), 2.0.0 (12 packages) and 4.6.2 (all
14), with no failures. Releases before `FIRST_ANALYSED` would get release rows but no
code rows; none do today. The releases between those four were not each read.

## The daily run

`.github/workflows/update.yml` runs every day at 06:00 UTC (the origin also starts it on time;
see the guard job), in three steps:

1. `scripts/prior.R` fetches the published `r-base.db` and `manifest.json` from the rolling
   `current` release.
2. `scripts/update.R` brings R Core (`rbase_core_members`), the accounts and the commits up to
   date, then reads the releases that have no `rbase_read_state` row, oldest first, at most 40.
3. `scripts/publish.R` publishes `manifest.json` on every run, and `r-base.db` when it changed.

Per-release rows (`rbase_releases`, `rbase_package_releases`, `rbase_recommended`) accumulate
across runs; `rbase_packages` and `rbase_authors` are rebuilt from all stored releases each run,
so a run that reads only a newer release keeps each package's first release. A tarball is
downloaded up to three times. A release that cannot be downloaded, or whose tarball is damaged,
stays unread and the next run tries it again.

### manifest.json

It always describes the published `r-base.db`, also after a run that changed nothing.

- `db_filename`, `db_bytes`, `db_sha256`, `tables`: the file and its rows per table.
- `generated_at`: when that database was made. If a run has to write the description again,
  because the published manifest was missing or described another file, it is that run's time.
- `last_checked`: when a run last finished. The data merge waits for this date, so it moves every
  day, also when R has no new commits.
- `complete`: no listed release is left unread. Until it is true, dispatch the workflow again,
  one run at a time. It can turn false on a day when no figure changes, when a new R release is
  listed and its tarball is not there yet.
- `analyser_failures`: the releases the analyser failed on, each with `r_version` and `outcome`
  (its error, for the whole release or package by package). They count as read, so `complete`
  can be true beside them.
- `changed`: whether the last run changed the database.

### Reading a release again

A release the analyser fails on is recorded in `rbase_read_state` and is not tried again each
day. The job summary and `analyser_failures` name it. To read it again, after a one-off failure
or with a new analyser, run the workflow by hand with the versions in `reread`, separated by
commas or spaces:

```
gh workflow run update.yml --repo r-observatory/r-base -f reread="4.6.2, 4.5.0"
```

That run reads them whatever the budget of 40, and replaces everything stored for them. If one
cannot be downloaded, its old rows stay and the next run reads it without being asked. If a
package's newest release fails this time, the release before it is read again as well, to put
back the rows kept only for the newest one (`rbase_datasets`, `rbase_description_fields`).

The order in which releases are read, failures on the way and later repairs make no difference
to the tables. Only `read_at` and the numbers in `content_id` depend on them.

### When a run stops

A stopped run is red and publishes nothing, and the job summary says why. The published files
stay as they were, and the next run starts from them. Besides a source that cannot be read, it
stops when:

- GitHub does not say whether the `current` release exists, after four tries. Only HTTP 404
  means there is none and starts the history; so does a release without `r-base.db`.
- The published database or manifest cannot be downloaded whole.
- The list of R's releases is short: a CRAN folder lists no R tarball, r-hub's list is empty, or
  a release already stored is missing. The message names it. The folders read are `R-0` to `R-4`
  and any later major version r-hub lists.
- `reread` names something that is not a listed release.
- The new database has fewer releases than the published manifest counts. To start the history
  over on purpose, delete both files from the release first.

A publish can also stop half way. Between the two files, the next run repairs the manifest.
Between deleting an old file and renaming the new one, the summary gives the `gh` command that
finishes it, and no later run publishes until that is done.

### Exports

An R function is `exported` in `rbase_functions` when the package's NAMESPACE lists it in
`export()` or an `exportPattern()` matches it. A package with no NAMESPACE (base, and every
package before R 1.7) exports all its R functions, and its `n_internal` is 0. In the
summary, `n_fns_r_exported`, `n_fns_r_not_exported` and the `loc_per_fn_exported_*`,
`loc_per_fn_internal_*` and `npars_exported_*` columns are computed from these flags; the rest
are the analyser's own. `n_exports`, the same in
`rbase_api_history` and `rbase_code_summary`, counts declared exports, so it is NA without a
NAMESPACE.

Per package, `rbase_api_history.exports_added` and `exports_removed` compare the exported
function names with the package's previous analysed release. `[]` means compared, and none. They
are NA for the first, when one of the two releases has a NAMESPACE and the other does not, and
when a release between the two is unread or the analyser failed on the package there. Once that
release is read, both comparisons are filled in.

`rbase_description_fields` holds only each package's newest release, and has no rows: no base
package sets any of the fields it keeps. `rbase_attached` (pipeline state, like
`rbase_read_state`) keeps the packages each release attaches, to rebuild `rbase_packages`.
