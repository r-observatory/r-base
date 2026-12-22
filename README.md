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

`.github/workflows/update.yml` runs `scripts/update.R` every day at 06:00 UTC (the origin also
starts it on time; see the guard job) and publishes `r-base.db` and `manifest.json` on the
rolling `current` release, only when the database changed.

A run downloads the prior `r-base.db`, brings R Core (`rbase_core_members`), the accounts and
the commits up to date, then reads the releases that have no `rbase_read_state` row, oldest
first, at most 40. Per-release rows (`rbase_releases`, `rbase_package_releases`,
`rbase_recommended`) accumulate across runs; `rbase_packages` and `rbase_authors` are rebuilt
from all stored releases each run, so a run that reads only a newer release keeps each
package's first release. A release the analyser fails on is recorded in `rbase_read_state` and
is not read again. `manifest.json` says `complete` once no release is left unread; until then,
dispatch the workflow again, one run at a time.

An R function is `exported` in `rbase_functions` when the package's NAMESPACE lists it in
`export()` or an `exportPattern()` matches it. A package with no NAMESPACE (base, and every
package before R 1.7) exports all its R functions, and its `n_internal` is 0. In the
summary, `n_fns_r_exported`, `n_fns_r_not_exported` and the `loc_per_fn_exported_*`,
`loc_per_fn_internal_*` and `npars_exported_*` columns are computed from these flags; the rest
are the analyser's own. `n_exports`, the same in
`rbase_api_history` and `rbase_code_summary`, counts declared exports, so it is NA without a
NAMESPACE.

Per package, `rbase_api_history.exports_added` and `exports_removed` compare the exported
function names with the previous analysed release. They are NA for the first, when one of
the two releases has a NAMESPACE and the other does not, when a release is read after a newer
one, and when a release listed between the two has not been read yet (its download failed).
`rbase_description_fields`
holds only each package's newest release. `rbase_attached` (pipeline state, like
`rbase_read_state`) keeps the packages each release attaches, to rebuild `rbase_packages`.
