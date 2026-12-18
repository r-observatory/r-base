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
