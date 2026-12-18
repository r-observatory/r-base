# r-base

This pipeline reads the packages that ship with R: each R release and the
base and recommended packages it shipped, their authors, R Core, the commits
to R's sources, and the code of R's own packages. It publishes them as
`r-base.db` on the rolling `current` release of this repository, which the
R Observatory data merge reads.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
