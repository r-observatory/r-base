# r-base

This pipeline reads the packages that ship with R: each R release and the
base and recommended packages it shipped, their authors, R Core, the commits
to R's sources with the lines they changed, R's own tests, and the code of R's
own packages. It publishes them as
`r-base.db` on the rolling `current` release of this repository, which the
R Observatory data merge reads.

The releases come from the source tarballs on CRAN, from R 0.49 (April 1997) on, and their
dates from [r-hub's list of R versions](https://api.r-hub.io/rversions/r-versions). The
commits come from [wch/r-source](https://github.com/wch/r-source), the GitHub mirror of
R's Subversion trunk, and R Core from the file `doc/AUTHORS` there.

## Get the data

`r-base.db` is about 310 MB and not compressed.

```sh
gh release download current --repo r-observatory/r-base --pattern r-base.db
```

```r
options(timeout = 1800)  # R stops a download after 60 seconds otherwise
download.file(
  "https://github.com/r-observatory/r-base/releases/download/current/r-base.db",
  "r-base.db", mode = "wb"
)
library(DBI)
con <- dbConnect(RSQLite::SQLite(), "r-base.db")

# Every R release, with its date, newest first
dbGetQuery(con, "SELECT r_version, released FROM rbase_releases ORDER BY seq DESC")

# What each release added to and removed from stats
dbGetQuery(con, "
  SELECT h.version, r.released, h.n_exports, h.exports_added, h.exports_removed
  FROM rbase_api_history h
  JOIN rbase_releases r ON r.r_version = h.version
  WHERE h.package = 'stats'
  ORDER BY r.seq DESC
")
dbDisconnect(con)
```

```python
import sqlite3
import urllib.request

urllib.request.urlretrieve(
    "https://github.com/r-observatory/r-base/releases/download/current/r-base.db",
    "r-base.db",
)
con = sqlite3.connect("r-base.db")
print(con.execute(
    "SELECT substr(committed_at, 1, 4) AS year, COUNT(*) FROM rbase_commits GROUP BY year"
).fetchall())
con.close()
```

For R's own packages together with CRAN and Bioconductor, use
[r-observatory/data](https://github.com/r-observatory/data) or the site,
[observe.rstats.dev](https://observe.rstats.dev).

## Tables

| Table | One row per | Key |
|---|---|---|
| `rbase_releases` | R release, with its date and order (`seq`) | `r_version` |
| `rbase_packages` | base package, as it is in the newest release | `name` |
| `rbase_package_releases` | base package in a release | `package`, `r_version` |
| `rbase_recommended` | recommended package in a release, with its version | `r_version`, `package` |
| `rbase_release_tests` | folder with tests in a release, with its scripts, their lines and checks | `r_version`, `place` |
| `rbase_authors` | person credited by a base package in the newest release | none |
| `rbase_core_members` | current or former member of R Core, with the first release that lists them | `name` |
| `rbase_commits` | commit to R's trunk | `revision` |
| `rbase_commit_packages` | base package a commit touched | `revision`, `package` |
| `rbase_commit_lines` | kind of file in which a commit changed lines, with how many | `revision`, `kind` |
| `rbase_commit_credits` | person credited in the subject of a commit | `revision`, `name` |
| `rbase_accounts` | commit account, with its owner where R's sources tell | `account` |
| `rbase_code_summary` | base package in a release, with its code metrics | `package`, `version` |
| `rbase_api_history` | base package in a release, with the exports added and removed | `package`, `version` |
| `rbase_functions` | function in a base package in a release (R, C and Fortran) | none |
| `rbase_call_edges` | call from one function to another in a release | none |
| `rbase_datasets` | dataset of a base package's newest release | `package`, `name` |
| `rbase_dataset_versions` | dataset in a release | `package`, `name`, `version` |
| `rbase_dataset_contents` | distinct content of a dataset | `content_id` |
| `rbase_dataset_sketches` | distinct content, with the sketch used to compare it with others | `content_id` |
| `data_dictionary` | table or column, with what it means | `table_name`, `column_name` |

`rbase_code_churn`, `rbase_description_fields` and `rbase_release_notes` have no rows.
`rbase_read_state`, `rbase_attached`, `rbase_offered`, `rbase_core_listed` and `rbase_line_rules` are
the pipeline's own state.

## What to know before you use it

- Base packages means the 14 that are base packages today. Older ones that were merged into
  these, such as `ctest`, `mva` and `ts`, have no rows of their own in the releases that
  shipped them.
- The `version` of a base package is the R release it shipped with. Versions are text and do not
  sort in order: join `rbase_releases` and sort by `seq`.
- The recommended packages are listed from R 1.3.0 on, by name and version only. Their code and
  history are in CRAN's data.
- `rbase_commits` covers R's trunk from September 1997, not the release branches. More than half
  of its commits touch none of the 14 packages, and so have no row in `rbase_commit_packages`.
- `account` is the Subversion account that made the commit, which need not be the author of the
  change. `rbase_accounts` names the owner of 31 of the 36 accounts. Four are shared or technical
  (`shared` is 1), and nothing in R's sources says whose the last one, `mike`, is.
- `rbase_commit_lines` says who committed lines, not who wrote them. An import of somebody else's code, a
  patch and the merge of a branch all count for the account that committed them. See
  [Lines by commit](#lines-by-commit) before you compare people.
- In `rbase_release_tests`, few `checks` does not mean few tests. Older scripts print what they get, and
  R compares it with saved output. See [Tests of a release](#tests-of-a-release).
- `rbase_commit_credits` has the people that a commit's subject credits, such as "thanks to Jane
  Doe". A program finds them, so some are missing. See [Credits in commits](#credits-in-commits).
- In `rbase_core_members`, `added` is the day a member was added to the list in R's source, and
  `first_released` the date of the first release that names them as one. Neither is the day they
  joined, which no list says.
- E-mail addresses of people are taken out of `subject`.

## Updates

A run starts every day at 06:00 UTC, and is done within minutes unless there is a new R release
to read. This repository keeps no dated copies; r-observatory/data, which copies these tables, does.
To see how fresh the data is, read
[manifest.json](https://github.com/r-observatory/r-base/releases/download/current/manifest.json):
`last_checked` is the last run and `generated_at` the last time the data changed.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.

## Code tables

Each base package at each R release is read by [rpkg-analyzer](https://github.com/r-observatory/rpkg-analyzer)
into the tables bioc-code-metrics writes for Bioconductor, named `rbase_*` (`scripts/analyze.R`).
`rbase_read_state` records when each release was read, by which analyzer build, and "ok"
or the analyzer's error; it is pipeline state and the data merge does not copy it.

Since 0.5.4 the analyzer also counts, for `rbase_code_summary`, the calls to other packages
(`n_external_calls`, `n_external_calls_unknown`, `n_external_packages_called`), twelve code patterns
(such as `n_bare_t_f` and `n_one_to_length`) and what a package ships besides functions (such as
`n_shiny_apps` and `n_exec_scripts`). Its
[README](https://github.com/r-observatory/rpkg-analyzer#readme) says what each one counts. These 24
columns are NULL for a release that an older analyzer read (see
[Reading a release again](#reading-a-release-again)). Which functions are called is not kept here.

0.5.5 also corrects `compiled_external_lib_exposure`, `sysreq_has_java`, `comment_lines_src`,
`comment_lines_tests` and `translations`, and for data sets the places of missing values, `crs_epsg`,
`dt_indices`, `n_nan`, `n_infinite_pos` and `n_infinite_neg`. The analyzer's README says what was
wrong before.

`FIRST_ANALYSED` in `scripts/config.R` is the oldest release whose every base package
reads. It is 0.49, the first release here: analyzer 0.5.2 read every base package of the 146
releases listed then, up to 4.6.2, with no failures, and 0.5.5 those of 0.60.1. Releases before `FIRST_ANALYSED` would get release
rows but no code rows; none do today.

## The daily run

`.github/workflows/update.yml` runs every day at 06:00 UTC (the origin also starts it on time;
see the guard job), in three steps:

1. `scripts/prior.R` fetches the published `r-base.db` and `manifest.json` from the rolling
   `current` release.
2. `scripts/update.R` brings the accounts and the commits up to date, with the lines of the commits of
   the last week, then reads the releases that have no `rbase_read_state` row, oldest first, at most
   40. Last it writes R Core
   (`rbase_core_members`) and the credits (`rbase_commit_credits`) anew, from what is stored.
3. `scripts/publish.R` publishes `manifest.json` on every run, and `r-base.db` when it changed.

To try a change, start the workflow from its branch. Such a run does all the work on a copy of the
published database, publishes nothing, and keeps the result with the run for three days as the artifact
`trial`. `-f publish=no` makes a run from `main` a trial too.

A run uses the workflow file of its own branch. In a branch that started before trials came to `main`,
that is the old file, and a run from it publishes. Merge `main` into the branch first.

```
gh workflow run update.yml --repo r-observatory/r-base --ref my-branch
```

Per-release rows (`rbase_releases`, `rbase_package_releases`, `rbase_recommended`) accumulate
across runs; `rbase_packages` and `rbase_authors` are rebuilt from all stored releases each run,
so a run that reads only a newer release keeps each package's first release. A tarball is
downloaded up to three times. A release that cannot be downloaded, or whose tarball is damaged,
stays unread and the next run tries it again. One named in `reread` stops the run instead (see
below).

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

### data_dictionary

The descriptions in `data_dictionary` come from `dictionary.csv`, which has the tables and the
columns this pipeline fills itself, and from the `dictionary.csv` that lies beside the analyser
binary for the columns it fills. Where both have a column, the row here counts. A test fails when
a published table or column has no description; the daily run skips it with
`SKIP_DICTIONARY_TEST`. A changed text goes out with the next database that is published and does
not start one.

### Reading a release again

A release the analyser fails on is recorded in `rbase_read_state` and is not tried again each
day. The job summary and `analyser_failures` name it. To read it again, after a one-off failure
or with a new analyser, run the workflow by hand with the versions in `reread`, separated by
commas or spaces:

```
gh workflow run update.yml --repo r-observatory/r-base -f reread="4.6.2, 4.5.0"
```

That run reads them whatever the budget of 40, and replaces everything stored for each one it
reads.

A new analyser starts no re-read by itself: the daily run reads only what has never been read, so
the stored releases keep the older one's figures until somebody asks. This lists the releases that
an older one read, ready for `reread`. The version in it is the one `update.yml` pins:

```
gh release download current --repo r-observatory/r-base --pattern r-base.db
sqlite3 r-base.db "SELECT group_concat(r_version, ' ') FROM rbase_read_state WHERE analyzer_version <> '0.5.5'"
```

One run can read them all. The last full re-read, of 146 releases, took 27 minutes.

The manifest does not show this: `complete` counts a release as read, whichever version read it. A
release the analyser failed on as a whole has no version, so it is not in the list;
`analyser_failures` names it.

A re-read succeeds, or the run publishes nothing. When a release in `reread` cannot be
downloaded, or the analyser fails on one that has code stored, on the whole of it or on one
package, its stored rows are left alone. The same goes for a release in which a dataset kept as an
R script has values stored and the new read gives it none. The run still tries the rest of the
list, then stops.
The job summary names every release that failed and why. Take those out of `reread` and run the
workflow again. A release with no code stored has nothing to lose: if the analyser fails on it
again, the failure is recorded again and the run goes on.

A re-read can work and find no code for a package it had before. If that was the package's
newest release, the release before it is read again too, to put back the rows kept only for the
newest one (`rbase_datasets`, `rbase_description_fields`). If that one fails, the run stops as
above, and the summary says which release in `reread` led to it.

Check that the re-read ran. Only one run can wait while another is in progress, and GitHub
cancels the waiting one when a newer one is queued, so a waiting re-read can be dropped.
`gh run list --repo r-observatory/r-base --workflow update.yml` then shows it as `cancelled`;
start it again.

The order in which releases are read, failures on the way and later repairs make no difference
to the tables. Only `read_at` and the numbers in `content_id` depend on them.

### The list of releases

A release is a tarball in CRAN's folders `R-0` to `R-4` (and those of later major versions) whose
version is digits and dots only, and that r-hub's list has too. So alphas (0.50-a1, 0.50-a4) and
second issues of a release (0.99.0a, 2.15.1-w, 3.2.4-revised) are left out.

`data/extra-releases.tsv` adds the releases that are on CRAN and not in r-hub's list, with the day
and where the day comes from. In December 2026 that is only 0.60.1.

- To add one, add its line. The next normal run reads it, wherever it is in the history, moves
  `seq` of the later ones and compares the exports of the one after it again. No `reread` is needed.
- When r-hub's list has the version too, its line is ignored and can go.
- When CRAN has no such tarball, the line does nothing, and the run warns and goes on.
- A line that has been read has to stay for as long as r-hub's list lacks the version. Without it, a
  stored release would be missing from the list, and the run stops.

### When a run stops

A stopped run is red and publishes nothing, and the job summary says why. The published files
stay as they were, and the next run starts from them. Besides a source that cannot be read, it
stops when:

- GitHub does not say whether the `current` release exists, after four tries. Only HTTP 404
  means there is none and starts the history; so does a release without `r-base.db`.
- The published database or manifest cannot be downloaded whole.
- The list of R's releases is short: a CRAN folder lists no R tarball, r-hub's list is empty, or
  a release already stored is missing. The message names it.
- `reread` names something that is not a listed release.
- A release could not be read again (see above).
- The new database has fewer releases than the published manifest counts. To start the history
  over on purpose, delete both files from the release first.

A publish can also stop half way. Between the two files, the next run repairs the manifest.
Between deleting an old file and renaming the new one, the summary gives the `gh` command that
finishes it. Every later run stops with the same command until that is done; don't delete the
files then, because the full database is on the release under a temporary name.

### Exports

An R function is `exported` in `rbase_functions` when the package's NAMESPACE lists it in
`export()` or an `exportPattern()` matches it. A package with no NAMESPACE (base, and every
package before R 1.7) exports all its R functions.

With a NAMESPACE the flags are the analyser's own, and so are the summary columns that split the
functions by them: `n_fns_r_exported`, `n_fns_r_not_exported`, `loc_per_fn_exported_*`,
`loc_per_fn_internal_*` and `npars_exported_*`. This needs analyser 0.5.3 or later, because older
ones do not know what a pattern exports. Without a NAMESPACE the analyser says that nothing is
exported, so the pipeline sets the flags and these columns.

`n_internal` counts the names of the R functions in `rbase_functions` that are not exported. A
name counts once, also when each platform has its own definition. A function that the code puts in
a list has a row too (`aspell_filter_db$Rd` in utils), so it counts. A function that gets several
names at once (`a <- b <- function(x) x`) has no row, so none of its names counts. The pipeline
makes this count itself, because the analyser's own finds every function only in a package with an
`exportPattern()`. It is 0 without a NAMESPACE.

`n_exports`, the same in `rbase_api_history` and `rbase_code_summary`, is the analyser's count of
the names in `export()` and the names an `exportPattern()` matches among those the R code assigns,
functions or not. It is the number of names in `rbase_offered`. A name counts once, and names for
one platform count. Names that only `exportMethods()` or `exportClasses()` declares do not count:
stats4 4.6.2 has 3, and R exports 10 more from it.

`n_exports` is NA without a NAMESPACE, and only then. When the analyser cannot read an
`exportPattern()` (a back reference, `\b`), it may not be able to say what the package exports. The
package then fails for that release: nothing of it is stored, and `analyser_failures` names it and
its patterns.

Per package, `rbase_api_history.exports_added` and `exports_removed` compare a release with the
package's previous analysed one:

- added: functions the release exports, whose names the previous one did not offer;
- removed: functions the previous one exported, whose names the release does not offer.

What a package offers is more than its exported functions, so a function that is now a
primitive (`max`) or an alias (`prop.table`), or that the package now exports again from another
package, is neither added nor removed:

- With a NAMESPACE, it offers every name in `export()`, its own or another package's, and the
  names an `exportPattern()` matches among those its R code assigns.
- Without one, it offers every name its R code assigns at the top level, functions or not. Base
  also offers R's primitives, read from the table in `src/main/names.c`. Names for one platform
  count, as in the list of functions.

The lists hold functions written in R code. A new primitive, such as `seq_len` in R 2.4.0, isn't
listed as added, and a name that was already a primitive or an alias isn't listed when it goes.

A function that moves to another package, and that the first no longer exports, is removed from the first: `plot` left base for
graphics in R 1.9 and is in base again since R 4.0.

`[]` means compared, and none. Both are NA for the first release, when one of the two has a
NAMESPACE and the other does not, and when a release between the two is unread or the analyser
failed on the package there. Once that release is read, both comparisons are filled in.

`rbase_offered` keeps the names each package offers in each release, as one JSON array. It is
pipeline state, like `rbase_read_state`.

### The oldest releases

R 0.49 and 0.60.0 to 0.61.3 name the files of base's R code without an extension
(`R/abline`; `funs/abline` in 0.49), so the analyser would not see them. They get one in the
copy it reads. `rbase_functions.file` has the name R gave the file.

The help of 0.49 is not Rd but an older format, which the analyser cannot read. Its counts of
help topics and of pages with examples are NA, not 0. `loc_docs` still counts its lines.

A package whose R code the analyser does not see is a failure of the analyser for that release
(see `analyser_failures`), and never a package with no code.

### Datasets kept as R scripts

R keeps most of its datasets as R scripts, such as `data/iris.R`: 79 of the 91 files in the
`data/` folder of the package datasets in R 4.6.2. The analyser reads files and can't run R, so
`scripts/data_scripts.R` runs each script and saves the objects it makes, and the analyser reads
those like any other dataset.

A script runs the way R's `data()` runs it: in the folder `data/`, with an environment of its own.
All scripts of a package run in one separate R process, which gets none of the run's environment
variables but `PATH`, so no token. It uses the C locale, as R does to build its own packages,
because the locale decides the order of a factor's levels. The package datasets isn't attached, so
no script can pick up a dataset of today's R. A script has two minutes.

In the tables:

- A script has one row for each object it makes, as `data()` gives. `data/state.R` gives
  `state.abb`, `state.name` and five more, and there is no dataset `state`.
- `file` is R's own file and `format` is `script`. `compressed_bytes` is the size of the script.
- `notes` in `rbase_dataset_versions` says where the values come from: `values from running the
  script in R 4.6.2`. That is the R that ran the pipeline, not the release that was read.
- The same values have the same `content_id` in every release.

These stay without values: `content_id` is NULL, and the dataset is still listed.

- A script that can't be run, because its syntax is too old, a function is missing or its time is
  up. Its row is the analyser's own, with `confidence` `needs_r`. This isn't a failure of the
  analyser, but it stops a re-read when the dataset had values (see above). The log names such
  scripts in one line per release, with the reason. No release up to 4.6.2 has one.
- An object the analyser has no values for, such as a function.
- `CO2` in R 2.0.0 to 2.15.1. It isn't a script but an `.rda` file saved as text, which the
  analyser can't read.

A release that was read before the pipeline ran scripts has no values for these datasets until it
is read again. This lists those releases, in the form `reread` takes:

```
sqlite3 r-base.db "SELECT group_concat(version, ' ') FROM (SELECT DISTINCT version
  FROM rbase_dataset_versions WHERE format = 'script' AND content_id IS NULL)"
```

One run can read them all. A release with a script that can't be run stays in the list.

### Accounts

`data/accounts.tsv` says who owns each account that commits to R, with the evidence from R's own
sources: the member list of an older release, which gave addresses, a copyright notice, or a commit
in which the account changes its owner's entry. Twelve are settled by the name alone: only one
member of R Core fits it, and the first commit is close to the change that added them, or later. A
shared or technical account has `shared` 1 and no name. An account nobody can be found for has no
name either.

The job summary names an account that commits and is not in the file. Add a line for it.

### Lines by commit

`scripts/commit_lines.R` counts the lines that each commit added and deleted, as git does: a line that
was changed is one deleted and one added. Binary files have no lines. The log is the one that the
commits come from, R's trunk without the commits made on branches.

| Kind | What is in it |
|---|---|
| `r` | R code of R's packages |
| `compiled` | C, C++, Fortran and Objective-C, with their headers |
| `tests` | R's own tests |
| `saved` | what the tests printed and drew, kept to compare with |
| `help` | help pages, manuals and lists of changes |
| `bundled` | code and texts of other projects that R carries, such as zlib and LAPACK |
| `generated` | what programs wrote, such as `configure` |
| `translations` | messages in other languages |
| `other` | all else, such as makefiles and scripts |

`data/line-kinds.tsv` says what kind a file is. Each line is a rule: the kind, a regular expression for
the path, a file it decides, and why. The first rule that fits decides, so the order matters. The kind
is that of the path after the commit. The places of `bundled` come from `doc/COPYRIGHTS` and its
companions for Windows and the Mac, and from the headers of the files. If you think a rule is wrong,
change its line, and its example if need be. The tests check that each example is decided by its own
rule, and the next run counts all commits again.

`generated` is for files that a program makes from something else, or all by itself. Where R's source has
both, the one that people write has the kind of its content: `gram.y` is `compiled` and `gram.c` is
`generated`. The compiler is the same. People write `noweb/compiler.nw`, which has the R code and its
explanation in one file, so it is `r` as a whole, and `cmp.R`, which is taken out of it, is `generated`.
Windows and project files that somebody made in another program and saved are `other`, because R's source
has nothing else that they come from. So is the `config.h` for Windows `compiled`: it is changed by hand,
since `configure` does not run there.

`saved` is what R's tests printed and drew, kept to compare with. R writes these lines, so they belong to
no kind that people write. But somebody looks at each difference before it is saved, so a commit that
changes only such files is work all the same. To leave out the commits in which only programs wrote, leave
out those whose rows are all `generated`, and keep those without a row.

A path can't say when a file changed hands. `acinclude.m4` was written by hand until May 2001, and
`aclocal.m4` and `config.h.in` until October 2000. A nightly program made 95 of the 109 commits to
`RJournal.bib`. All four are `generated` throughout. `FAQ` is `other`: a program makes it from
`R-FAQ.texi`, but until December 1999 it was the only copy of its text in R's source.

Nor can it tell a release script's commits from a person's to the same files. About 40 commits come at
such a script's fixed times, a new heading in `NEWS` or a new number in `VERSION`, and count like any other.

Much of R's history is files that moved and code that was laid out anew. Three rules keep that out:

- A line in which only white space changed does not count. That leaves out new indents and line ends.
- A file that moved counts only the lines that differ. git takes two files for one when they are at
  least half the same. There is no limit on how many files it compares (`-l0`).
- A copy counts only the lines that differ from the file it was made from. When a file is deleted and
  one like it stays, only its own lines count. So a move in two commits, first the copy and then the
  end of the old file, counts as little as a move in one.

These rules can't tell who wrote a line. Keep in mind:

- The first commit, of September 1997, holds all that R was by then, and a shared account made it.
- An import, such as a package that became part of R, counts as new lines for who committed it. So does
  a patch that somebody sent in, and the work on a branch when it is merged into the trunk.
- A change to every file, such as a new notice of copyright, counts like any other.
- A file that is deleted and comes back in a later commit counts both times.
- When a file is split, the lines that went to the new file count as deleted from the old one. Whether
  they count as added too depends on how many they are. If the new file has at least half of the old one,
  git takes it for a copy, and they don't. If it has less, git sees a new file, and they do.
- The rules for `bundled` take a file whole. R's own changes to zlib count as `bundled`, and code that
  was taken into a file of R's own counts as R's.

The whole log is read when no lines are stored, or when the rules or git's options changed
(`rbase_line_rules` has their hash). That takes some minutes and 400 MB. Every other run reads the
commits from a week before the newest stored one again. Like the rest of the log, the lines leave out the
oldest commits of such a short copy, in which git shows every file of R as new. A run that reads the whole
log and finds no line at all stops.

There is a known fault in reading the last week, which is older than the lines. When a branch ended
before that week and is merged in it, git makes the merge one of the oldest commits of the short copy.
The merge is then left out, and so is every commit before it. Those that no run has read yet are missing
from `rbase_commits` too, until a run reads the whole log. We know of no case: in the nine merges since
2019 that we found, the branch ended less than a day before. To repair it, `read_commits()` has to check
that it reached the newest stored commit, and if not, clone again from an earlier date.

### Tests of a release

`scripts/release_tests.R` counts R's own tests in each release, from its tarball. The scripts are parsed
and never run. `place` is `r` for the folder `tests/` of R, and otherwise the package whose folder it is.

- `files` are the scripts in the folder itself: `.R`, `.Rin`, which R makes into scripts when it runs
  the tests, and `.RR`, which the package parallel runs only when asked to. Scripts in folders below it
  are not counted. They belong to small packages that tests install, or to C programs.
- `lines` are the lines of these scripts that are neither blank nor only a comment. The `loc_tests` of
  `rbase_code_summary` counts all lines, so it is higher.
- `checks` are the calls to `stopifnot()` and to functions whose names start with `assert`, those of the
  package tools and those that a script makes for itself. A call to `stop()` is not counted, because
  the tests also make errors on purpose. It is NULL when a script of the folder can't be parsed. No
  release up to 4.6.2 has one.
- `saved_outputs` are the files named `.save`, also those for the examples in the help pages, and the
  plots that grDevices keeps to compare with.

The first tests came with R 0.62.1, the first `stopifnot()` with 1.2.0, and tests of a package with
1.9.1. The releases before 0.62.1 have a row with 0 files, so that no tests and not counted differ.

A release gets its row when it is read. One that was stored before the table was there is downloaded
again for it, with a wait between two downloads. If that fails, the job summary says so, and the next
run tries again. A change to how tests are counted reaches the stored releases only when they are
[read again](#reading-a-release-again).

### Credits in commits

`scripts/credits.R` reads the subjects in `rbase_commits`. A first and last name counts when it
follows words that give credit: "thanks to", "from", "with", or "by", also after a word that says
what for, such as "reported by" or "patch from". In a list, each name counts. Somebody whom one
subject credits like that also counts where a subject has the name alone in brackets or at its end,
or before what they gave, as in "Jane Doe's patch". Initials alone, one name alone and names in
other places don't count. A person who was a member of R Core at the time of the commit is left
out. That is from the day they were added to the list, or from the first commit of their own account
if that is earlier, to the month they left.

The table is made anew from all stored subjects in every run, so a change to the rule or to the
files below also reaches the old rows. The next run publishes it. Nothing has to be read again.

- `data/credit-names.tsv` corrects what the rule finds: `found` is the name in the subject and
  `name` the one to store. It is empty when `found` is no credit. With a `revision` a line is for
  that commit only. Every name found up to December 2026 was looked at. A new name is taken as the
  rule finds it, and the job summary of that run lists it, with the subject. If it is wrong, add a
  line to the file.
- `data/not-listed.txt` names the people who asked not to be listed. They are left out of
  `rbase_commit_credits`, and `[name removed]` stands for the name in `rbase_commits.subject`, in
  any capitals and in every spelling that this file or `data/credit-names.tsv` has. Move the
  person's lines from there to `data/not-listed.txt`, so that one file names them and not two. For
  a line "Jane Doe", Jane Doe-Smith is another person and stays, but of Mary Jane Doe only the first
  word is left. A line with a single word is not applied, because it would be taken out of ordinary
  text.

What the second file can't do, and what whoever asks should be told: the name stays in that file and
in the history of this repository, which are public; in `rbase_core_members`, `rbase_accounts`,
`rbase_authors` and `rbase_package_releases`, if it is there; in the dated copies of the site's
database that [r-observatory/data](https://github.com/r-observatory/data/releases) has published; in
the job summaries and logs of earlier runs, for as long as GitHub keeps them; and in R's own log.

The job summary says what each line did in that run, by its number and not by the name, such as
"Line 2: name taken out of 102 subjects". Look at it after the first run with a new line. "Nothing to
take out in this run" then means that the commits write the name in another way. In later runs it is as
it should be, because the name is gone from the stored subjects.

When a line is taken out again, the name comes back only in the commits that are read from then on.
Each run reads those from a week before the newest stored one again, so they show it too. All older
ones keep `[name removed]`, and the person has no credit for them. Tried with a person credited in 103
commits: 8 came back. The others need the whole log read again, which a run does only when
`rbase_commits` is empty or the rules for [lines](#lines-by-commit) changed.

An e-mail address is taken out before a subject is stored. One in brackets behind a name goes with
its brackets, and `[address removed]` stands for any other. An address ends in a top-level domain
that exists, by IANA's list in `data/top-level-domains.txt`. So code such as `x@Dim`, `Authors@R` or
`fit@cov.unscaled` stays, and so does `R-core@...`. A slot that ends like a domain, such as
`x@my.name`, is taken for an address.

### Since when somebody is listed

R has said in every release from 0.60.0 (December 1997) on who is in R Core: in its README up to
1.1.1, and in AUTHORS from 1.2.0. `data/core-lists.tsv` has the first and the last release up to
4.6.2 that lists each member, and the day they were added to the list on R's trunk (`added`). A note
counts when it corrects the list: the README of 0.63.3 calls its own list out of date and says that
Brian Ripley and Guido Masarotto are now members. A note about anything else does not, such as the
one in 1.6.0 that Martyn Plummer and Duncan Murdoch have write access.

Newer releases are added when they are read, in `rbase_core_listed`. If a release's AUTHORS can't be
read, the release is stored without its list, the job summary says so, and every run tries it again.
A new member needs no line in the file: `added` is then the day a run first saw them.

R's AUTHORS has never dropped a member, but it can change how a name is written. When a stored name is
gone from it and another is new, `rbase_core_members` stays as it was, with its dates, and the job
summary names both. Then change the name in `data/core-lists.tsv` and `data/accounts.tsv`, or add a
line for a new member.

`on_first_list` marks the nine people on the list of 0.60.0. That README says that the group
exists since mid-1997, so "since 1997 or before" holds for them.

### Other tables

`rbase_description_fields` holds only each package's newest release, and has no rows: no base
package sets any of the fields it keeps. `rbase_attached` (pipeline state, like
`rbase_read_state`) keeps the packages each release attaches, to rebuild `rbase_packages`.
