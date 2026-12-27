# cran-code-metrics

This pipeline computes code and quality metrics for every version of every CRAN
package, archived packages included, by cloning each package's
`github.com/cran` repository (one commit per CRAN release) and analyzing every
version with [rpkg-analyzer](https://github.com/r-observatory/rpkg-analyzer).
No package code is run. On 2026-12-25 it held 212,446 versions of 34,915
packages. The results are three SQLite databases, published as a GitHub release.

For each package version it records structural metrics (file counts, lines of
code by language, compiled-code share), function counts (exported vs internal),
documentation and testing signals, security and code-health scanners,
portability and licensing fields, and per-file churn (added and deleted lines
per release, from `git log --numstat`). Cross-version metrics (release cadence,
API stability, dependency drift, cold-removal rate, and more) are derived from
the ordered version series.

## Get the data

Each release has three databases, compressed with [zstd](https://facebook.github.io/zstd/):

| Asset | Download | Unpacked | Holds |
|---|---|---|---|
| `cran-code-metrics.db.zst` | 515 MB | 2.0 GB | metrics, functions, call graphs, churn |
| `cran-data-metrics.db.zst` | 190 MB | 1.1 GB | the datasets packages ship |
| `cran-release-text.db.zst` | 97 MB | 600 MB | DESCRIPTION fields and NEWS of every version |

```sh
gh release download --repo r-observatory/cran-code-metrics --pattern cran-code-metrics.db.zst
zstd -d cran-code-metrics.db.zst
```

```r
options(timeout = 3600)  # R stops a download after 60 seconds otherwise
download.file(
  "https://github.com/r-observatory/cran-code-metrics/releases/latest/download/cran-code-metrics.db.zst",
  "cran-code-metrics.db.zst", mode = "wb"
)
system2("zstd", c("-d", "cran-code-metrics.db.zst"))  # needs the zstd command

library(DBI)
con <- dbConnect(RSQLite::SQLite(), "cran-code-metrics.db")

# One package, release by release
dbGetQuery(con, "
  SELECT version, released, loc_r, n_exports, has_tests
  FROM cran_code_summary
  WHERE package = 'jsonlite'
  ORDER BY released
")

# Its most complex R functions now
dbGetQuery(con, "
  SELECT name, exported, file, line, cyclocomp
  FROM cran_functions
  WHERE package = 'jsonlite' AND lang = 'r'
  ORDER BY cyclocomp DESC
  LIMIT 10
")
dbDisconnect(con)
```

```python
import shutil
import sqlite3
import urllib.request
from compression import zstd  # Python 3.14+; on older versions use the zstandard package

urllib.request.urlretrieve(
    "https://github.com/r-observatory/cran-code-metrics/releases/latest/download/cran-code-metrics.db.zst",
    "cran-code-metrics.db.zst",
)
with zstd.open("cran-code-metrics.db.zst") as src, open("cran-code-metrics.db", "wb") as dst:
    shutil.copyfileobj(src, dst)
con = sqlite3.connect("cran-code-metrics.db")
print(con.execute(
    "SELECT COUNT(*), COUNT(DISTINCT package) FROM cran_code_summary"
).fetchone())
con.close()
```

For CRAN's data together with the other R Observatory sources, use
[r-observatory/data](https://github.com/r-observatory/data) or the site,
[observe.rstats.dev](https://observe.rstats.dev).

## Tables

Each of the three databases has:

- `data_dictionary` - what each table and column means.

`cran-code-metrics.db`:

- `cran_code_summary` - one row per package version, with the metric columns and
  its release date, `released`. Key `package`, `version`. Lists, such as
  `authors` and `dep_list`, are JSON text.
- `cran_api_history` - exported-symbol additions and removals per version, as
  JSON arrays. Key `package`, `version`.
- `cran_code_churn` - added and deleted lines, one row per `package`, `version`
  and `file`.
- `cran_functions` - one row per function of the latest version, R and compiled.
- `cran_call_edges` - one row per call from one function to another in the latest
  version. `graph` says which: `r`, `c`, `fortran`, `rust`, or `native` for calls
  from R into compiled code.
- `cran_external_calls` - one row per function of another package that the R code
  of the latest version calls, with the number of `calls`. `called_package` is the
  other package, `base` among them, and NULL where the analyzer cannot tell whose
  function it is.
- `cran_vignettes` - one row per vignette per version. Key `package`, `version`,
  `file`; `is_current` marks the newest version's.
- `cran_description_fields` - the latest analysed version's RdMacros,
  RoxygenNote, SystemRequirements, Language, LazyData, Date and `Config/*`
  DESCRIPTION fields, each value capped at 16,384 bytes. Key `package`, `field`.
- `cran_release_notes` - the NEWS section for the latest analysed version, when
  the analyzer found one, capped at 16,384 bytes. Key `package`.
- `cran_archived_meta` - the DESCRIPTION of the last version of packages that have
  been archived. Key `package`.
- `cran_author_package_span` - the first and last version of a package each author
  is named in. Key `author_key`, `package`.
- `cran_version_state` - for each stored version, the tag commit and tree its
  rows were read from, the version and commit before it in that walk, its
  deprecation signals and its `rows_generation`. Pipeline state: the data merger
  does not copy it, and the code manifest counts the summary rows it lacks.

`cran-data-metrics.db`:

- `cran_datasets` - one row per dataset a package ships. Key `package`, `name`.
- `cran_dataset_versions` - which content a dataset had in each version. Key
  `package`, `name`, `version`; `content_id` leads to the next table.
- `cran_dataset_contents` - one row per distinct content, with its shape, columns
  and value summaries. Key `content_id`.

`cran-release-text.db` keeps the text history of every version. DESCRIPTION fields are whole;
release notes are cut at 16,384 bytes:

- `cran_description_history` - every DESCRIPTION field. Key `package`, `version`,
  `field`.
- `cran_release_notes_history` - every NEWS section found. Key `package`,
  `version`.
- `cran_release_text_versions` - which versions were read. Key `package`,
  `version`.

A run takes this last database from the newest release that carries it and starts
it empty only when no release ever has.

Since 0.5.4 the analyzer writes 24 more counts, and `cran_code_summary` has a column
for each:

- Calls to other packages: `n_external_packages_called`, `n_external_calls` and
  `n_external_calls_unknown`.
- Patterns in the R code: `n_bare_t_f`, `n_one_to_length`, `n_library_in_function`,
  `n_equals_na`, `n_class_equals`, `n_vector_op_in_condition`, `n_absolute_paths`,
  `n_download_without_mode`, `n_eval_parse`, `n_shell_paste`, `n_setenv` and
  `n_internal_function`.
- What the package ships besides functions: `n_shiny_apps`, `n_htmlwidgets`,
  `n_rmarkdown_templates`, `n_quarto_extensions`, `n_rstudio_addins`, `n_stan_files`,
  `n_java_files`, `n_python_files` and `n_exec_scripts`.

## What to know before you use it

- `cran_functions`, `cran_call_edges` and `cran_external_calls` have the latest version
  of each package only. An older version's functions are in the dated release from when
  it was the latest.
- `cran_code_summary` has archived packages and every old version. For CRAN as it
  is now, join on the package and version in the `packages` table of
  [cran-feed](https://github.com/r-observatory/cran-feed).
- Every figure comes from reading the source, so calls made while a package runs are
  not in the call graph. NULL means there is no figure, which is not zero.
- `analyzer_version` says which build read a row. In December 2026 every version was
  read again with 0.5.5. A package that could not be fetched then keeps its older rows:
  their 24 new columns are NULL, and it has no rows in `cran_external_calls`. Compare
  packages on rows of one build.
- `cold_removal_rate` and `deprecation_infrastructure_maturity` rest on the names of the
  deprecated functions, which were wrong up to `rows_generation` 2: they were those of the
  replacements. A package with a deprecation call has NULL in both until it has been read
  again. The rate leaves out patterns in NAMESPACE, and NULL also means that no export was
  ever removed by name.
- `undocumented_params_rate` is right from 0.5.5 on. In a row of an older build it is
  too high for many packages.
- 0.5.5 also corrects `compiled_external_lib_exposure`, `sysreq_has_java`,
  `comment_lines_src`, `comment_lines_tests` and `translations`, and for data sets the
  places of missing values, `crs_epsg`, `dt_indices`, `n_nan`, `n_infinite_pos` and
  `n_infinite_neg`. The analyzer's README says what was wrong in the rows of an older
  build.
- `confidence` in `cran_dataset_versions` is `exact`, `degraded` or `unmeasured`. An
  unmeasured dataset has no `content_id`.
- What the metrics mean is in the
  [analyzer's README](https://github.com/r-observatory/rpkg-analyzer#readme).

## Updates

A run starts every day at 04:00, 10:00 and 16:00 UTC. The day's first run makes the
release `metrics-YYYY-MM-DD`, and later ones replace its files. No run uploads to a
release once a later day's release exists, and old releases are kept (see
Retention). To see how fresh the data is, read `generated_at` in
[code-manifest.json](https://github.com/r-observatory/cran-code-metrics/releases/latest/download/code-manifest.json).
A new version is here once `github.com/cran` has it.

Each release carries `code-manifest.json`, `data-manifest.json` and `text-manifest.json`, one per database, with its rows per table. A manifest describes the SQLite file (`db_filename`, `db_bytes`, `db_sha256`) and the asset that carries it (`asset_filename`, `asset_bytes`, `asset_sha256`). Assets named `swap-prev-` are the copies a later run of the day replaced; leave them alone.

A release carries one form of each database, and releases from before the switch to zstd carry the plain `.db` files. Setting `PUBLISH_FORM=plain` for the workflow publishes the plain files again. A separate `run-status.json`, written alongside but not published, carries the `changed` and `bootstrap_complete` flags that drive the shard loop.

## Retired columns

These columns are no longer published in `cran_code_summary`. Each leaves the
database on the first shard written by the analyzer version named.

- `has_website`, `copyright_holder_declared` (analyzer 0.5.0)

## Running

```sh
Rscript tests/testthat.R          # unit tests
Rscript scripts/update.R out/     # analyze the next shard of packages, carry-forward
Rscript scripts/update.R out/ --bootstrap   # re-analyze everything from scratch
```

The update reads the prior databases from `out/`, analyzes a shard of packages
that are new or have a new release, and writes the updated code and dataset
databases plus their manifests. The bootstrap fills the full catalog over
several runs: each shard is published so progress survives a restart, and the
workflow keeps starting shards until the catalog is complete or a time budget
is reached. Set `GITHUB_TOKEN` so git fetches are authenticated.

The tests run from the repository root and need R with RSQLite, DBI, jsonlite, digest, testthat and withr, plus bash, jq, zstd, git and sqlite3 on PATH. The release tests in `test-publish.R` skip without bash or jq, and those that read or write a `.zst` skip without zstd. Point `RPKG_ANALYZER_BIN` at an rpkg-analyzer binary (the workflows pin v0.5.5) to run the tests that need a real analyzer; without one they skip. A few tests skip when `rpkg-analyzer` is on PATH, so name the binary through the variable rather than PATH.

`test-record-memo.R` also runs the builds that `RPA_TEST_BIN_040` and `RPA_TEST_BIN_050` name. `test-record-parse-corpus.R` holds the record parse and the dataset memo to the per-line parser over whole corpora of analyzer output when `RPA_PARSE_CORPUS_050` and `RPA_PARSE_CORPUS_040` name them as absolute paths: every `*.ndjson` or `*.ndjson.gz` file below, where the files under `mv/<package>/` are one package's versions in name order. With `RPA_PARSE_CORPUS_REPORT` set it appends one line per corpus, the label, the files read and the files found identical, separated by tabs.

The descriptions in `data_dictionary` come from `dictionary.csv`, which has the tables and the columns this pipeline fills itself, and from the `dictionary.csv` that lies beside the analyzer binary for the columns it fills. Where both have a column, the row here counts. A test fails when a published table or column has no description; the daily run skips it with `SKIP_DICTIONARY_TEST`. A changed text goes out with the next shard that is published and does not start one.

## Notes

Each package is cloned, analyzed across all its versions, and deleted before the
next one, so peak disk stays small. Repositories that no longer exist are skipped
and recorded in the manifest. All metrics are computed from git and the package
source; there is no external `cloc` dependency.

CRAN served a few versions from `src/contrib/Transit` and deleted each when it was replaced, so `github.com/cran` never tagged them and CRAN's archive does not hold them (Rcpp 1.1.1-1, in April 2026, is one). `scripts/transit-versions.csv` lists each with the tag it follows, when CRAN listed it, and a copy in a dated Posit Package Manager snapshot pinned by its SHA-256. After the clone, each listed version is committed onto the tag it follows, byte for byte from that copy, and tagged, so the walk reads it between that tag and the next release and its churn is counted against that tag. A package with a listed version that has no row is queued, an archived one included. A copy that cannot be downloaded or does not match its checksum fails the package at the clone stage and its stored rows stay as they are. Posit's copies give `RSPM` as DESCRIPTION's `Repository` and carry no `MD5` file, so a Transit version's churn counts `MD5` as removed.

Moving the rpkg-analyzer pin re-queues every package unless `ANALYZER_SAME_OUTPUT` in `scripts/config.R` also names the build the stored rows came from. Add a build there only when the analyzer gate has shown that it reproduces the pinned build record for record, and quote the gate report in the pin PR; to rescan on purpose, set the list to the new pin alone, as 0.5.5 does. `test-workflow-analyzer-pin.R` fails while the pinned build is missing from the list, so the choice is made in the PR that moves the pin. Each run prints the output class and how many latest rows it covers, and the manifests carry `analyzer_version`, `output_class` and `n_latest_on_build` under `bootstrap`.

A rescan goes a shard at a time, and every shard is published. A package keeps all its rows until its shard has read every version of it again, so the database holds rows of both builds for a while, and no package is without its rows. A run that reaches its time budget starts the next one, and the schedule starts one too. To see how far it is, compare `n_latest_on_build` in the manifest with `n_analyzed` beside it, the number of packages stored; `latest_by_build` in `run-status.json` counts the latest rows of each build. The re-read is over when `n_remaining` is 0. `n_latest_on_build` can then still be a little below `n_analyzed`: by the parked packages and by those the analyzer cannot read.

Stored packages that CRAN no longer lists, not even in its archive, come last and are read again once too. One whose repository is gone as well keeps its old rows, and is parked after repeated failures. A later analyzer does not try it again by itself; `--unpark` does.

When none are left, look at `parked` in the manifests. A package that the new build could not read keeps its old rows, and is parked after repeated failures. While it is parked it gets no new releases either. `--unpark` tries it again, and `analyze` or `timeout` above 0 there means some rows are still the old build's.

Going back to 0.5.3 means going back to the scripts of that time as well, and they do not know `cran_external_calls`. Drop the table in the same step, or it stays in the database and goes stale. The pin alone cannot go back: each shard would then delete calls and write none, and the retention check would soon stop the publishing.

In the API history, `exports_added`, `exports_removed` and `n_exports` come from the pipeline's own reading of the NAMESPACE, not from the analyzer. When a version is read again, the diff of the version after it is worked out again too, even if that one is not read.

Each worker gives rpkg-analyzer a directory of its own for the package it analyses, `work/.rpa/<package>`, and removes it when the package is done. `RPKG_ANALYZER_CACHE_DIR` names a cache there, so a compiled file that did not change between versions is parsed once, and `RPKG_ANALYZER_STATS` names a statistics file. Builds before 0.5.1 read neither variable. Set `RPA_CACHE` to `off` (or `false`, `no`, `0`) in the workflow's environment to leave the cache out; the output is the same either way.

Each shard's log carries an `analyzer:` line (versions analysed, seconds, compiled files and the share taken from the cache, cache errors, verify mismatches, incomplete parses) and a `worker time:` line (clone, extract, analyzer, record parse, metrics, other). `run-status.json` keeps the same figures under `analyzer_stats` and `worker_phases`; the published manifests do not carry them.

An `analyzer memory:` line follows the `analyzer:` line. From a build that writes the figures (0.5.2 and later) it gives the largest resident and virtual peak of any analyzer run in the shard, each with its package, the most bytes one data file kept, and the packages with a file over the analyzer's data budget. `analyzer_stats` holds the same figures (`peak_rss_kb`, `peak_vm_kb`, `data_kept_max`, `data_over_budget`) and the five largest peaks by package under `peaks`. The peaks are read from `/proc`, so a build run off Linux reports none, and an older build prints `no memory figures from this build`.

A `worker memory:` line follows the `worker time:` line and the version skip lines: the largest peak resident size of any worker, read from its own `/proc/self/status` when its package is done, and the largest result a worker returned, as R holds it in memory, each with its package. `run-status.json` keeps them under `worker_memory`. The peak leaves out the copy of the result the worker then sends to the parent, and there is no peak off Linux.

Each analyzer run is held to `ANALYZER_MEMORY_LIMIT_MB` MiB of address space with `prlimit --as`, where `prlimit` is on the path. The default is 3072 and `0` means no limit. The analyzer aborts when an allocation fails, so a run that asks for more exits with status 134: its package fails with stage `crash`, nothing is written for it and its stored rows stay as they were. The `prlimit` call also passes `--core=0`, so an analyzer aborted at the limit leaves no core file on the runner. A failure with a non-zero exit names the limit it ran under in its reason, so an abort at the limit can be told from another crash. The self-check runs under the same limit. The shard plan prints the limit in force and `run-status.json` keeps it as `analyzer_memory_limit_mb`. Without `prlimit`, as on macOS, there is no limit and the plan line says so. After surrounding whitespace is trimmed, `ANALYZER_MEMORY_LIMIT_MB` takes a whole number written in digits alone, at most 2147483647, and any other value, an empty one included, leaves the default. A build before 0.5.2 runs with no limit either: when an allocation fails it can write a wrong record and exit 0, and that record would replace the stored row. The run reads the analyzer's version once and works out the limit from it, so a pin back to an older build, or an older build on the path of a local run, turns the limit off, and the plan line says why.

A package's own line in the shard log names each non-zero exit status its analyzer runs ended with and how many versions ended that way, as in `[analyzer exit 134 x1]`. Such a package always prints its line, whether it then failed or its versions fell back to the R metrics.

A queued package reads only the versions whose stored rows are not current: a new tag, a tag that moved, a version with no recorded commit, a row from another analyzer build or rows generation, a row with metrics or detail still to fill, and so on. The rest keep their stored rows, including `assessed_at` and `assessed_with`. Set the repository variable `VERSION_SKIP` to `0`, `false`, `off` or `no`, in any case, to turn this off, and every queued package reads all its versions again. Any other value, an empty one included, leaves it on. Turning it off does not rewrite rows a faulty skip already wrote: a package's rows are read whole again the next time it is queued, or at once with `--requeue=<pkg,...>` (the `requeue` input of a manual run). A pull request that changes the rows R writes for one version bumps `ROWS_GENERATION` in `scripts/config.R` and regenerates the golden in `tests/testthat/fixtures/rows-golden.json`, so stored rows from before the change are read again at each package's next queue event.

Generation 3 corrects the names of the deprecated functions. Nothing else in a row changed, so only the packages with a deprecation call in any version are queued for it. They come after all others, a shard at a time, and every shard is published. Until a package has been read, `cold_removal_rate` and `deprecation_infrastructure_maturity` are NULL on its newest row, so no figure from the old names is left beside the new ones. The log line `packages to re-read for their deprecated functions` counts those still to come and those parked, as in `120, and 2 parked`. The re-read is over when the first number is 0. `n_remaining` in the manifest is no sure sign, because it leaves out the packages that failed in the same run. A run that reaches its time budget leaves the rest to the next one. A package that cannot be fetched, or whose repository has no version tags, is parked and keeps NULL. So does a package with a deprecation call and no row in `cran_version_state`, until it is read.

To regenerate the golden, set `rows_generation` to `ROWS_GENERATION` and `output_class` to the output class of the pinned build, then take the two digests from the test log. `test-rows-generation.R` prints `fallback digest:` when the R-only digest no longer matches, on any machine, and prints `analyzer digest:` on every run with an analyzer. The `analyzer` digest is recorded from the Test workflow's log, since it is taken on Linux x86_64 with the pinned build, and the Test workflow fails while the golden has none. A new output class alone needs a new golden and no bump, because rows outside the class are read again anyway. So does a change confined to `scripts/metrics/`, which moves only the `fallback` digest: `scripts/metrics/` runs only on the R fallback, and a row the fallback writes names no analyzer build, so it is outside every output class and is read again whenever its package is next queued. The Test workflow, on pull requests and pushes to main, is where the golden is enforced. The update workflow's unit tests set `ROWS_GOLDEN_ADVISORY=1`, and there a digest or output class that no longer matches, or a missing `analyzer` digest, skips with the same note, so it cannot stop the daily run. The `.rda` files under `tests/testthat/fixtures/rows-golden/` are committed rather than written at test time, because `save()` records the running R version in the file.

With the skip on, each shard's log carries a `version skip:` line after the `worker time:` line: how many of the listed versions were read, the reasons in the order the rules ask them (`new 2, moved 1`, or `none`), how many export diffs were redone, and how many packages were queued with nothing read. The `version skip invariants:` line under it counts, among the packages the shard wrote, those with other than one latest row and those with a current dataset link or vignette on a version other than the newest. Both counts should be 0. The log line is the shard's own. `latest_off` and `current_off` in `run-status.json` and in the code manifest under `bootstrap` make the same two counts over the whole database, and `n_versions_unrecorded` there counts stored versions with no recorded commit, which the skip reads again. With `VERSION_SKIP` off, a shard prints `version skip: off` in place of both lines.

## Retention

The update workflow's prune step runs on the schedule only. It lists the published `metrics-` releases and passes their tags to `scripts/prune.R` with `KEEP: "all"`, which selects none of them, so the step deletes no published release. The legacy `code-` and `data-` releases are not in that list. After surrounding whitespace is trimmed, `KEEP` takes `all` in any case or a whole number written in digits alone, at most 2147483647, and the step fails on any other value.

Still deleted: drafts of `metrics-` releases from earlier days, `swap-prev-` and `swap-next-` staging assets (other than one that takes back the name of an asset the release has lost), an asset whose upload did not finish (cleared when a run repairs the release it builds on, when a same-day publish replaces an asset, and when the prune step sweeps an earlier release that still carries a staging copy of it), and, on today's release only, an unfinished draft and the other form of each database (compressed or not).

Per-function and call detail (`cran_functions`, `cran_call_edges`, `cran_external_calls`) covers each package's latest version only, so an older version's detail lives only in the dated releases published while it was the latest. The per-version summaries are in the newest release. `KEEP=all` stays until a retention rule for these metrics releases is approved on its own.

## Feedback

Found a bug, a wrong number, or a missing package? Report it at [r-observatory/feedback](https://github.com/r-observatory/feedback/issues/new/choose). All feedback about R Observatory, the site, the data, and the pipelines, is tracked in one place.
