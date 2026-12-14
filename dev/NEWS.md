# Releases

---

## immundata 0.3.0 (December 2026)

This release focuses on bug fixes and immune repertoire reading optimisations.

### New features and improvements

* Optimized `read_repertoires()` by saving intermediate results to cache. In a
  52-million-receptor benchmark, imports ran 2.1 to 16.5 times as fast as on
  `immundata` `0.1.0` with RAM usage reduction in tens of gigabytes.

  All runs used DuckDB 1.5.5, duckplyr 1.2.2, eight threads, and a 32 GiB
  DuckDB memory limit. Everything was tested on DuckDB 2.0 as well.

  Each cell shows the baseline → optimized result. Peak RAM is process RSS.
  Peak temp disk includes staging files and DuckDB spill.

  | Input | Branch | Time (s) | Peak RAM (GiB) | Peak spill (GiB) | Peak temp disk (GiB) |
  | --- | --- | ---: | ---: | ---: | ---: |
  | TSV | Uncounted | 63.3 → 30.5 | 38.6 → 30.1 | 7.6 → 0 | 8.7 → 2.2 |
  | TSV | Bulk with counts | 66.4 → 32.1 | 37.7 → 34.6 | 9.5 → 2.4 | 10.5 → 4.2 |
  | TSV | Single-chain | 246.6 → 41.6 | 38.4 → 27.3 | 73.6 → 0 | 74.8 → 1.4 |
  | TSV | Strict pairing | 820.7 → 83.9 | 53.2 → 35.4 | 184.4 → 0 | 186.7 → 2.7 |
  | TSV | Relaxed pairing | 861.7 → 84.8 | 52.6 → 35.7 | 186.9 → 0 | 189.3 → 2.7 |
  | Parquet | Uncounted | 63.2 → 28.0 | 37.8 → 30.5 | 8.7 → 0 | 8.7 → 1.2 |
  | Parquet | Bulk with counts | 63.2 → 29.8 | 37.7 → 34.6 | 7.2 → 3.3 | 7.2 → 4.1 |
  | Parquet | Single-chain | 243.7 → 25.2 | 38.5 → 25.3 | 72.2 → 0 | 72.2 → 1.4 |
  | Parquet | Strict pairing | 853.5 → 52.7 | 53.2 → 34.1 | 226.4 → 0 | 226.4 → 2.8 |
  | Parquet | Relaxed pairing | 870.6 → 52.6 | 53.2 → 34.5 | 226.4 → 0 | 226.4 → 2.8 |

* In `read_repertoires()`, set `prematerialize = FALSE` to skip
  package-created staging files and checkpoint tables. This mode assigns
  deterministic IDs and uses chain column values to break UMI ties.
  The default `TRUE` gives the best import performance.

### Bug fixes

* Fixed missing or incorrect receptor assignments during multithreaded
  `read_repertoires()` imports, including when preprocessing changes the
  order of chain rows ([#24](https://github.com/immunomind/immundata/issues/24)).
* Fixed `top_n()` selecting lower-scoring receptors during multithreaded
  ranking within repertoires. When `with_ties = FALSE`, the lowest receptor
  IDs win ties.

### Documentation and maintenance

* `annotate_seurat()` now uses the optional `SeuratObject` package to add
  metadata to Seurat objects. This reduces the dependencies needed for
  annotation.
* Added large-data regression tests for receptor IDs, counts, and `top_n()`
  ranking. Continuous integration now runs the test suite with one and two
  DuckDB threads.

---

## immundata 0.2.0 (November 2026)

This release adds abundance-based receptor selection and improves handling of
incomplete receptor features, missing values, and empty filtered datasets.

### New features and improvements

* Added `top_n()` to keep the most abundant receptors in each repertoire, or
  across the whole dataset when repertoires are undefined. Selection supports
  counts or proportions, deterministic tie-breaking, and optional inclusion of
  all receptors tied at the cutoff with `with_ties = TRUE`. All observations of
  selected receptors are retained, including paired chains, and existing
  repertoire and strata summaries are recalculated.
* `agg_receptors()` now excludes rows with missing, empty, or whitespace-only
  values in the receptor-defining features before chain selection. This also
  applies during `read_repertoires()` ingestion. For paired receptors, a complete
  chain can now be selected even when an incomplete chain has a higher UMI count.
* `filter_immundata()` skips a redundant join when `seq_options` is `NULL`.
* Count-mode downsampling detects duplicate units during its existing
  aggregation. It still warns and collapses duplicate rows.

### Bug fixes

* Filtering out all observations now returns an empty `ImmunData` object while
  preserving repertoire and strata definitions, instead of failing when
  restoring stratum labels. Regex filters retain matches when different
  patterns produce the same column name.
* `read_manifest()` now rejects duplicate paths after normalization. On Windows,
  it recognizes drive and UNC paths written with backslashes.
* `from_immunarch()` now preserves typed missing values during conversion,
  preventing numeric columns from being read as text while retaining literal
  `"NA"` strings.
* Annotation column-limit checks no longer materialize lazy duckplyr tables
  just to count their columns.
* Fixed spurious progress-list warnings from `read_repertoires()` when running
  preprocessing or postprocessing strategies with verbose output.

### Documentation and maintenance

* Clarified in the README that receptor definitions are set during ingestion
  and that changing the receptor schema requires re-reading the source data.
* Clarified the `read_immundata()` help and updated the README clone example to
  use `collect(idata)`.
* Annotation errors for missing columns now point users to `colnames(idata)`.
  The annotation limit error shows `remove_limit = TRUE`.
* Reduced verbosity in test helpers and made test-wide options and environment
  settings consistent across test entry points, restoring them after each run.
  
---

## immundata 0.1.0 (August 2026)

This release introduces manifests as the input-file annotation interface and
makes repertoire, strata, and provenance state more explicit and reliable.

### Breaking changes

* Renamed the input repertoire metadata interface to avoid confusion with the
  `metadata.json` snapshot file. `read_metadata()` is replaced by
  `read_manifest()`. In `read_repertoires()`, use `manifest`,
  `manifest_file_col`, and `path = "<manifest>"` instead of `metadata`,
  `metadata_file_col`, and `path = "<metadata>"`. The default manifest file
  column is now `"file"` rather than `"File"`.
* `read_repertoires()` now uses `repertoire_schema = "<auto>"` by default. This
  creates one repertoire per input file, or one per manifest row when paths are
  supplied by a manifest. Set `repertoire_schema = NULL` to retain the previous
  behavior of leaving repertoires undefined.
* `agg_strata()` now uses the argument names `schema` and `prefix` instead of
  `by` and `strata_name_prefix`.
* Removed the `ImmunData$metadata` accessor. Use `idata$repertoires` for the
  repertoire definitions and summaries, and use manifests for annotations
  associated with input repertoire files.
* For extension developers, `imd_schema("metadata_filename")` is now
  `imd_schema("manifest_filename")`, and the unused `imd_files()$receptors`
  entry has been removed.

### New features and improvements

* `read_repertoires()` now works approximately 60 times faster by 
  combining CSV, TSV, and compressed text inputs into
  one temporary Parquet file before processing by default. This avoids repeated
  text scans in downstream duckplyr queries while retaining original input
  paths in provenance. Use `prematerialize = FALSE` to disable it or
  `prematerialize_folder` to select the temporary storage directory. I recommend you
  to use it pretty much always.
* Added `read_manifest()` for CSV, TSV, TXT, and in-memory manifests. It infers
  common delimiters, resolves file-relative paths, validates file availability,
  and adds normalized source paths for joining to repertoire data. The special
  `repertoire_schema = "<manifest>"` value defines repertoires from all manifest
  columns.
* Promoted strata to first-class `ImmunData` state. Objects now expose
  `schema_strata` and a `$strata` table; `agg_strata()` and `rename_strata()`
  update this state, and snapshots persist and restore it.
* Added grouped mutation through `.by` in `mutate_immundata()` and
  `dplyr::mutate()` methods for `ImmunData`, including a duckplyr-compatible
  fallback for grouped summary expressions.
* Added `conflicts = c("error", "replace")` to the annotation functions.
  Existing annotation columns are protected by default, while intentional
  replacement is allowed for columns that do not define core `ImmunData`
  state.
* `mutate()`, `compute()`, and annotation operations now preserve repertoire,
  strata, and provenance state when the biological grouping has not changed.
  Filtering and downsampling rebuild affected repertoire and strata summaries
  and retain existing stratum labels when possible.
* Added consistent progress control to manifest reading, repertoire ingestion
  and aggregation, and snapshot reading and writing. Use `verbose = FALSE` for
  individual calls or `options(immundata.verbose = FALSE)` globally.
* Snapshot metadata now stores repertoire and strata definitions and validates
  them against the Parquet annotation columns when loading. Older metadata
  formats remain readable and are upgraded in memory when necessary.
* Provenance now includes derived artifact locations (`artifacts_root` and
  `artifacts_path`) associated with the project home and current snapshot.

### Bug fixes

* Corrected repertoire-level cell and receptor counts for paired-chain data and
  prevented chain rows from inflating `n_barcodes`, `n_receptors`, receptor
  proportions, and repertoire-occurrence counts.
* Made `imd_repertoire_id` assignment deterministic by ordering repertoire
  schema values before assigning identifiers.
* Scoped single-cell barcodes by source filename during chain selection and
  pairing, preventing identical barcode strings from different input files from
  being treated as the same cell.
* Sequence filters now retain every chain belonging to a matched receptor,
  including exact, regular-expression, Hamming, and Levenshtein matching.
  Distance calculations no longer use the k-mer prefilter, and temporary DuckDB
  table names are unique across repeated operations.
* Fixed downsampling with DuckDB 1.5 and later, preserved annotation columns in
  bulk count mode, retained provenance and strata state, and made `n = 1` mean
  an absolute sampling depth of one.
* Hardened ingestion against duplicate manifest paths, negative bulk counts,
  missing argument columns, and collisions between custom and canonical locus
  columns.
* Prevented `mutate()` and annotation replacement from overwriting system,
  receptor-schema, repertoire-schema, or strata-defining columns.
* Fixed Windows path handling in the test and example infrastructure.

### Documentation and maintenance

* Reworked the package documentation around biological units, lazy duckplyr
  workflows, ingestion, aggregation, filtering, annotation, snapshots, and
  provenance, and moved website generation to altdoc.
* Removed the unused ggplot2 dependency and raised the minimum supported dplyr
  version to 1.2.1.