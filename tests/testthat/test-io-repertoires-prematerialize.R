test_that("imports without prematerialization preserve counts without checkpoints", {
  dir <- withr::local_tempdir()
  keys <- 12000L
  checkpoints <- function() {
    duckplyr::read_sql_duckdb("
      SELECT table_name
      FROM duckdb_tables()
      WHERE temporary AND prefix(table_name, 'imd_import_')
    ") |>
      collect() |>
      pull(table_name)
  }
  before <- checkpoints()
  annotation_files <- function() list.files(tempdir(), pattern = "^immundata-import-annotations-")
  files_before <- annotation_files()

  for (mode in c("uncounted", "bulk", "single", "strict", "relaxed")) {
    paired <- mode %in% c("strict", "relaxed")
    cell <- paired || mode == "single"
    loci <- switch(mode, strict = c("TRA", "TRB"), relaxed = c("IGH", "IGK", "IGL"), "TRA")
    chains <- if (mode == "relaxed") c("IGH", "IGK|IGL") else loci
    tsv <- file.path(dir, paste0(mode, ".tsv"))
    parquet <- file.path(dir, paste0(mode, ".parquet"))
    write_repertoire_ordering_fixture(tsv, loci, keys = keys, shuffle_rows = TRUE)
    suppressMessages(
      duckplyr::read_csv_duckdb(tsv, options = list(delim = "\t"), prudence = "stingy") |>
        duckplyr::compute_parquet(parquet)
    )

    for (path in c(tsv, parquet)) {
      stage <- paste0(path, "-stage")
      idata <- read_repertoires(
        path, make_receptor_schema(c("v_call", "j_call", "junction_aa"), chains),
        output_folder = paste0(path, "-snapshot"), locus_col = "locus",
        barcode_col = if (cell) "cell_id" else NULL,
        umi_col = if (cell) "umi_count" else NULL,
        count_col = if (mode == "bulk") "umi_count" else NULL,
        rename_columns = NULL, repertoire_schema = "patient",
        prematerialize = FALSE, prematerialize_folder = stage,
        preprocess = if (cell) list(deduplicate = function(data, manifest) distinct(data)) else NULL,
        postprocess = list(check_cache = function(data) {
          expect_false(dir.exists(stage))
          expect_setequal(checkpoints(), before)
          expect_setequal(annotation_files(), files_before)
          data
        })
      )

      multiplier <- if (mode == "bulk") 10L else 1L
      data <- idata$annotations
      observed <- data |>
        summarise(
          rows = n(), ids = n_distinct(imd_chain_id),
          keys = n_distinct(receptor_key), receptors = n_distinct(imd_receptor_id),
          bad = sum(as.integer(is.na(imd_count) | is.na(imd_receptor_id) |
            is.na(imd_repertoire_id) | imd_count != expected_count * multiplier))
        ) |>
        collect()
      mappings <- data |>
        distinct(receptor_key, imd_receptor_id) |>
        summarise(mappings = n()) |>
        pull(mappings)
      rows <- keys * if (paired) 4L else 2L
      expect_equal(as.list(observed), list(
        rows = rows, ids = rows, keys = keys, receptors = keys, bad = 0
      ))
      expect_equal(mappings, keys)
    }
  }
})
