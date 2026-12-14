test_that("Case 3.2a: read_repertoires handles strict pairing correctly", {
  output_dir <- create_test_output_dir()
  on.exit(cleanup_output_dir(output_dir))

  schema_features <- c("v_call", "j_call", "junction_aa")

  sample_file <- test_ig_data()

  idata <- read_repertoires(
    path = sample_file,
    schema = make_receptor_schema(
      features = schema_features,
      chains = c("IGH", "IGK")
    ),
    barcode_col = "cell_id",
    locus_col = "locus",
    umi_col = "duplicate_count",
    output_folder = output_dir,
    preprocess = NULL,
    postprocess = NULL,
    rename_columns = NULL
  )

  annotations <- idata$annotations |> collect()
  receptors <- idata$receptors |> collect()

  # Sanity check
  expect_false(nrow(annotations) == 0)

  expect_setequal(colnames(idata$receptors), c(do.call(paste0, expand.grid(c(schema_features, "locus"), c(".x", ".y"))), imd_schema("receptor")))

  expect_equal(receptors |> select(-imd_receptor_id) |> distinct() |> nrow(), nrow(receptors))
  expect_equal(receptors |> select(imd_receptor_id) |> distinct() |> nrow(), nrow(receptors))

  chains_stats <- annotations |>
    summarise(n_chains = n(), .by = imd_barcode) |>
    summarise(n = n(), .by = n_chains)

  # We should see the receptors with two chains only, nothing more, nothing less
  expect_setequal(2, chains_stats$n_chains)

  # Each cell should have both IGH and IGK
  cell_loci <- annotations |>
    group_by(imd_barcode) |>
    summarise(
      loci = list(sort(unique(locus))),
      n_loci = n_distinct(locus),
      .groups = "drop"
    )

  # All cells should have exactly 2 loci
  expect_true(all(cell_loci$n_loci == 2))

  # All cells should have both IGH and IGK
  res <- cell_loci |>
    distinct(loci) |>
    pull(loci)
  expect_equal(res[[1]], c("IGH", "IGK"))
})

test_that("paired imports release temporary tables on success and failure", {
  dir <- withr::local_tempdir()
  cached_tables <- function() {
    duckplyr::read_sql_duckdb("
      SELECT table_name
      FROM duckdb_tables()
      WHERE temporary AND prefix(table_name, 'imd_import_')
    ") |>
      collect() |>
      pull(table_name)
  }
  read_pair <- function(output, postprocess = NULL) {
    read_repertoires(
      path = test_ig_data(),
      schema = make_receptor_schema(c("v_call", "j_call", "junction_aa"), c("IGH", "IGK")),
      barcode_col = "cell_id",
      locus_col = "locus",
      umi_col = "duplicate_count",
      output_folder = file.path(dir, output),
      preprocess = NULL,
      postprocess = postprocess,
      rename_columns = NULL
    )
  }

  before <- cached_tables()
  idata <- read_pair("snapshot")
  expect_identical(colnames(idata)[1:2], c("imd_receptor_id", "imd_chain_id"))
  expect_identical(cached_tables(), before)

  fail <- function(data) {
    expect_length(setdiff(cached_tables(), before), 1L)
    stop("postprocessing failed")
  }
  expect_error(read_pair("failed", postprocess = list(fail = fail)), "postprocessing failed")
  expect_identical(cached_tables(), before)
})

test_that("Case 3.2b: read_repertoires() handles relaxed pairing and excludes artifacts", {
  output_dir <- create_test_output_dir()
  on.exit(cleanup_output_dir(output_dir))

  # Test relaxed IGH + (IGK|IGL) pairing
  schema_features <- c("v_call", "j_call", "junction_aa")

  sample_file <- test_ig_data()

  idata <- read_repertoires(
    path = sample_file,
    schema = make_receptor_schema(
      features = schema_features,
      chains = c("IGH", "IGK|IGL") # Relaxed pairing syntax
    ),
    barcode_col = "cell_id",
    locus_col = "locus",
    umi_col = "duplicate_count",
    output_folder = output_dir,
    preprocess = NULL,
    postprocess = NULL,
    rename_columns = NULL
  )

  expect_setequal(colnames(idata$receptors), c(do.call(paste0, expand.grid(c(schema_features, "locus"), c(".x", ".y"))), imd_schema("receptor")))

  # Sanity check
  annotations <- idata$annotations |> collect()
  receptors <- idata$receptors |> collect()

  expect_false(nrow(annotations) == 0)

  expect_equal(receptors |> select(-imd_receptor_id) |> distinct() |> nrow(), nrow(receptors))
  expect_equal(receptors |> select(imd_receptor_id) |> distinct() |> nrow(), nrow(receptors))

  chains_stats <- annotations |>
    summarise(n_chains = n(), .by = imd_barcode) |>
    summarise(n = n(), .by = n_chains)

  # We should see the receptors with two chains only, nothing more, nothing less
  expect_setequal(2, chains_stats$n_chains)

  # Each cell should have both IGH and IGK
  cell_loci <- annotations |>
    group_by(imd_barcode) |>
    summarise(
      loci = list(sort(unique(locus))),
      n_loci = n_distinct(locus),
      .groups = "drop"
    )

  # All cells should have exactly 2 loci
  expect_true(all(cell_loci$n_loci == 2))

  # All cells should have both IGH and IGK
  res <- cell_loci |>
    distinct(loci) |>
    pull(loci)
  expect_setequal(res, list(c("IGH", "IGK"), c("IGH", "IGL")))

  # Identify artifact cells from original data (those with IGH + IGK + IGL)
  original_data <- readr::read_tsv(sample_file, show_col_types = FALSE)
  artifact_cells <- original_data |>
    group_by(cell_id) |>
    summarise(
      has_igh = "IGH" %in% locus,
      has_igk = "IGK" %in% locus,
      has_igl = "IGL" %in% locus,
      .groups = "drop"
    ) |>
    filter(!((has_igh & has_igk & !has_igl) | (has_igh & !has_igk & has_igl))) |>
    pull(cell_id)

  cells_in_result <- unique(annotations$imd_barcode)

  # Artifact cells should NOT be in the result
  expect_false(any(artifact_cells %in% cells_in_result))
})

test_that("read_repertoires handles duplicate paired-chain entries correctly", {
  output_dir <- create_test_output_dir()
  on.exit(cleanup_output_dir(output_dir))

  test_data <- make_duplicate_chain_test_data()

  temp_file <- tempfile(fileext = ".tsv")
  readr::write_tsv(test_data, temp_file)
  on.exit(unlink(temp_file), add = TRUE)

  schema_features <- c("v_call", "j_call", "junction_aa")

  idata_strict <- read_repertoires(
    path = temp_file,
    schema = make_receptor_schema(features = schema_features, chains = c("IGH", "IGL")),
    barcode_col = "cell_id",
    locus_col = "locus",
    umi_col = "umi_count",
    output_folder = output_dir,
    preprocess = NULL,
    postprocess = NULL,
    rename_columns = NULL
  )

  annotations <- idata_strict$annotations |> collect()

  # Should select highest UMI count for each locus
  igh_chains <- annotations |> filter(locus == "IGH")
  igl_chains <- annotations |> filter(locus == "IGL")

  # Should have selected the chains with highest UMI
  expect_equal(igh_chains$junction_aa, "CBRW") # 150 UMI
  expect_equal(igl_chains$junction_aa, "CASL") # 80 UMI
})

test_that("read_repertoires handles tied max UMI counts for paired chains", {
  output_dir <- create_test_output_dir()
  on.exit(cleanup_output_dir(output_dir))

  test_data <- make_duplicate_chain_test_data(tied = TRUE)

  temp_file <- tempfile(fileext = ".tsv")
  readr::write_tsv(test_data, temp_file)
  on.exit(unlink(temp_file), add = TRUE)

  schema_features <- c("v_call", "j_call", "junction_aa")

  idata_strict <- read_repertoires(
    path = temp_file,
    schema = make_receptor_schema(features = schema_features, chains = c("IGH", "IGL")),
    barcode_col = "cell_id",
    locus_col = "locus",
    umi_col = "umi_count",
    output_folder = output_dir,
    preprocess = NULL,
    postprocess = NULL,
    rename_columns = NULL
  )

  annotations <- idata_strict$annotations |> collect()

  # Should select highest UMI count for each locus
  igh_chains <- annotations |> filter(locus == "IGH")
  igl_chains <- annotations |> filter(locus == "IGL")

  # Should have selected the chains with highest UMI
  expect_equal(igh_chains$junction_aa, "CARW") # first one
  expect_equal(igl_chains$junction_aa, "CASL") # first one as well
})

for (mode in c("strict", "relaxed")) {
  test_that(paste("read_repertoires()", mode, "pairing preserves receptor identity"), {
    dir <- withr::local_tempdir()
    path <- file.path(dir, "paired.tsv")
    loci <- switch(mode, strict = c("TRA", "TRB"), relaxed = c("IGH", "IGK", "IGL"))
    chains <- switch(mode, strict = c("TRA", "TRB"), relaxed = c("IGH", "IGK|IGL"))
    keys <- if (mode == "strict") 600000L else 300000L
    # Interleave contigs across scan blocks to exercise parallel ID assignment.
    write_repertoire_ordering_fixture(path, loci, keys = keys, shuffle_rows = TRUE)
    idata <- read_repertoire_ordering_fixture(
      path, file.path(dir, "snapshot"), chains, preprocess = NULL,
      barcode_col = "cell_id", umi_col = "umi_count", repertoire_schema = NULL
    )

    cells <- idata$annotations |>
      summarise(
        rows = n(), loci = n_distinct(locus),
        ids = n_distinct(imd_receptor_id, na.rm = TRUE),
        missing_ids = sum(as.integer(is.na(imd_receptor_id))),
        .by = cell_id
      ) |>
      summarise(
        cells = n(),
        bad_cells = sum(as.integer(rows != 2L | loci != 2L | ids != 1L | missing_ids != 0L))
      ) |>
      collect()
    mapping <- idata$annotations |>
      distinct(receptor_key, imd_receptor_id) |>
      summarise(
        pairs = n(), keys = n_distinct(receptor_key),
        ids = n_distinct(imd_receptor_id, na.rm = TRUE)
      ) |>
      collect()

    expect_equal(
      c(as.list(cells), as.list(mapping)),
      list(cells = 2L * keys, bad_cells = 0, pairs = keys, keys = keys, ids = keys)
    )
  })
}
