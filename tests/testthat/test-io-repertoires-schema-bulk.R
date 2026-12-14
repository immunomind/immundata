test_that("read_repertoires() bulk counts match the original receptor keys", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "bulk.tsv")
  keys <- 1000000L
  # Preserve the two blocks of observations from the issue #24 reproducer.
  first <- tibble::tibble(
    patient = rep(paste0("TEST", 1:4), each = keys / 4L),
    cell_type = "CD4",
    locus = "TRA",
    v_call = "TRAV1",
    j_call = "TRAJ1",
    junction_aa = paste0("synthetic_receptor_", seq_len(keys)),
    expected_count = seq_len(keys) + 1L,
    umi_count = 1L
  )
  readr::write_tsv(first, path)
  first$umi_count <- first$expected_count - 1L
  readr::write_tsv(first, path, append = TRUE)

  idata <- read_repertoire_ordering_fixture(
    path, file.path(dir, "snapshot"), preprocess = NULL,
    count_col = "umi_count", repertoire_schema = c("patient", "cell_type", "locus")
  )
  expect_repertoire_ordering_counts(idata, rows = 2000000L, receptors = keys)
})
