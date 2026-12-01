# Keep test-wide state consistent across test_check(), test_local(), and
# test_file(), then restore it after the complete test run.
withr::local_envvar(
  c(
    DUCKPLYR_FALLBACK_INFO = "FALSE",
    DUCKPLYR_FALLBACK_COLLECT = "0",
    DUCKPLYR_FALLBACK_AUTOUPLOAD = "0",
    DUCKPLYR_FALLBACK_VERBOSE = "FALSE"
  ),
  .local_envir = testthat::teardown_env()
)

withr::local_options(
  list(
    immundata.verbose = FALSE,
    rlib_message_verbosity = "quiet"
  ),
  .local_envir = testthat::teardown_env()
)

# Default to one DuckDB thread per testthat worker.
local({
  threads <- Sys.getenv("IMD_TEST_DUCKDB_THREADS", unset = "1")
  if (!grepl("^[1-9][0-9]*$", threads)) {
    stop("IMD_TEST_DUCKDB_THREADS must be a positive integer.", call. = FALSE)
  }

  settings <- duckplyr::read_sql_duckdb("SELECT current_setting('threads') AS threads") |>
    dplyr::collect()
  previous_threads <- settings$threads[[1L]]
  con <- utils::getFromNamespace("get_default_duckdb_connection", "duckplyr")()
  restore_threads <- glue::glue_sql("SET threads TO {previous_threads}", .con = con)
  withr::defer(
    duckplyr::db_exec(restore_threads),
    envir = testthat::teardown_env()
  )
  duckplyr::db_exec(glue::glue_sql("SET threads TO {threads}", .con = con))
})
