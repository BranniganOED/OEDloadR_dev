testthat::test_that("shared data root follows option, environment, then working directory", {
  old_option <- getOption("OEDloadR.data_dir")
  old_env <- Sys.getenv("OEDLOADR_DATA_DIR", unset = NA_character_)
  on.exit(options(OEDloadR.data_dir = old_option), add = TRUE)
  on.exit({
    if (is.na(old_env)) Sys.unsetenv("OEDLOADR_DATA_DIR") else Sys.setenv(OEDLOADR_DATA_DIR = old_env)
  }, add = TRUE)

  option_root <- tempfile("option-root-")
  environment_root <- tempfile("environment-root-")
  options(OEDloadR.data_dir = option_root)
  Sys.setenv(OEDLOADR_DATA_DIR = environment_root)
  testthat::expect_identical(OEDloadR:::oed_data_root(), normalizePath(option_root, mustWork = FALSE))

  options(OEDloadR.data_dir = NULL)
  testthat::expect_identical(OEDloadR:::oed_data_root(), normalizePath(environment_root, mustWork = FALSE))
  Sys.unsetenv("OEDLOADR_DATA_DIR")
  testthat::expect_identical(
    OEDloadR:::oed_data_root(),
    normalizePath(file.path(getwd(), "OEDloadR data"), mustWork = FALSE)
  )
})

testthat::test_that("cache policy honors precedence and dataset defaults", {
  valid <- tempfile(fileext = ".xlsx")
  file.copy(testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx"), valid)

  testthat::expect_equal(OEDloadR:::oed_cache_max_age("LAUS"), 1)
  testthat::expect_equal(OEDloadR:::oed_cache_max_age("QCEW", current_request = TRUE), 7)
  testthat::expect_equal(OEDloadR:::oed_cache_max_age("QCEW", current_request = FALSE), 90)
  testthat::expect_equal(OEDloadR:::oed_cache_max_age("Data"), 30)
  testthat::expect_equal(OEDloadR:::oed_cache_max_age("Data", MaxAge = 2.5), 2.5)

  testthat::expect_equal(
    OEDloadR:::oed_cache_decision(valid, "Data", Refresh = "never")$reason,
    "refresh_never"
  )
  testthat::expect_equal(
    OEDloadR:::oed_cache_decision(valid, "Data", Refresh = "always")$status,
    "stale"
  )
  testthat::expect_equal(
    OEDloadR:::oed_cache_decision(valid, "Data", Refresh = "never", Overwrite = TRUE)$reason,
    "overwrite"
  )
  testthat::expect_error(OEDloadR:::oed_cache_max_age("Data", MaxAge = -1), class = "oed_invalid_input")
})

testthat::test_that("successful downloads write auditable metadata sidecars", {
  directory <- tempfile("metadata-cache-")
  dir.create(directory)
  destination <- file.path(directory, "download.xlsx")
  source <- testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
  plan <- OEDloadR:::oed_apply_cache_policy(
    tibble::tibble(destination_path = destination, download_url = "https://example.org/download.xlsx"),
    dataset = "Data"
  )

  result <- OEDloadR:::oed_run_download_plan(
    plan,
    command = "test_metadata",
    download_one = function(index) {
      file.copy(source, destination)
      destination
    }
  )
  metadata_path <- paste0(destination, ".metadata.json")
  testthat::expect_equal(result$plan$download_status, "downloaded")
  testthat::expect_true(file.exists(metadata_path))
  metadata <- jsonlite::read_json(metadata_path, simplifyVector = TRUE)
  testthat::expect_equal(metadata$command, "test_metadata")
  testthat::expect_equal(metadata$dataset, "Data")
  testthat::expect_equal(metadata$source_url, "https://example.org/download.xlsx")
  testthat::expect_true(nzchar(metadata$hash))
})

testthat::test_that("failed refresh returns the prior validated workbook", {
  destination <- tempfile(fileext = ".xlsx")
  file.copy(testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx"), destination)
  plan <- OEDloadR:::oed_apply_cache_policy(
    tibble::tibble(destination_path = destination, download_url = "https://example.org/download.xlsx"),
    dataset = "QCEW",
    Refresh = "always"
  )

  testthat::expect_warning(
    result <- OEDloadR:::oed_run_download_plan(
      plan,
      command = "test_stale_fallback",
      download_one = function(index) stop("simulated outage")
    ),
    class = "oed_stale_cache_used"
  )
  testthat::expect_equal(result$plan$download_status, "stale_cache_used")
  testthat::expect_identical(result$paths, destination)
  testthat::expect_true(OEDloadR:::oed_xlsx_is_valid(destination))
  testthat::expect_equal(nrow(result$failures), 0L)
  diagnostics <- OEDloadR:::oed_download_diagnostics(
    "test_stale_fallback", result$plan, result$failures
  )
  testthat::expect_equal(diagnostics$network_downloads_planned, 1L)
  testthat::expect_equal(diagnostics$files_reused, 1L)
  testthat::expect_equal(diagnostics$files_stale, 1L)
})

testthat::test_that("download limits reject ambiguous and unsafe values", {
  testthat::expect_equal(OEDloadR:::oed_validate_download_limit(0, "MaxDownloads"), 0)
  testthat::expect_equal(OEDloadR:::oed_validate_download_limit(Inf, "MaxDownloads"), Inf)
  for (value in list(-1, 1.5, NA_real_, c(1, 2), "2")) {
    testthat::expect_error(
      OEDloadR:::oed_validate_download_limit(value, "MaxDownloads"),
      class = "oed_invalid_input"
    )
  }
})
