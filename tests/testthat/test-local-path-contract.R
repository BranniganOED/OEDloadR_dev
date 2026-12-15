local_qcew_path <- function() {
  testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
}

local_laus_path <- function() {
  testthat::test_path("fixtures", "laus", "laus_all_areas_sa_2000_2026.xlsx")
}

testthat::test_that("every local preview uses the canonical plan schema", {
  plans <- list(
    data = oed_data(paths = local_qcew_path(), preview = TRUE),
    qcew = oed_qcew(paths = local_qcew_path(), preview = TRUE),
    laus = oed_laus(paths = local_laus_path(), preview = TRUE)
  )
  required <- c(
    "request_id", "source", "item", "download_url", "destination_path",
    "parameters", "status", "status_reason", "cache_valid",
    "download_performed", "created_at", "started_at", "completed_at", "error"
  )
  for (plan in plans) {
    testthat::expect_true(all(required %in% names(plan)))
    testthat::expect_identical(plan$status, "cached")
    testthat::expect_true(plan$cache_valid)
  }
})

testthat::test_that("invalid local paths fail before parsing", {
  testthat::expect_error(oed_data(paths = character(), preview = TRUE), class = "oed_invalid_input")
  testthat::expect_error(oed_qcew(paths = NA_character_, preview = TRUE), class = "oed_invalid_input")
  testthat::expect_error(oed_data(paths = "missing.xlsx"), class = "oed_local_file_invalid")
})

testthat::test_that("local LAUS applies canonical year bounds", {
  bounded <- oed_laus(paths = local_laus_path(), years = 2025, throttle = 0)
  testthat::expect_true(all(bounded$year == 2025L))
  testthat::expect_true("2025-10" %in% oed_source_metadata(bounded)$missing_months)
  testthat::expect_error(
    oed_laus(paths = local_laus_path(), years = 1970, throttle = 0),
    class = "oed_invalid_input"
  )
})
