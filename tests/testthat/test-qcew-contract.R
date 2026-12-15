qcew_fixture <- function() {
  testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
}

testthat::test_that("QCEW local mode preserves its canonical schema", {
  result <- oed_qcew(paths = qcew_fixture())
  required <- c(
    "geography", "year", "quarter", "period_type", "date", "naics",
    "industry", "ownership", "units", "employment", "wages",
    "units_suppressed", "employment_suppressed", "wages_suppressed"
  )
  testthat::expect_true(all(required %in% names(result)))
  testthat::expect_s3_class(result, "oed_qcew")
  testthat::expect_type(result$employment, "double")
  suppression <- result[c("units_suppressed", "employment_suppressed", "wages_suppressed")]
  testthat::expect_true(any(as.matrix(suppression)))
  testthat::expect_equal(nrow(oed_failures(result)), 0L)
  testthat::expect_s3_class(oed_source_metadata(result)$reconciliation, "data.frame")
})

testthat::test_that("QCEW NAICS availability is source metadata", {
  result <- oed_qcew(paths = qcew_fixture(), naics = "31", naics_match = "prefix")
  availability <- oed_source_metadata(result)$naics_availability
  testthat::expect_s3_class(availability, "data.frame")
  testthat::expect_true(all(availability$requested_naics == "31"))
  testthat::expect_true(all(availability$found))
})

testthat::test_that("QCEW local parsing is independent of download policy", {
  auto <- oed_qcew(paths = qcew_fixture(), refresh = "auto")
  never <- oed_qcew(paths = qcew_fixture(), refresh = "never", max_downloads = 0)
  testthat::expect_equal(auto, never, ignore_attr = TRUE)
  testthat::expect_equal(oed_diagnostics(never)$files_downloaded, 0L)
  testthat::expect_equal(oed_diagnostics(never)$files_reused, 1L)
})
