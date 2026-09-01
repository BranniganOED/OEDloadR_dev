qcew_fixture <- function() {
  testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
}

qcew_cached_plan <- function(download_dir) {
  destination <- file.path(
    download_dir,
    OEDloadR:::data_safe_filename("QCEW Oregon 2025 Annual")
  )
  file.copy(qcew_fixture(), destination)
  signature <- OEDloadR:::qcew_request_signature(
    Years = 2025,
    Periods = "Annual",
    Geographies = "Oregon",
    Ownership = "All Ownerships",
    ReportType = "All Industries",
    IndustryLevel = "Total, all industries",
    IndustrySuperSector = "0000",
    IndustrySector = "00",
    Industry = "0000"
  )
  tibble::tibble(
    geo_id = 1L,
    geography = "Oregon",
    qcew_area = "41010000000",
    year = 2025L,
    qcew_period_code = "00",
    qcew_period_label = "Annual",
    geo_type = "State",
    area_type = "01",
    geo_code = "00000",
    qcew_ownership = "00",
    qcew_ownership_label = "All Ownerships",
    qcew_report_type = "1",
    qcew_report_type_label = "All Industries",
    qcew_industry_level = "0",
    request_signature = signature,
    download_url = "https://example.org/qcew.xlsx",
    destination_path = destination,
    download_status = "cached"
  )
}

testthat::test_that("QCEW Paths mode obeys the canonical schema and diagnostics contract", {
  result <- OED_QCEW_Table(Paths = qcew_fixture())

  testthat::expect_s3_class(result, "oed_qcew")
  testthat::expect_equal(nrow(result), 1113L)
  key <- result[c("geography", "year", "qcew_period_label", "naics", "ownership", "employment", "wages")]
  testthat::expect_false(any(duplicated(key)))
  testthat::expect_true(inherits(result$date, "Date"))
  testthat::expect_true(all(c(
    "geo_type", "area_type", "geo_code", "qcew_area",
    "qcew_period_code", "qcew_period_label", "qcew_ownership",
    "qcew_report_type", "date"
  ) %in% names(result)))
  testthat::expect_false(any(c("workbook", "path", "downloaded") %in% names(result)))
  testthat::expect_equal(OED_Diagnostics(result)$files_reused, 1L)
  testthat::expect_named(
    OED_Diagnostics(result)$reconciliation,
    c("geography", "year", "qcew_period_label", "complete", "units_gap", "employment_gap", "wages_gap")
  )
  testthat::expect_equal(nrow(OED_Failures(result)), 0L)
  empty_availability <- OED_NAICS_Availability(result)
  testthat::expect_equal(nrow(empty_availability), 0L)
  testthat::expect_named(empty_availability, names(OEDloadR:::qcew_empty_naics_availability()))

  filtered <- OED_QCEW_Table(
    Paths = qcew_fixture(),
    NAICS = "11",
    ReportNAICSAvailability = FALSE
  )
  availability <- OED_NAICS_Availability(filtered)
  testthat::expect_equal(availability$requested_naics, "11")
  testthat::expect_true(availability$found)
  testthat::expect_equal(availability$status, "found")
  testthat::expect_equal(nrow(OED_NAICS_Availability(tibble::tibble())), 0L)
})

testthat::test_that("fully cached QCEW work is network-free and does not consume MaxRequests", {
  download_dir <- tempfile("qcew-cache-")
  dir.create(download_dir)
  plan <- qcew_cached_plan(download_dir)
  OEDloadR:::oed_write_manifest(plan, download_dir, "OED_QCEW_Table")

  testthat::local_mocked_bindings(
    oed_request_perform = function(...) stop("network must not be called"),
    qcew_get_years = function(...) stop("year metadata must not be called"),
    qcew_get_geography_lookup = function(...) stop("geography metadata must not be called"),
    .package = "OEDloadR"
  )

  result <- OED_QCEW_Table(
    Years = 2025,
    Periods = "Annual",
    Geographies = "Oregon",
    DownloadDir = download_dir,
    MaxRequests = 0,
    Offline = TRUE
  )

  local <- OED_QCEW_Table(Paths = qcew_fixture())
  testthat::expect_identical(names(result), names(local))
  testthat::expect_equal(nrow(result), nrow(local))
  testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 0L)
  testthat::expect_equal(OED_Diagnostics(result)$files_reused, 1L)
})

testthat::test_that("every requested QCEW geography is validated", {
  lookup <- tibble::tibble(
    geo_type = "State",
    area_type = "01",
    geo_code = "00000",
    qcew_area = "41010000000",
    geography = "Oregon",
    geography_short = "Oregon"
  )
  testthat::local_mocked_bindings(
    qcew_get_geography_lookup = function() lookup,
    .package = "OEDloadR"
  )

  testthat::expect_error(
    OEDloadR:::qcew_select_geographies(c("Oregon", "Not a real area")),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::qcew_match_lookup(
      c("Private", "All"),
      OEDloadR:::qcew_ownership_lookup,
      "ownership_input",
      "qcew_ownership",
      "qcew_ownership_label",
      "Ownership"
    ),
    class = "oed_invalid_input"
  )
})
