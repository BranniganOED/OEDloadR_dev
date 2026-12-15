ces_fixture <- function() {
  testthat::test_path("fixtures", "ces", "ces_oregon.xlsx")
}

testthat::test_that("CES local mode preserves the canonical annual schema", {
  result <- oed_ces(paths = ces_fixture(), type = "annual")
  testthat::expect_s3_class(result, "oed_ces")
  testthat::expect_named(result, c(
    "geography", "geo_type", "area_type", "geo_code", "ces_area",
    "table_type", "sheet", "series", "date", "employment"
  ))
  testthat::expect_equal(nrow(result), 2475L)
  testthat::expect_equal(unique(result$geography), "Oregon")
  testthat::expect_equal(unique(result$ces_area), "4101000000")
  testthat::expect_equal(range(result$date), as.Date(c("2001-01-01", "2025-01-01")))
  testthat::expect_type(result$employment, "double")
  testthat::expect_equal(nrow(oed_failures(result)), 0L)
})

testthat::test_that("CES monthly headers determine dates without phantom columns", {
  result <- oed_ces(paths = ces_fixture(), type = "seasonally adjusted")
  testthat::expect_equal(min(result$date), as.Date("2001-01-01"))
  testthat::expect_equal(max(result$date), as.Date("2026-12-01"))
  testthat::expect_false(as.Date("2027-01-01") %in% result$date)
  testthat::expect_equal(unique(result$table_type), "seasonally adjusted")
  testthat::expect_equal(unique(result$sheet), "Seasonally Adjusted")
})

testthat::test_that("CES not-seasonally-adjusted data use the requested sheet", {
  result <- oed_ces(paths = ces_fixture(), type = "not seasonally adjusted")
  testthat::expect_equal(unique(result$table_type), "not seasonally adjusted")
  testthat::expect_equal(unique(result$sheet), "Not Seasonally Adjusted")
  testthat::expect_true(any(!is.na(result$employment)))
})

testthat::test_that("CES discovery produces canonical bounded plans", {
  request <- OEDloadR:::new_oed_request(
    source = "ces",
    filters = list(
      type = "annual",
      geographies = c("Baker County", "4101000000"),
      page_url = "https://example.org/ceest"
    ),
    destination = tempfile("ces-plan-")
  )
  plan <- OEDloadR:::new_oed_plan(OEDloadR:::ces_discover(request), "ces")
  testthat::expect_equal(plan$geography, c("Baker", "Oregon"))
  testthat::expect_equal(plan$ces_area, c("4104000001", "4101000000"))
  testthat::expect_true(all(plan$source == "ces"))
  testthat::expect_true(all(nchar(basename(plan$destination_path), type = "bytes") <= 120L))
})

testthat::test_that("CES portlet discovery has an explicit fallback", {
  response <- httr2::response(
    status_code = 200,
    body = charToRaw("<div>QiDatatoolCes_INSTANCE_Current123</div>")
  )
  fallback_spec <- OEDloadR:::ces_portlet_fallback()
  live <- OEDloadR:::oed_discover_portlet_id(
    response,
    pattern = "QiDatatoolCes_INSTANCE_[A-Za-z0-9]+",
    fallback_id = fallback_spec$id,
    fallback_registry_version = fallback_spec$registry_version
  )
  fallback <- OEDloadR:::oed_discover_portlet_id(
    pattern = "QiDatatoolCes_INSTANCE_[A-Za-z0-9]+",
    fallback_id = fallback_spec$id,
    fallback_registry_version = fallback_spec$registry_version
  )
  testthat::expect_identical(live[[1L]], "QiDatatoolCes_INSTANCE_Current123")
  testthat::expect_equal(attr(live, "discovery"), "live-page")
  testthat::expect_equal(attr(fallback, "discovery"), "versioned-fallback")
  testthat::expect_equal(attr(fallback, "fallback_registry_version"), "2026-09-02")
})

testthat::test_that("CES options and invalid geographies are explicit", {
  options <- oed_ces_options()
  testthat::expect_equal(nrow(options$geographies), 45L)
  testthat::expect_equal(
    options$types$type,
    c("annual", "seasonally adjusted", "not seasonally adjusted")
  )
  testthat::expect_error(
    oed_ces(geographies = "Nowhere", preview = TRUE),
    class = "oed_invalid_input"
  )
})

testthat::test_that("CES local previews use the shared plan contract", {
  plan <- oed_ces(paths = ces_fixture(), preview = TRUE)
  testthat::expect_s3_class(plan, "data.frame")
  testthat::expect_identical(plan$source, "ces")
  testthat::expect_identical(plan$status, "cached")
  testthat::expect_true(plan$cache_valid)
})
