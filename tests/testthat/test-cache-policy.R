testthat::test_that("cache root follows option, environment, then working directory", {
  configured <- tempfile("configured-root-")
  withr::local_options(OEDloadR.data_dir = configured)
  testthat::expect_equal(OEDloadR:::oed_data_root(), normalizePath(configured, mustWork = FALSE))
  testthat::expect_equal(OEDloadR:::oed_cache_dir("QCEW"), file.path(normalizePath(configured, mustWork = FALSE), "QCEW"))
  testthat::expect_equal(OEDloadR:::oed_cache_dir("CES"), file.path(normalizePath(configured, mustWork = FALSE), "CES"))
  explicit <- tempfile("explicit-")
  testthat::expect_identical(OEDloadR:::oed_cache_dir("Data", explicit), explicit)
})

testthat::test_that("cache decisions use one refresh vocabulary", {
  fixture <- testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
  testthat::expect_identical(
    OEDloadR:::oed_cache_decision(fixture, refresh = "never", max_age = 30)$status,
    "cached"
  )
  always <- OEDloadR:::oed_cache_decision(fixture, refresh = "always", max_age = 30)
  testthat::expect_identical(always$status, "stale")
  testthat::expect_identical(always$reason, "refresh_always")
  missing <- OEDloadR:::oed_cache_decision(tempfile(fileext = ".xlsx"), max_age = 30)
  testthat::expect_identical(missing$status, "planned")
})

testthat::test_that("source specifications own default cache clocks", {
  testthat::expect_equal(OEDloadR:::data_source()$default_max_age, 30)
  testthat::expect_equal(OEDloadR:::iprofile_source()$default_max_age, 30)
  testthat::expect_equal(OEDloadR:::business_source()$default_max_age, 30)
  testthat::expect_equal(OEDloadR:::laus_source()$default_max_age, 1)
  testthat::expect_equal(OEDloadR:::ces_source()$default_max_age, 1)
  testthat::expect_equal(OEDloadR:::qcew_source()$default_max_age, 7)
})

testthat::test_that("QCEW retains row-specific current and historical cache clocks", {
  testthat::local_mocked_bindings(
    qcew_resolve_years = function(years, periods) c(2025L, 2024L),
    qcew_resolve_periods = function(periods) list(
      list(value = "00", label = "Annual")
    ),
    qcew_select_geographies = function(geographies) tibble::tibble(
      geo_type = "State", area_type = "01", geo_code = "00000",
      qcew_area = "41010000000", geography = "Oregon", geography_short = "Oregon"
    ),
    .package = "OEDloadR"
  )
  request <- OEDloadR:::new_oed_request(
    source = "qcew",
    filters = list(
      years = "all", periods = "Annual", geographies = "Oregon",
      naics = NULL, naics_match = "exact", ownership = "All Ownerships",
      report_type = "All Industries", industry_level = "Total, all industries",
      industry_supersector = "0000", industry_sector = "00", industry = "0000"
    ),
    destination = tempfile("qcew-cache-")
  )
  plan <- OEDloadR:::qcew_discover(request)
  testthat::expect_equal(plan$cache_max_age, c(7, 90))
})

testthat::test_that("download limits reject ambiguous values", {
  testthat::expect_equal(OEDloadR:::oed_validate_download_limit(0), 0)
  testthat::expect_equal(OEDloadR:::oed_validate_download_limit(Inf), Inf)
  for (value in list(-1, 1.5, NA_real_, numeric())) {
    testthat::expect_error(OEDloadR:::oed_validate_download_limit(value), class = "oed_invalid_input")
  }
})
