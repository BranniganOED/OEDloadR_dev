testthat::test_that("the public API is clean-break and consistently named", {
  exports <- getNamespaceExports("OEDloadR")
  testthat::expect_true(all(c(
    "oed_data", "oed_industry_profiles", "oed_businesses", "oed_laus",
    "oed_ces", "oed_qcew", "oed_ces_options", "oed_plan",
    "oed_diagnostics", "oed_failures", "oed_source_metadata"
  ) %in% exports))
  testthat::expect_false(any(c(
    "OED_Data", "OED_IProfile", "OED_Businesses", "OED_LAUS_Table",
    "OED_QCEW_Table", "OED_CES_Table", "OED_Diagnostics", "OED_Failures"
  ) %in% exports))
})

testthat::test_that("canonical requests reject contradictory and overlapping policy", {
  request <- OEDloadR:::new_oed_request(
    "data",
    destination = tempfile("request-"),
    refresh = "never",
    max_downloads = 2L
  )
  testthat::expect_s3_class(request, "oed_request")
  testthat::expect_identical(request$refresh, "never")
  testthat::expect_error(
    OEDloadR:::new_oed_request("data", refresh = "always", offline = TRUE),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::new_oed_request("data", max_downloads = -1),
    class = "oed_invalid_input"
  )
})

testthat::test_that("plans enforce legal state transitions", {
  plan <- OEDloadR:::new_oed_plan(
    tibble::tibble(
      download_url = "https://example.test/workbook.xlsx",
      destination_path = tempfile(fileext = ".xlsx")
    ),
    "test"
  )
  plan <- OEDloadR:::oed_transition(plan, 1L, "downloading")
  plan <- OEDloadR:::oed_transition(plan, 1L, "downloaded")
  plan <- OEDloadR:::oed_transition(plan, 1L, "parsing")
  plan <- OEDloadR:::oed_transition(plan, 1L, "parsed")
  testthat::expect_identical(plan$status, "parsed")
  testthat::expect_error(
    OEDloadR:::oed_transition(plan, 1L, "downloading"),
    class = "oed_invalid_transition"
  )
})

testthat::test_that("one source specification runs the complete shared lifecycle", {
  fixture <- testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
  destination <- tempfile("shared-lifecycle-")
  dir.create(destination)
  target <- file.path(destination, "fixture.xlsx")
  request <- OEDloadR:::new_oed_request(
    "mock",
    destination = destination,
    max_downloads = 1L
  )
  source <- OEDloadR:::new_oed_source(
    id = "mock",
    dataset = "Data",
    discover = function(request) tibble::tibble(
      item = "fixture",
      download_url = "https://example.test/fixture.xlsx",
      destination_path = target,
      parameters = list(list(fixture = fixture))
    ),
    fetch = function(row, session, request) {
      file.copy(row$parameters[[1L]]$fixture, row$destination_path[[1L]])
      row$destination_path[[1L]]
    },
    parse = function(path, parameters, request, plan_row) {
      tibble::tibble(path = path, bytes = file.info(path)$size)
    }
  )
  result <- OEDloadR:::oed_load(source, request)
  testthat::expect_s3_class(result, "oed_result")
  testthat::expect_identical(OEDloadR::oed_plan(result)$status, "parsed")
  testthat::expect_equal(OEDloadR::oed_diagnostics(result)$files_downloaded, 1L)
  testthat::expect_equal(nrow(OEDloadR::oed_failures(result)), 0L)
})

testthat::test_that("local Data, LAUS, and QCEW use the shared result contract", {
  qcew <- testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
  laus <- testthat::test_path("fixtures", "laus", "laus_all_areas_sa_2000_2026.xlsx")
  results <- list(
    data = oed_data(paths = qcew, destination = tempfile("data-")),
    laus = oed_laus(paths = laus, years = 2025, throttle = 0, destination = tempfile("laus-")),
    qcew = oed_qcew(paths = qcew, destination = tempfile("qcew-"))
  )
  for (result in results) {
    testthat::expect_s3_class(result, "oed_result")
    testthat::expect_gt(nrow(result), 0L)
    testthat::expect_identical(oed_plan(result)$status, "parsed")
    testthat::expect_equal(nrow(oed_failures(result)), 0L)
  }
})
