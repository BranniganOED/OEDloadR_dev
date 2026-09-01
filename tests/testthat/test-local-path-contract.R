local_qcew_path <- function() {
  testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")
}

local_laus_path <- function() {
  testthat::test_path("fixtures", "laus", "laus_all_areas_sa_2000_2026.xlsx")
}

testthat::test_that("every Paths preview has one inspectable local-plan contract", {
  previews <- list(
    data = OED_Data(Paths = local_qcew_path(), PreviewOnly = TRUE),
    profile = OED_IProfile(Paths = local_qcew_path(), PreviewOnly = TRUE),
    businesses = OED_Businesses(Paths = local_qcew_path(), PreviewOnly = TRUE),
    qcew = OED_QCEW_Table(Paths = local_qcew_path(), PreviewOnly = TRUE),
    laus = OED_LAUS_Table(Paths = local_laus_path(), PreviewOnly = TRUE)
  )

  for (preview in previews) {
    testthat::expect_named(
      preview,
      c(
        "command", "path", "exists", "valid_workbook",
        "destination_path", "download_url", "download_status", "request_id",
        "planned_at", "completed_at", "cache_reason"
      )
    )
    testthat::expect_true(preview$exists)
    testthat::expect_true(preview$valid_workbook)
    testthat::expect_identical(preview$download_status, "cached")
  }

  missing <- OED_Data(
    Paths = tempfile(fileext = ".xlsx"),
    PreviewOnly = TRUE
  )
  testthat::expect_false(missing$exists)
  testthat::expect_false(missing$valid_workbook)
  testthat::expect_identical(missing$download_status, "missing")
})

testthat::test_that("Paths Read false is parse-free and carries diagnostics", {
  loaders <- list(OED_Data, OED_IProfile, OED_Businesses)

  for (loader in loaders) {
    result <- loader(Paths = local_qcew_path(), Read = FALSE)
    diagnostics <- OED_Diagnostics(result)

    testthat::expect_identical(result$download_status, "cached")
    testthat::expect_equal(diagnostics$files_requested, 1L)
    testthat::expect_equal(diagnostics$files_reused, 1L)
    testthat::expect_equal(nrow(OED_Failures(result)), 0L)
  }
})

testthat::test_that("parsed local results carry the shared diagnostics contract", {
  generic <- OED_Data(Paths = local_qcew_path())
  qcew <- OED_QCEW_Table(
    Paths = local_qcew_path(),
    ReportNAICSAvailability = FALSE
  )
  laus <- OED_LAUS_Table(Paths = local_laus_path())

  for (result in list(generic, qcew, laus)) {
    diagnostics <- OED_Diagnostics(result)
    testthat::expect_s3_class(diagnostics, "oed_diagnostics")
    testthat::expect_equal(diagnostics$files_requested, 1L)
    testthat::expect_equal(diagnostics$files_reused, 1L)
    testthat::expect_equal(diagnostics$files_failed, 0L)
    testthat::expect_equal(nrow(OED_Failures(result)), 0L)
  }
})

testthat::test_that("empty Paths fail with an actionable typed condition", {
  testthat::expect_error(
    OED_Data(Paths = character(), PreviewOnly = TRUE),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OED_QCEW_Table(Paths = NA_character_, PreviewOnly = TRUE),
    class = "oed_invalid_input"
  )
})

testthat::test_that("LAUS Paths honors year bounds and requested-series completeness", {
  bounded <- OED_LAUS_Table(
    Paths = local_laus_path(),
    StartYear = 2025,
    EndYear = 2025
  )
  testthat::expect_equal(unique(bounded$year), 2025L)
  testthat::expect_equal(nrow(bounded), 46L * 12L)
  testthat::expect_equal(
    nrow(bounded[bounded$month == 10L, , drop = FALSE]),
    46L
  )

  testthat::expect_error(
    OED_LAUS_Table(Paths = local_laus_path(), StartYear = 2025),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OED_LAUS_Table(
      Paths = local_laus_path(),
      SeasonalAdjustment = "both"
    ),
    class = "oed_laus_missing_series"
  )
})
