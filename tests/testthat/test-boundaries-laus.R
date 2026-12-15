laus_fixture_dir <- function() testthat::test_path("fixtures", "laus")

testthat::test_that("selected LAUS recognizes unadjusted sheets and preserves missing rate rows", {
  testthat::expect_equal(
    OEDloadR:::laus_sheet_is_unadjusted(c("Clatsop County_unadj", "Oregon_adj", "Monthly Not Seas Adj")),
    c(TRUE, FALSE, TRUE)
  )
  raw <- rbind(
    c("Clatsop County", NA_character_, NA_character_, NA_character_),
    c("Unemployment Rate", NA_character_, NA_character_, NA_character_),
    c("Not seasonally adjusted", NA_character_, NA_character_, NA_character_),
    c("Year", "Sep", "Oct", "Nov"),
    c("2025", "4.5", "0", NA_character_)
  )
  metadata <- OEDloadR:::laus_selected_sheet_metadata(raw, "Clatsop County_unadj")
  result <- OEDloadR:::laus_read_selected_matrix(
    raw, "laus.xlsx", "Clatsop County_unadj", metadata
  )
  testthat::expect_equal(result$period, c("Sep-2025", "Oct-2025"))
  testthat::expect_equal(result$value, c(4.5, NA_real_))
})


testthat::test_that("October 2025 LAUS zero sentinels become numeric missing values", {
  data <- tibble::tibble(
    geography = "Clatsop County",
    area_code = "4104000007",
    date = as.Date(c("2025-09-01", "2025-10-01")),
    frequency = "monthly",
    unemployment_rate = c(0, NA_real_),
    labor_force = c(0, 0),
    employed = c(0, 0),
    unemployed = c(0, 0)
  )

  result <- OEDloadR:::laus_mark_missing_sentinels(data)
  testthat::expect_equal(result$labor_force[[1L]], 0)
  testthat::expect_true(all(vapply(
    result[2L, c("unemployment_rate", "labor_force", "employed", "unemployed")],
    function(value) is.numeric(value) && is.na(value),
    logical(1)
  )))
})


testthat::test_that("LAUS parsing helpers cover malformed and alternate layouts", {
  testthat::expect_equal(
    OEDloadR:::oed_clean_names(c("A value", "A value", "", NA)),
    c("a_value", "a_value_1", "blank_1", "blank_2")
  )
  testthat::expect_true(is.na(OEDloadR:::laus_find_header_row(matrix(character(), 0, 0))))
  header <- matrix(c("Period", "Unemp Rate", "Labor Force", "Employed", "Unemployed"), nrow = 1)
  testthat::expect_equal(OEDloadR:::laus_find_header_row(header), 1L)
  testthat::expect_true(is.na(OEDloadR:::laus_find_column("x", "period")))
  testthat::expect_equal(
    OEDloadR:::laus_parse_number(c("4.2(p)", "1,000", "-")),
    c(4.2, 1000, NA)
  )
  testthat::expect_equal(
    OEDloadR:::laus_adjustment_from_text("Annual averages"),
    "annual average"
  )
  testthat::expect_true(is.na(OEDloadR:::laus_adjustment_from_text("unknown")))
  testthat::expect_equal(OEDloadR:::laus_measure_from_text("Civilian labor force"), "labor_force")
  testthat::expect_true(is.na(OEDloadR:::laus_measure_from_text("unknown")))
  testthat::expect_equal(OEDloadR:::laus_geography_from_sheet("Oregon_col"), "Oregon")
  testthat::expect_equal(nrow(OEDloadR:::laus_empty_table()), 0L)
})


testthat::test_that("LAUS selector validation is complete", {
  testthat::expect_setequal(
    OEDloadR:::laus_resolve_adjustments("both"),
    c("seasonally adjusted", "not seasonally adjusted")
  )
  testthat::expect_setequal(OEDloadR:::laus_resolve_frequencies("both"), c("monthly", "annual"))
  testthat::expect_setequal(OEDloadR:::laus_resolve_measures(c("ur", "lf")), c("unemployment_rate", "labor_force"))
  testthat::expect_error(OEDloadR:::laus_resolve_adjustments("bad"), "seasonal_adjustment")
  testthat::expect_error(OEDloadR:::laus_resolve_frequencies("bad"), "frequency")
  testthat::expect_error(OEDloadR:::laus_resolve_measures("bad"), "measures")
  testthat::expect_equal(OEDloadR:::laus_series_prefix("annual average"), "annual")
})


testthat::test_that("LAUS live metadata helpers are deterministic offline", {
  testthat::expect_equal(
    OEDloadR:::oed_absolute_url("//example.org/x", "https://qualityinfo.org/uesti"),
    "https://example.org/x"
  )
  html <- '<input value="/report.xlsx" id="jsGetReportXlsxUrl">'
  testthat::expect_equal(
    OEDloadR:::oed_qualityinfo_hidden_input_value(html, "jsGetReportXlsxUrl"),
    "/report.xlsx"
  )
  testthat::expect_error(OEDloadR:::oed_qualityinfo_hidden_input_value(html, "missing"), "did not expose")
  areas <- tibble::tibble(
    name = c("Oregon", "Multnomah County"),
    code = c("41000000000", "41051000000"),
    name_key = c("oregon", "multnomahcounty")
  )
  config <- list(service_url = "https://example.org/service")
  testthat::expect_equal(
    OEDloadR:::laus_live_resolve_areas(config, c("statewide", "Multnomah"), areas = areas)$name,
    c("Oregon", "Multnomah County")
  )
  testthat::expect_error(
    OEDloadR:::laus_live_resolve_areas(config, "missing", areas = areas),
    "No matching"
  )
  testthat::expect_equal(OEDloadR:::laus_live_years(config, 2020, 2025), list(start = "2020", end = "2025"))
  testthat::expect_error(OEDloadR:::laus_live_years(config, 2020, NULL), "both start_year")
  testthat::expect_error(OEDloadR:::laus_live_years(config, 2025, 2020), "less than")

  cache_dir <- tempfile("laus-metadata-")
  dir.create(cache_dir)
  cache_path <- OEDloadR:::laus_metadata_cache_path(cache_dir, "https://example.org/uesti")
  saveRDS(list(config = config, areas = areas, years = 2020:2025), cache_path)
  cached <- OEDloadR:::laus_load_live_metadata(
    "https://example.org/uesti", cache_dir, offline = TRUE
  )
  testthat::expect_equal(cached$metadata_cache_status, "cached")
  testthat::expect_error(
    OEDloadR:::laus_load_live_metadata(
      "https://example.org/other", cache_dir, offline = TRUE
    ),
    class = "oed_offline_cache_miss"
  )
})


testthat::test_that("LAUS sidecars round-trip and ignore malformed files", {
  directory <- tempfile("laus-sidecar-")
  dir.create(directory)
  workbook <- file.path(directory, "workbook.xlsx")
  file.copy(file.path(laus_fixture_dir(), "laus_all_areas_sa_2000_2026.xlsx"), workbook)
  areas <- utils::read.csv(file.path(laus_fixture_dir(), "laus_area_lookup.csv"))
  OEDloadR:::laus_write_workbook_sidecar(workbook, areas, tibble::tibble(scope = "test"))
  recovered <- OEDloadR:::laus_read_area_sidecars(workbook)
  testthat::expect_equal(nrow(recovered), nrow(areas))
  sidecar <- OEDloadR:::laus_workbook_sidecar_path(workbook)
  writeLines("corrupt", sidecar)
  testthat::expect_null(OEDloadR:::laus_read_area_sidecars(workbook))
})


testthat::test_that("LAUS live catalog exposes metadata and year provenance", {
  areas <- tibble::tibble(
    name = "Oregon", code = "41000000000", name_key = "oregon"
  )
  metadata <- list(
    config = list(report_xlsx_url = "https://example.org/report.xlsx"),
    areas = areas,
    years = 2020:2025,
    metadata_cache_status = "cached"
  )
  testthat::local_mocked_bindings(
    laus_load_live_metadata = function(...) metadata,
    laus_live_available_years = function(config, ...) 2020:2025,
    .package = "OEDloadR"
  )
  plan <- OEDloadR:::laus_live_catalog(
    page_url = "https://example.org/uesti",
    geographies = "Oregon",
    download_dir = tempfile("laus-catalog-"),
    measures = "ur"
  )
  testthat::expect_equal(attr(plan, "years_source"), "live available years")
  testthat::expect_equal(attr(plan, "metadata")$metadata_cache_status, "cached")
})


testthat::test_that("legacy LAUS rows are standardized and deduplicated", {
  legacy <- tibble::tibble(
    workbook = c("a.xlsx", "b.xlsx"),
    sheet = c("Oregon", "Oregon"),
    geography = c("Oregon", "Oregon"),
    area_code = c(41000000000, 41000000000),
    date = as.Date(c("2025-01-01", "2025-01-01")),
    period = c("Jan-2025", "Jan-2025"),
    frequency = c("monthly", "monthly"),
    seasonal_adjustment = c("seasonally adjusted", "seasonally adjusted"),
    unemployment_rate = c(4.2, 4.2),
    labor_force = c(2100000, 2100000),
    employed = c(2011800, 2011800),
    unemployed = c(88200, 88200)
  )
  standardized <- OEDloadR:::laus_standardize_legacy(legacy)
  pivoted <- OEDloadR:::laus_pivot_measures(legacy)
  testthat::expect_type(standardized$area_code, "character")
  testthat::expect_equal(nrow(pivoted), 1L)
  testthat::expect_equal(
    nrow(OEDloadR:::laus_standardize_legacy(OEDloadR:::laus_empty_table())),
    0L
  )
})


testthat::test_that("LAUS compact output excludes future months and requires requested measures", {
  current_month <- as.Date(format(Sys.Date(), "%Y-%m-01"))
  future_month <- seq(current_month, by = "month", length.out = 2L)[[2L]]
  data <- tibble::tibble(
    workbook = "laus.xlsx",
    sheet = "Oregon",
    geography = "Oregon",
    area_code = "41000000000",
    date = c(current_month, future_month),
    period = format(c(current_month, future_month), "%b-%Y"),
    frequency = "monthly",
    seasonal_adjustment = "seasonally adjusted",
    unemployment_rate = c(4.1, NA_real_),
    labor_force = c(2100000, NA_real_),
    unemployed = c(86100, NA_real_),
    employed = c(2013900, NA_real_)
  )
  compact <- OEDloadR:::laus_compact_table(data)
  testthat::expect_equal(nrow(compact), 1L)
  testthat::expect_equal(compact$month, as.integer(format(current_month, "%m")))

  data$employed <- NA_real_
  testthat::expect_error(
    OEDloadR:::laus_compact_table(data),
    class = "oed_laus_missing_measure"
  )
})


testthat::test_that("LAUS page configuration discovery is covered without network", {
  html <- paste0(
    '<html><body><input id="jsGetReportXlsxUrl" ',
    'value="/reports/getReportXlsx">',
    '<input id="jsGetReportXlsxAllAreasUrl" ',
    'value="/reports/getReportXlsxAllAreas"></body></html>'
  )
  response <- httr2::response(
    status_code = 200,
    url = "https://example.org/uesti",
    headers = list(`content-type` = "text/html"),
    body = charToRaw(html)
  )
  testthat::local_mocked_bindings(
    oed_request_perform = function(...) response,
    .package = "OEDloadR"
  )
  config <- OEDloadR:::laus_live_page_config("https://example.org/uesti")
  testthat::expect_equal(config$report_xlsx_url, "https://example.org/reports/getReportXlsx")
  testthat::expect_equal(config$report_xlsx_all_areas_url, "https://example.org/reports/getReportXlsxAllAreas")
  testthat::expect_equal(config$service_url, "https://example.org/lmiservice/service")
})


testthat::test_that("default LAUS planning uses the dedicated all-area endpoint", {
  areas <- tibble::tibble(
    name = c("Oregon", "Portland"),
    code = c("41000000000", "41040000001"),
    name_key = c("oregon", "portland")
  )
  plan <- OEDloadR:::laus_build_request_plan(
    config = list(
      report_xlsx_url = "https://example.org/selected",
      report_xlsx_all_areas_url = "https://example.org/all"
    ),
    areas = areas,
    geographies = NULL,
    start_year = 2020,
    end_year = 2025,
    download_dir = tempfile("laus-all-plan-"),
    measures = c("unemployment_rate", "labor_force", "unemployed", "employed")
  )
  testthat::expect_equal(nrow(plan), 1L)
  testthat::expect_equal(plan$scope, "all_areas")
  testthat::expect_equal(plan$measure, "all")
  testthat::expect_match(plan$download_url, "^https://example.org/all")
  testthat::expect_false(grepl("lf_areacode", plan$download_url, fixed = TRUE))
})


testthat::test_that("LAUS service JSON is parsed through the shared request policy", {
  response <- httr2::response(
    status_code = 200,
    url = "https://example.org/service",
    headers = list(`content-type` = "application/json"),
    body = charToRaw('{"PeriodYear":[{"periodyear":"2025"}]}')
  )
  testthat::local_mocked_bindings(
    oed_request_perform = function(...) response,
    .package = "OEDloadR"
  )
  payload <- OEDloadR:::oed_qualityinfo_service_json("https://example.org/service")
  testthat::expect_equal(as.character(payload$PeriodYear$periodyear), "2025")
})
