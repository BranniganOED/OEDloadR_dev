testthat::test_that("QualityInfo catalog aliases resolve", {
  testthat::expect_equal(
    OEDloadR:::data_resolve_categories("industry projections"),
    "industry_projections"
  )
  testthat::expect_equal(
    OEDloadR:::data_resolve_geographies("statewide"),
    "Oregon"
  )
  wage <- OEDloadR:::oed_data_catalog() |>
    dplyr::filter(
      .data$category_key == "occupational_wage_information",
      .data$geography == "Oregon"
    )
  testthat::expect_equal(
    wage$file_title,
    "Oregon Occupational Wage Information"
  )
})

testthat::test_that("QualityInfo filenames are safe on Windows", {
  filename <- OEDloadR:::oed_workbook_filename("Portland: Metro / 2026")

  testthat::expect_false(grepl("[\\\\/:*?\"<>|]", filename))
  testthat::expect_true(grepl("\\.xlsx$", filename))
})

testthat::test_that("QCEW period and NAICS filters are predictable", {
  periods <- OEDloadR:::qcew_resolve_periods("quarterly")
  testthat::expect_length(periods, 4)
  testthat::expect_true(all(vapply(periods, function(x) x$label, character(1)) %in%
    c("1st Quarter", "2nd Quarter", "3rd Quarter", "4th Quarter")))

  data <- tibble::tibble(
    naics = c("54", "5413", "11"),
    value = 1:3
  )
  exact <- OEDloadR:::qcew_filter_naics(data, "54", "exact")
  prefix <- OEDloadR:::qcew_filter_naics(data, "54", "prefix")

  testthat::expect_equal(exact$value, 1)
  testthat::expect_equal(prefix$value, c(1, 2))
})

testthat::test_that("QCEW recognizes both data and no-data workbook headers", {
  header <- matrix(
    c("NAICS", "Industry", "Ownership", "Units", "Employment", "Wages"),
    nrow = 1
  )
  no_data_header <- matrix(
    c(
      "NAICS",
      "No Summary Data available for search options provided.",
      "Ownership",
      "Units",
      "Employment",
      "Wages"
    ),
    nrow = 1
  )

  testthat::expect_equal(OEDloadR:::qcew_find_header_row(header), 1L)
  testthat::expect_equal(OEDloadR:::qcew_find_header_row(no_data_header), 1L)
})

testthat::test_that("LAUS dates are normalized", {
  parsed <- OEDloadR:::laus_parse_date(c("Jan-2026", "2025", ""))

  testthat::expect_equal(parsed[[1]], as.Date("2026-01-01"))
  testthat::expect_equal(parsed[[2]], as.Date("2025-01-01"))
  testthat::expect_true(is.na(parsed[[3]]))
})

testthat::test_that("LAUS request plans use the selected-area endpoint", {
  fixture_dir <- testthat::test_path("fixtures", "laus")
  areas <- utils::read.csv(
    file.path(fixture_dir, "laus_area_lookup.csv"),
    stringsAsFactors = FALSE
  )
  config <- list(
    report_xlsx_url = "https://example.org/getReportXlsx"
  )

  plan <- OEDloadR:::laus_build_request_plan(
    config = config,
    areas = areas,
    start_year = 2000,
    end_year = 2026,
    download_dir = tempfile("laus-plan-")
  )

  testthat::expect_equal(nrow(plan), 4)
  testthat::expect_true(all(plan$scope == "selected_areas"))
  testthat::expect_setequal(
    plan$measure_code,
    c("unemprate", "laborforce", "emplab", "unemp")
  )
  testthat::expect_true(all(plan$adjustment_code == "1"))
  testthat::expect_true(all(grepl("getReportXlsx", plan$download_url)))
  testthat::expect_true(all(grepl("lf_areanames|lf_areacode", plan$download_url)))
  testthat::expect_equal(length(unique(plan$cache_key)), 4)
  testthat::expect_true(all(plan$start_year == 2000 & plan$end_year == 2026))
  testthat::expect_true(all(nchar(basename(plan$destination_path), type = "bytes") <= 120L))
  testthat::expect_true(all(nchar(plan$file_title) > nchar(basename(plan$destination_path))))

  both <- OEDloadR:::laus_build_request_plan(
    config = config,
    areas = areas,
    start_year = 2000,
    end_year = 2026,
    download_dir = tempfile("laus-plan-both-"),
    seasonal_adjustment = "both",
    measures = "ur"
  )
  testthat::expect_equal(nrow(both), 2)
  testthat::expect_setequal(both$adjustment_code, c("0", "1"))
})

testthat::test_that("conflicting overlapping LAUS observations are rejected", {
  data <- tibble::tibble(
    workbook = c("old.xlsx", "new.xlsx"),
    sheet = c("Monthly", "Monthly"),
    geography = c("Oregon", "Oregon"),
    area_code = c("41000000000", "41000000000"),
    date = as.Date(c("2026-01-01", "2026-01-01")),
    period = c("Jan-2026", "Jan-2026"),
    frequency = c("monthly", "monthly"),
    seasonal_adjustment = c("seasonally adjusted", "seasonally adjusted"),
    measure = c("unemployment_rate", "unemployment_rate"),
    value = c(4.1, 4.2)
  )

  testthat::expect_error(
    OEDloadR:::laus_pivot_measures(data),
    class = "oed_laus_conflict"
  )
})

testthat::test_that("the versioned data fallback survives release-year title updates", {
  catalog <- OEDloadR:::oed_data_catalog()
  target <- catalog[catalog$geography == "Oregon" &
    catalog$category_key == "industry_projections", , drop = FALSE]
  links <- tibble::tibble(
    download_url = "https://example.org/Oregon-Industry-Employment-Projections-2025-2035.xlsx",
    data_link_label = "Oregon Industry Employment Projections 2025-2035"
  )

  matched <- OEDloadR:::data_match_catalog_links(target, links)
  testthat::expect_equal(matched$download_url, links$download_url)
  testthat::expect_equal(matched$catalog_match, "release-family")
  testthat::expect_equal(matched$fallback_registry_version, "2026-08-07")
})

testthat::test_that("data listing remains discoverable", {
  catalog <- oed_catalog()

  testthat::expect_s3_class(catalog, "data.frame")
  testthat::expect_true(all(c("category", "geography", "file_title") %in% names(catalog)))
  testthat::expect_true(any(catalog$geography == "Oregon"))
})

testthat::test_that("industry projections use a stable year-aware schema", {
  raw <- rbind(
    c("Oregon Industry Employment Projections, 2024-2034", NA, NA, NA, NA),
    rep(NA_character_, 5),
    c(NA, "2024", "2034", "Change", "% Change"),
    c("Total employment", "2,196,000", "2,336,600", "140,600", "6.4%"),
    c("        Construction", "115800", "127400", "11600", "10.0%"),
    c("Source: QualityInfo", NA, NA, NA, NA)
  )
  meta <- tibble::tibble(
    category_key = "industry_projections",
    category = "Industry Employment Projections",
    geography = "Oregon",
    file_title = "Oregon Industry Employment Projections 2024-2034",
    download_url = "https://example.org/projections.xlsx"
  )
  result <- OEDloadR:::data_projection_parse_matrix(
    raw, "projections.xlsx", "Oregon", meta
  )

  testthat::expect_equal(nrow(result), 2L)
  testthat::expect_equal(result$base_year, c(2024L, 2024L))
  testthat::expect_equal(result$projection_year, c(2034L, 2034L))
  testthat::expect_equal(result$base_year_employment, c(2196000, 115800))
  testthat::expect_equal(result$projected_year_employment, c(2336600, 127400))
  testthat::expect_equal(result$percent_change, c(6.4, 10))
  testthat::expect_equal(result$industry_level, c(0L, 2L))
  testthat::expect_equal(result$source_geography, rep("Oregon", 2L))
  testthat::expect_error(
    OEDloadR:::data_projection_parse_matrix(
      matrix(c("Industry", "Employment"), nrow = 1L),
      "projections.xlsx", "Oregon"
    ),
    class = "oed_schema_drift"
  )
})

testthat::test_that("occupational wages use stable year and wage fields", {
  header <- c(
    "Row", "SOC Level", "Occupation Code", "Occupation Title",
    "2025 Employment", "Employment RSE", "10th Percentile", "25th Percentile",
    "50th Percentile (Median)", "75th Percentile", "90th Percentile",
    "Mean (Average)", "2026 Annual Mean (Average)", "Mean Wage RSE"
  )
  raw <- rbind(
    c("2026 Oregon Wage Information", rep(NA_character_, 13)),
    rep(NA_character_, 14),
    header,
    c("1", "1", "00-0000", "Total, All Occupations", "1000", "0.1",
      "10", "20", "30", "40", "50", "31", "64480", "0.2"),
    c("Source", rep(NA_character_, 13))
  )
  meta <- tibble::tibble(
    category_key = "occupational_wage_information",
    geography = "Oregon",
    category = "Occupational Wage Information",
    file_title = "Oregon Occupational Wage Information",
    download_url = "https://example.org/wages.xlsx"
  )
  result <- OEDloadR:::data_wage_parse_matrix(raw, "wages.xlsx", "Oregon", meta)

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$wage_table, "selected_geography")
  testthat::expect_equal(result$area_name, "Oregon")
  testthat::expect_equal(result$employment_year, 2025L)
  testthat::expect_equal(result$employment, 1000)
  testthat::expect_equal(result$median_hourly_wage, 30)
  testthat::expect_equal(result$annual_mean_year, 2026L)
  testthat::expect_equal(result$annual_mean_wage, 64480)

  all_areas_header <- append(header, "Area Name", after = 1L)
  all_areas_row <- append(raw[4L, ], "Portland-Metro", after = 1L)
  all_areas <- rbind(all_areas_header, all_areas_row)
  all_result <- OEDloadR:::data_wage_parse_matrix(
    all_areas, "wages.xlsx", "All Areas", meta
  )
  testthat::expect_equal(all_result$wage_table, "all_areas")
  testthat::expect_equal(all_result$area_name, "Portland-Metro")

  testthat::expect_error(
    OEDloadR:::data_wage_parse_matrix(matrix("wrong"), "wages.xlsx", "Oregon"),
    class = "oed_schema_drift"
  )
})

testthat::test_that("QualityInfo URLs encode spaces", {
  href <- paste0(
    "/documents/20118/37537/",
    "Portland Tri-County Industry Projections 2024-2034/",
    "8dd44f95-dd35-5255-0e17-86b562938864?version=1.0"
  )

  url <- OEDloadR:::oed_absolute_url(
    href,
    "https://www.qualityinfo.org/data"
  )

  expected <- paste0(
    "https://www.qualityinfo.org/documents/20118/37537/",
    "Portland%20Tri-County%20Industry%20Projections%202024-2034/",
    "8dd44f95-dd35-5255-0e17-86b562938864?version=1.0"
  )

  testthat::expect_equal(url, expected)
  testthat::expect_false(grepl(" ", url, fixed = TRUE))
})
