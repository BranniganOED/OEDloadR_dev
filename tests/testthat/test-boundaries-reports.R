testthat::test_that("interactive report endpoints tolerate hidden-input attribute order", {
  first <- paste0(
    '<input id="jsGetReportXlsxUrl" type="hidden" ',
    'value="/report?p_p_lifecycle=2&amp;p_p_resource_id=getReportXlsx">'
  )
  second <- paste0(
    '<input value="https://example.org/report?x=1&amp;y=2" ',
    'type="hidden" id="jsGetReportXlsxUrl">'
  )

  testthat::expect_equal(
    OEDloadR:::oed_qualityinfo_hidden_input_value(first, "jsGetReportXlsxUrl"),
    "/report?p_p_lifecycle=2&p_p_resource_id=getReportXlsx"
  )
  testthat::expect_equal(
    OEDloadR:::oed_qualityinfo_hidden_input_value(second, "jsGetReportXlsxUrl"),
    "https://example.org/report?x=1&y=2"
  )
  testthat::expect_error(
    OEDloadR:::oed_qualityinfo_hidden_input_value("<html></html>", "missing"),
    class = "oed_page_drift"
  )
})


testthat::test_that("Industry Profile catalog uses live area and industry metadata", {
  config <- list(
    page_url = "https://example.org/lipro",
    report_xlsx_url = "https://example.org/lipro?resource=xlsx",
    service_url = "https://example.org/service"
  )
  service <- function(url, ...) {
    if (grepl("/geog/areas/", url, fixed = TRUE)) {
      return(list(Geog = data.frame(
        stfips = "41", areatype = "01", area = "000000",
        areaname = "Oregon"
      )))
    }
    list(NaicsCode = data.frame(
      naicscode = c("000000", "540000"),
      naicstitle = c("Total All Industries", "Professional Services")
    ))
  }
  testthat::local_mocked_bindings(
    data_interactive_page_config = function(...) config,
    oed_qualityinfo_service_json = service,
    .package = "OEDloadR"
  )

  plan <- OEDloadR:::data_iprofile_catalog(
    page_url = config$page_url,
    geographies = "Oregon",
    industries = "000000"
  )
  testthat::expect_equal(nrow(plan), 1L)
  testthat::expect_equal(plan$area_code, "4101000000")
  testthat::expect_equal(plan$industry_codes, "000000")
  testthat::expect_equal(plan$category_key, "industry_profile")
  testthat::expect_equal(plan$category, "Industry Profile")
  testthat::expect_equal(plan$request_type, "interactive")
  testthat::expect_match(plan$download_url, "lipArea=4101000000", fixed = TRUE)
  testthat::expect_match(plan$download_url, "lipIndustry=000000", fixed = TRUE)
  testthat::expect_error(
    OEDloadR:::data_iprofile_catalog(
      page_url = config$page_url,
      geographies = "Not Oregon",
      industries = "000000"
    ),
    class = "oed_invalid_input"
  )
})


testthat::test_that("Business List catalog validates and encodes bounded filters", {
  config <- list(
    page_url = "https://example.org/blist",
    report_xlsx_url = "https://example.org/blist?resource=xlsx",
    service_url = "https://example.org/service"
  )
  testthat::local_mocked_bindings(
    data_interactive_page_config = function(...) config,
    .package = "OEDloadR"
  )

  plan <- OEDloadR:::data_business_catalog(
    page_url = config$page_url,
    name = "forest",
    geographies = "Oregon",
    naics = "11",
    ownership = "Private",
    max_rows = 25
  )
  testthat::expect_equal(plan$area_code, "4101000000")
  testthat::expect_equal(plan$ownership_code, "5")
  testthat::expect_equal(plan$max_rows, 25L)
  testthat::expect_match(plan$download_url, "name=forest", fixed = TRUE)
  testthat::expect_match(plan$download_url, "seccode=11", fixed = TRUE)
  testthat::expect_match(plan$download_url, "limit=25", fixed = TRUE)
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, max_rows = 35001),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, naics = "bad"),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, geographies = "Portland"),
    class = "oed_invalid_input"
  )
})


testthat::test_that("Industry Profile matrices use sheet-specific stable schemas", {
  employment <- rbind(
    c("Employment and Wages", rep(NA_character_, 5)),
    rep(NA_character_, 6),
    c("Area", "Year", "Units", "Employment", "Wages", "Avg Annual Wage"),
    rep(NA_character_, 6),
    c("Oregon", "2025", "10", "100", "1000000", "10000"),
    c("Source: QualityInfo", rep(NA_character_, 5))
  )
  wages <- rbind(
    c("SOC Code", "Occupation", "Employment", "10th Percentile", "Avg Hourly", "Avg Annual"),
    c("000000    ", "All Occupations", "100", "20.5", "30.5", "63440"),
    c("Source: QualityInfo", rep(NA_character_, 5))
  )
  occupations <- rbind(
    c(
      "SOC Code", "Occupation", "2024 Employment, This Industry Only",
      "This Occupation's Share of this Industry",
      "This Industry's share of this Occupation"
    ),
    c("111011    ", "Chief Executives", "25", "0.1", "0.2"),
    c("Source: QualityInfo", rep(NA_character_, 4))
  )

  employment_result <- OEDloadR:::iprofile_parse_matrix(
    employment, "profile.xlsx", "Employment and Wages"
  )
  wages_result <- OEDloadR:::iprofile_parse_matrix(
    wages, "profile.xlsx", "Occupational Wages"
  )
  occupations_result <- OEDloadR:::iprofile_parse_matrix(
    occupations, "profile.xlsx", "Occupations of Employment"
  )

  testthat::expect_equal(nrow(employment_result), 1L)
  testthat::expect_type(employment_result$year, "integer")
  testthat::expect_type(employment_result$employment, "double")
  testthat::expect_equal(wages_result$soc_code, "000000")
  testthat::expect_equal(wages_result$avg_hourly, 30.5)
  testthat::expect_equal(occupations_result$employment_year, 2024L)
  testthat::expect_equal(occupations_result$employment, 25)
  testthat::expect_equal(
    unique(occupations_result$source_category_key),
    "industry_profile"
  )
  testthat::expect_equal(
    unique(occupations_result$source_category),
    "Industry Profile"
  )
  testthat::expect_named(
    occupations_result,
    c(
      "source_workbook", "source_path", "source_sheet",
      "source_category_key", "source_category", "source_geography",
      "source_title", "source_url", "source_header_row", "profile_table",
      "soc_code", "occupation", "occupation_share_of_industry_employment",
      "industry_share_of_occupation_employment", "employment", "employment_year"
    )
  )
})


testthat::test_that("Business List matrices exclude notes and expose NAICS", {
  raw <- rbind(
    c("Businesses found: 1", NA_character_, NA_character_, NA_character_),
    c("Trade Name", "Legal Name", "Industry", "Ownership"),
    c(" Example Shop ", " Example LLC ", "445131 - Convenience Retailers", "Private"),
    c("Source: QualityInfo", NA_character_, NA_character_, NA_character_)
  )
  result <- OEDloadR:::business_parse_matrix(
    raw,
    "businesses.xlsx",
    "Businesses by Industry"
  )

  testthat::expect_equal(nrow(result), 1L)
  testthat::expect_equal(result$trade_name, "Example Shop")
  testthat::expect_equal(result$legal_name, "Example LLC")
  testthat::expect_equal(result$naics, "445131")
  testthat::expect_equal(result$industry_title, "Convenience Retailers")
  testthat::expect_equal(result$source_category_key, "business_list")
  testthat::expect_equal(result$source_category, "Business List")
  testthat::expect_error(
    OEDloadR:::business_parse_matrix(
      matrix(c("wrong", "header"), nrow = 1L),
      "businesses.xlsx",
      "Businesses by Industry"
    ),
    class = "oed_schema_drift"
  )
})


testthat::test_that("interactive parsers reject drift and preserve raw mode", {
  testthat::expect_true(is.na(OEDloadR:::data_find_named_header(
    matrix(character(), nrow = 0L, ncol = 0L),
    "header"
  )))
  testthat::expect_equal(
    nrow(OEDloadR:::data_table_from_header(matrix("Header"), 1L)),
    0L
  )
  testthat::expect_equal(
    ncol(OEDloadR:::data_table_from_header(matrix(NA_character_), 1L)),
    0L
  )

  raw_profile <- OEDloadR:::iprofile_parse_matrix(
    matrix(c("a", "b"), nrow = 1L),
    "profile.xlsx",
    "Employment and Wages",
    clean = FALSE
  )
  raw_business <- OEDloadR:::business_parse_matrix(
    matrix(c("a", "b"), nrow = 1L),
    "businesses.xlsx",
    "Businesses by Industry",
    clean = FALSE
  )
  testthat::expect_named(raw_profile, c(
    "source_workbook", "source_path", "source_sheet", "source_category_key",
    "source_category", "source_geography", "source_title", "source_url",
    "source_header_row", "col_1", "col_2"
  ))
  testthat::expect_named(raw_business, names(raw_profile))

  testthat::expect_error(
    OEDloadR:::iprofile_parse_matrix(matrix("x"), "profile.xlsx", "New Sheet"),
    class = "oed_schema_drift"
  )
  testthat::expect_error(
    OEDloadR:::iprofile_parse_matrix(
      matrix(c("Area", "Year"), nrow = 1L),
      "profile.xlsx",
      "Employment and Wages"
    ),
    class = "oed_schema_drift"
  )
  ambiguous_employment <- rbind(
    c("SOC Code", "Occupation", "2024 Employment", "2025 Employment", "Share of This Industry"),
    c("111011", "Chief Executives", "20", "25", "0.1")
  )
  testthat::expect_error(
    OEDloadR:::iprofile_parse_matrix(
      ambiguous_employment,
      "profile.xlsx",
      "Occupations of Employment"
    ),
    class = "oed_schema_drift"
  )
  missing_legal_name <- rbind(
    c("Trade Name", "Industry", "Ownership"),
    c("Example", "11 - Agriculture", "Private")
  )
  testthat::expect_error(
    OEDloadR:::business_parse_matrix(
      missing_legal_name,
      "businesses.xlsx",
      "Businesses by Industry"
    ),
    class = "oed_schema_drift"
  )
})


testthat::test_that("interactive metadata and filter validation detect drift", {
  config <- list(
    page_url = "https://example.org/page",
    report_xlsx_url = "https://example.org/report",
    service_url = "https://example.org/service"
  )
  testthat::local_mocked_bindings(
    oed_qualityinfo_service_json = function(...) list(Geog = data.frame(unexpected = "x")),
    .package = "OEDloadR"
  )
  testthat::expect_error(
    OEDloadR:::data_iprofile_areas(config),
    class = "oed_service_schema_drift"
  )

  testthat::local_mocked_bindings(
    oed_qualityinfo_service_json = function(...) list(NaicsCode = data.frame(unexpected = "x")),
    .package = "OEDloadR"
  )
  area <- tibble::tibble(stfips = "41", area_type = "01", area = "000000")
  testthat::expect_error(
    OEDloadR:::data_iprofile_industries(config, area),
    class = "oed_service_schema_drift"
  )

  testthat::expect_error(
    OEDloadR:::data_business_areas(character()),
    class = "oed_invalid_input"
  )
  named_area <- OEDloadR:::data_business_areas(c(Portland = "4107000000"))
  testthat::expect_equal(named_area$geography, "Portland")

  testthat::local_mocked_bindings(
    data_interactive_page_config = function(...) config,
    .package = "OEDloadR"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, name = c("a", "b")),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(
      config$page_url,
      ownership = c("Private", "Federal")
    ),
    class = "oed_invalid_input"
  )
  industry_plan <- OEDloadR:::data_business_catalog(
    config$page_url,
    geographies = c(Portland = "4107000000"),
    naics = "541",
    max_rows = 5L
  )
  testthat::expect_match(industry_plan$download_url, "indcode=541", fixed = TRUE)
  testthat::expect_match(industry_plan$download_url, "seccode=&", fixed = TRUE)
})


testthat::test_that("interactive page and JSON contracts are explicit", {
  page <- httr2::response(
    status_code = 200,
    url = "https://example.org/lipro",
    body = charToRaw(paste0(
      '<input id="jsGetReportXlsxUrl" ',
      'value="/report?x=1&amp;y=2">'
    ))
  )
  testthat::local_mocked_bindings(
    oed_request_perform = function(...) page,
    .package = "OEDloadR"
  )
  config <- OEDloadR:::data_interactive_page_config("https://example.org/lipro")
  testthat::expect_equal(config$service_url, "https://example.org/lmiservice/service")
  testthat::expect_equal(config$report_xlsx_url, "https://example.org/report?x=1&y=2")

  invalid_json <- httr2::response(
    status_code = 200,
    url = "https://example.org/service",
    body = charToRaw("not-json")
  )
  testthat::local_mocked_bindings(
    oed_request_perform = function(...) invalid_json,
    .package = "OEDloadR"
  )
  testthat::expect_error(
    OEDloadR:::oed_qualityinfo_service_json("https://example.org/service"),
    class = "oed_service_schema_drift"
  )
})
