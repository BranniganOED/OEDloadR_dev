laus_fixture_dir <- function() testthat::test_path("fixtures", "laus")
qcew_fixture_path <- function() testthat::test_path(
  "fixtures", "qcew", "qcew_oregon_2025_annual.xlsx"
)

testthat::test_that("generic cleaning and catalog helpers cover boundary inputs", {
  testthat::expect_equal(
    OEDloadR:::data_clean_names(c("A value", "A value", "", NA)),
    c("a_value", "a_value_1", "blank_1", "blank_2")
  )
  testthat::expect_equal(
    OEDloadR:::data_html_decode("A&amp;B&nbsp;&#39;x&#39;"),
    "A&B 'x'"
  )
  testthat::expect_equal(
    OEDloadR:::data_title_family_key("Oregon projections 2024-2034.xlsx"),
    "oregonprojections"
  )
  testthat::expect_error(
    OEDloadR:::data_resolve_categories("not a category"),
    "No matching OED_Data category"
  )
  testthat::expect_error(
    OEDloadR:::data_resolve_geographies("not a geography"),
    "No matching OED_Data geography"
  )
  catalog <- OEDloadR:::oed_data_catalog()
  testthat::expect_error(
    OEDloadR:::data_select_catalog(catalog, "industry projections", "Clackamas"),
    "No OED_Data files"
  )
  testthat::expect_true(all(c(
    "file_title_family_key", "fallback_registry_version"
  ) %in% names(catalog)))

  html <- paste0(
    '<a href="/files/a.xlsx"><strong>A &amp; B</strong></a>',
    '<a href="https://example.org/b.xlsx">B</a>'
  )
  links <- OEDloadR:::data_extract_links(html, "https://example.org/data")
  testthat::expect_equal(nrow(links), 2L)
  testthat::expect_equal(links$data_link_label[[1L]], "A & B")
  testthat::expect_equal(
    nrow(OEDloadR:::data_extract_links("<p>none</p>", "https://example.org")),
    0L
  )
  testthat::expect_equal(
    OEDloadR:::data_url_absolute("//cdn.example.org/a.xlsx", "https://example.org/data"),
    "https://cdn.example.org/a.xlsx"
  )
  testthat::expect_equal(
    OEDloadR:::data_url_absolute("relative.xlsx", "https://example.org/data"),
    "https://example.org/relative.xlsx"
  )
})

testthat::test_that("generic number, header, and metadata helpers are explicit", {
  empty <- matrix(character(), nrow = 0, ncol = 0)
  sparse <- matrix(c("title", "", "A", "B"), nrow = 2, byrow = TRUE)
  testthat::expect_equal(OEDloadR:::data_find_header_row(empty), 1L)
  testthat::expect_equal(OEDloadR:::data_find_header_row(sparse), 2L)
  testthat::expect_equal(
    OEDloadR:::data_parse_number(c("$1,200", "(42)", "(c)", "--", "-s-")),
    c(1200, -42, NA, NA, NA)
  )
  testthat::expect_equal(
    OEDloadR:::data_maybe_parse_number(c("1", "2", "x"), "employment", threshold = .6),
    c(1, 2, NA)
  )
  testthat::expect_identical(
    OEDloadR:::data_maybe_parse_number(c("1", "x"), "label", threshold = .9),
    c("1", "x")
  )
  meta <- tibble::tibble(category_key = "qcew", category = "QCEW")
  enriched <- OEDloadR:::data_add_metadata(
    tibble::tibble(value = 1), "example.xlsx", "Sheet1", meta, 3L
  )
  testthat::expect_equal(enriched$source_category, "QCEW")
  testthat::expect_true(is.na(OEDloadR:::data_meta_value(meta, "missing")))
})

testthat::test_that("qualified wage bounds bind as numeric without losing semantics", {
  advanced <- c("NA", "Over $239,200", "128286", NA_character_)
  ordinary <- c("100422", "127358", "46155", NA_character_)

  advanced_value <- OEDloadR:::data_maybe_parse_number(
    advanced,
    "2025_annual_median_wage"
  )
  ordinary_value <- OEDloadR:::data_maybe_parse_number(
    ordinary,
    "2025_annual_median_wage"
  )
  qualifier <- OEDloadR:::data_number_qualifier(advanced)

  testthat::expect_type(advanced_value, "double")
  testthat::expect_type(ordinary_value, "double")
  testthat::expect_equal(advanced_value, c(NA, 239200, 128286, NA))
  testthat::expect_equal(qualifier, c(NA, "lower_bound", NA, NA))
  testthat::expect_no_error(dplyr::bind_rows(
    tibble::tibble(wage = advanced_value, qualifier = qualifier),
    tibble::tibble(wage = ordinary_value, qualifier = NA_character_)
  ))
})

testthat::test_that("demand rows are SOC records with explicit suppression flags", {
  raw <- rbind(
    c("Occupation Code", "Occupation Title", "2024 Employment", "Average Annual Job Openings", "2025 Annual Median Wage"),
    c("11-1011", "Chief Executives", "-s-", "-s-", "Over $239,200"),
    c("13-2011", "Accountants", "100", "10", "80000"),
    c("Notes:", NA_character_, NA_character_, NA_character_, NA_character_)
  )
  testthat::local_mocked_bindings(
    read_excel = function(...) tibble::as_tibble(raw, .name_repair = "minimal"),
    .package = "OEDloadR"
  )
  result <- OEDloadR:::data_read_sheet(
    "demand.xlsx",
    "Bachelor's",
    meta = tibble::tibble(category_key = "occupations_in_demand")
  )

  testthat::expect_equal(result$occupation_code, c("11-1011", "13-2011"))
  testthat::expect_equal(result$`2024_employment_suppressed`, c(TRUE, FALSE))
  testthat::expect_equal(result$average_annual_job_openings_suppressed, c(TRUE, FALSE))
  testthat::expect_equal(result$`2025_annual_median_wage`[[1L]], 239200)
  testthat::expect_equal(result$`2025_annual_median_wage_qualifier`[[1L]], "lower_bound")
})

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

testthat::test_that("generic workbook readers cover clean and raw modes", {
  path <- qcew_fixture_path()
  sheets <- readxl::excel_sheets(path)
  clean <- OEDloadR:::data_read_sheet(path, sheets[[1L]], Clean = TRUE)
  raw <- OEDloadR:::data_read_sheet(path, sheets[[1L]], Clean = FALSE)
  testthat::expect_gt(nrow(clean), 100L)
  testthat::expect_gt(nrow(raw), nrow(clean))
  testthat::expect_true("source_header_row" %in% names(clean))
  testthat::expect_error(
    OEDloadR:::data_read_workbooks("missing.xlsx"),
    "File not found"
  )
  not_xlsx <- tempfile(fileext = ".xlsx")
  writeLines("html", not_xlsx)
  testthat::expect_error(
    OEDloadR:::data_read_workbooks(not_xlsx),
    "not an xlsx"
  )
})

testthat::test_that("mocked generic acquisition completes without external network", {
  fixture <- qcew_fixture_path()
  download_dir <- tempfile("data-live-")
  selected <- OEDloadR:::oed_data_catalog()[1L, , drop = FALSE]
  selected$download_url <- "https://example.org/workbook.xlsx"
  selected$data_link_label <- selected$file_title
  selected$catalog_match <- "exact-title"

  testthat::local_mocked_bindings(
    data_page_catalog = function(...) selected,
    data_download_one = function(download_url, destination_path, ...) {
      dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
      file.copy(fixture, destination_path, overwrite = TRUE)
      destination_path
    },
    .package = "OEDloadR"
  )
  result <- OED_Data(
    Category = selected$category_key,
    Geographies = selected$geography,
    DownloadDir = download_dir,
    MaxDownloads = 1L
  )
  testthat::expect_gt(nrow(result), 100L)
  testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 1L)
})

testthat::test_that("explicit page catalogs reject malformed URL inputs", {
  testthat::expect_error(
    OEDloadR:::data_page_workbook_catalog("https://example.org", Urls = character()),
    "at least one"
  )
  testthat::expect_error(
    OEDloadR:::data_page_workbook_catalog("https://example.org", Urls = "relative.xlsx"),
    "absolute HTTP"
  )
  catalog <- OEDloadR:::data_page_workbook_catalog(
    "https://example.org",
    Urls = "https://example.org/My%20Workbook.xlsx"
  )
  testthat::expect_equal(catalog$file_title, "My Workbook")
})

testthat::test_that("LAUS parsing helpers cover malformed and alternate layouts", {
  testthat::expect_equal(
    OEDloadR:::laus_clean_names(c("A value", "A value", "", NA)),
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
  testthat::expect_error(OEDloadR:::laus_resolve_adjustments("bad"), "SeasonalAdjustment")
  testthat::expect_error(OEDloadR:::laus_resolve_frequencies("bad"), "Frequency")
  testthat::expect_error(OEDloadR:::laus_resolve_measures("bad"), "Measures")
  testthat::expect_equal(OEDloadR:::laus_series_prefix("annual average"), "annual")
})

testthat::test_that("LAUS live metadata helpers are deterministic offline", {
  testthat::expect_equal(
    OEDloadR:::laus_live_absolute_url("//example.org/x", "https://qualityinfo.org/uesti"),
    "https://example.org/x"
  )
  html <- '<input value="/report.xlsx" id="jsGetReportXlsxUrl">'
  testthat::expect_equal(
    OEDloadR:::laus_live_input_value(html, "jsGetReportXlsxUrl"),
    "/report.xlsx"
  )
  testthat::expect_error(OEDloadR:::laus_live_input_value(html, "missing"), "did not expose")
  areas <- tibble::tibble(
    name = c("Oregon", "Multnomah County"),
    code = c("41000000000", "41051000000"),
    name_key = c("oregon", "multnomahcounty")
  )
  config <- list(service_url = "https://example.org/service")
  testthat::expect_equal(
    OEDloadR:::laus_live_resolve_areas(config, c("statewide", "Multnomah"), Areas = areas)$name,
    c("Oregon", "Multnomah County")
  )
  testthat::expect_error(
    OEDloadR:::laus_live_resolve_areas(config, "missing", Areas = areas),
    "No matching"
  )
  testthat::expect_equal(OEDloadR:::laus_live_years(config, 2020, 2025), list(start = "2020", end = "2025"))
  testthat::expect_error(OEDloadR:::laus_live_years(config, 2020, NULL), "both StartYear")
  testthat::expect_error(OEDloadR:::laus_live_years(config, 2025, 2020), "less than")

  cache_dir <- tempfile("laus-metadata-")
  dir.create(cache_dir)
  cache_path <- OEDloadR:::laus_metadata_cache_path(cache_dir, "https://example.org/uesti")
  saveRDS(list(config = config, areas = areas, years = 2020:2025), cache_path)
  cached <- OEDloadR:::laus_load_live_metadata(
    "https://example.org/uesti", cache_dir, Offline = TRUE
  )
  testthat::expect_equal(cached$metadata_cache_status, "cached")
  testthat::expect_error(
    OEDloadR:::laus_load_live_metadata(
      "https://example.org/other", cache_dir, Offline = TRUE
    ),
    class = "oed_offline_cache_miss"
  )
})

testthat::test_that("mocked LAUS live mode completes through the public API", {
  fixture <- file.path(laus_fixture_dir(), "laus_all_areas_sa_2000_2026.xlsx")
  areas <- utils::read.csv(file.path(laus_fixture_dir(), "laus_area_lookup.csv"))
  destination <- tempfile(fileext = ".xlsx")
  plan <- tibble::tibble(
    file_title = "LAUS live mock",
    download_url = "https://example.org/laus.xlsx",
    data_link_label = "LAUS live mock",
    geography = paste(areas$name, collapse = ", "),
    area_codes = paste(areas$code, collapse = ","),
    scope = "selected_areas",
    adjustment = "seasonally adjusted",
    adjustment_code = "1",
    measure = "all",
    start_year = 2000L,
    end_year = 2026L,
    rolling_monthly = FALSE,
    cache_key = "mock",
    destination_path = destination,
    download_status = "planned"
  )
  attr(plan, "area_lookup") <- areas
  testthat::local_mocked_bindings(
    laus_live_catalog = function(...) plan,
    data_download_one = function(download_url, destination_path, ...) {
      file.copy(fixture, destination_path, overwrite = TRUE)
      destination_path
    },
    .package = "OEDloadR"
  )
  result <- OED_LAUS_Table(DownloadDir = tempfile("laus-live-dir-"), ThrottleSeconds = 0)
  testthat::expect_gt(nrow(result), 10000L)
  testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 1L)
})

testthat::test_that("QCEW scalar helpers cover alternate and invalid inputs", {
  testthat::expect_equal(OEDloadR:::qcew_clean_names(c("A", "A", "")), c("a", "a_1", "blank_1"))
  testthat::expect_true(is.na(OEDloadR:::qcew_cell(matrix("x"), 2, 1)))
  annual <- OEDloadR:::qcew_parse_period("Oregon. 2025 Annual")
  quarter <- OEDloadR:::qcew_parse_period("Oregon. 2025 2nd Quarter")
  published_quarters <- vapply(
    paste("Washington County.", c("1st", "2nd", "3rd", "4th"), "Quarter 2024"),
    function(value) OEDloadR:::qcew_parse_period(value)$period,
    character(1)
  )
  malformed <- OEDloadR:::qcew_parse_period("unknown")
  testthat::expect_equal(annual$period, "2025")
  testthat::expect_equal(quarter$period, "2025Q2")
  testthat::expect_equal(unname(published_quarters), paste0("2024Q", 1:4))
  testthat::expect_true(is.na(malformed$year))
  testthat::expect_equal(OEDloadR:::qcew_parse_number(c("$1,000", "(c)", "-")), c(1000, NA, NA))
  testthat::expect_equal(
    OEDloadR:::qcew_period_date(c(2025, 2025), c(NA, 3)),
    as.Date(c("2025-01-01", "2025-07-01"))
  )
  testthat::expect_equal(
    OEDloadR:::qcew_period_date(c(2024L, NA_integer_), c(1L, 5L)),
    as.Date(c("2024-01-01", NA))
  )
  testthat::expect_length(OEDloadR:::qcew_period_date(integer(), integer()), 0L)
  testthat::expect_equal(OEDloadR:::qcew_collapse_unique(c("B", "A", "A", NA)), "A, B")
  testthat::expect_true(is.na(OEDloadR:::qcew_collapse_unique(c(NA, ""))))
  testthat::expect_error(OEDloadR:::qcew_resolve_periods(NULL), "Periods must")
  testthat::expect_length(OEDloadR:::qcew_resolve_periods("all"), 5L)
  testthat::expect_error(OEDloadR:::qcew_validate_code("1", "Industry", "^[0-9]{4}$", "0000"), class = "oed_invalid_input")
})

testthat::test_that("QCEW portlet discovery uses live IDs with a versioned fallback", {
  response <- httr2::response(
    body = charToRaw('<div id="QiDatatoolQcew_INSTANCE_Fresh123"></div>')
  )
  live <- OEDloadR:::qcew_discover_portlet_id(response)
  fallback <- OEDloadR:::qcew_discover_portlet_id(NULL)
  testthat::expect_identical(live[[1L]], "QiDatatoolQcew_INSTANCE_Fresh123")
  testthat::expect_equal(attr(live, "discovery"), "live-page")
  testthat::expect_equal(attr(fallback, "discovery"), "versioned-fallback")
  testthat::expect_equal(attr(fallback, "fallback_registry_version"), "2026-08-07")
})

testthat::test_that("QCEW hierarchy and availability preserve meaning", {
  hierarchy <- OEDloadR:::qcew_add_industry_hierarchy(tibble::tibble(
    industry = c("Root", "  Child", "    Grandchild", "Sibling", NA)
  ))
  testthat::expect_equal(hierarchy$parent_industry[2:4], c("Root", "Child", NA))
  unchanged <- tibble::tibble(value = 1)
  testthat::expect_identical(OEDloadR:::qcew_add_industry_hierarchy(unchanged), unchanged)

  aliases <- tibble::tibble(
    naics = c("23", "23"), ownership = c("Private", "Private"),
    industry = c("Construction", "Construction"), indent_spaces = c(1L, 2L),
    employment = c(1000, 1000), wages = c(69080097, 69080097)
  )
  deduplicated <- OEDloadR:::qcew_remove_hierarchy_aliases(aliases)
  testthat::expect_equal(nrow(deduplicated), 1L)
  testthat::expect_equal(deduplicated$indent_spaces, 1L)
  aliases$employment[[2L]] <- 999
  testthat::expect_equal(nrow(OEDloadR:::qcew_remove_hierarchy_aliases(aliases)), 2L)

  plan <- tibble::tibble(
    geography = rep("Oregon", 2), qcew_area = "41010000000",
    year = c(2024L, 2025L), qcew_period_label = "Annual"
  )
  data <- tibble::tibble(
    geography = "Oregon", year = 2025L, qcew_period_label = "Annual",
    naics = "54", ownership = "Private"
  )
  availability <- OEDloadR:::qcew_naics_availability(data, plan, NAICS = c("54", "11"))
  testthat::expect_setequal(availability$status, c("partially found", "not found"))
  messages <- character()
  withCallingHandlers(
    OEDloadR:::qcew_message_naics_availability(availability),
    message = function(condition) {
      messages <<- c(messages, conditionMessage(condition))
      invokeRestart("muffleMessage")
    }
  )
  testthat::expect_true(any(grepl("NAICS availability", messages)))
  testthat::expect_null(OEDloadR:::qcew_message_naics_availability(tibble::tibble()))
})

testthat::test_that("mocked QCEW live acquisition covers request construction", {
  fixture <- qcew_fixture_path()
  lookup <- tibble::tibble(
    geo_type = "State", area_type = "01", geo_code = "00000",
    qcew_area = "41010000000", geography = "Oregon", geography_short = "Oregon"
  )
  testthat::local_mocked_bindings(
    qcew_get_geography_lookup = function() lookup,
    oed_request_perform = function(...) NULL,
    qcew_download_one = function(destination_path, ...) {
      dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
      file.copy(fixture, destination_path, overwrite = TRUE)
      destination_path
    },
    .package = "OEDloadR"
  )
  result <- OED_QCEW_Table(
    Years = 2025,
    Periods = "Annual",
    Geographies = "Oregon",
    DownloadDir = tempfile("qcew-live-"),
    MaxRequests = 1L
  )
  testthat::expect_equal(nrow(result), 1113L)
  testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 1L)
})

testthat::test_that("request destinations and signatures are stable", {
  geography <- tibble::tibble(geography = "Oregon", qcew_area = "41010000000")
  path <- OEDloadR:::qcew_destination_path(
    geography, 2025, list(value = "00", label = "Annual"),
    list(value = "00", label = "All"), list(value = "1", label = "All Industries"),
    list(value = "0"), "0000", "00", "0000", tempfile("qcew-dest-")
  )
  testthat::expect_lte(nchar(basename(path), type = "bytes"), 120L)
  first <- OEDloadR:::qcew_request_signature(2025, "Annual", "Oregon", "All", "All", "0", "0000", "00", "0000")
  second <- OEDloadR:::qcew_request_signature(2025, "Annual", "Oregon", "All", "All", "0", "0000", "00", "0000")
  testthat::expect_identical(first, second)
})

testthat::test_that("download helpers validate existing cache content", {
  fixture <- qcew_fixture_path()
  cached <- tempfile(fileext = ".xlsx")
  file.copy(fixture, cached)
  testthat::expect_identical(
    OEDloadR:::data_download_one("https://example.org/a.xlsx", cached),
    cached
  )
  testthat::expect_identical(
    OEDloadR:::qcew_download_one(
      tibble::tibble(geography = "Oregon", qcew_area = "41010000000"),
      2025, list(value = "00", label = "Annual"),
      list(value = "00", label = "All"), list(value = "1", label = "All"),
      list(value = "0"), "0000", "00", "0000", tempfile(), cached
    ),
    cached
  )
  invalid <- tempfile(fileext = ".xlsx")
  writeLines("not xlsx", invalid)
  testthat::expect_error(
    OEDloadR:::data_download_one("https://example.org/a.xlsx", invalid),
    "Existing file is not"
  )
  testthat::expect_error(
    OEDloadR:::qcew_download_one(
      tibble::tibble(geography = "Oregon", qcew_area = "41010000000"),
      2025, list(value = "00", label = "Annual"),
      list(value = "00", label = "All"), list(value = "1", label = "All"),
      list(value = "0"), "0000", "00", "0000", tempfile(), invalid
    ),
    "Existing file is not"
  )
})

testthat::test_that("option helpers return structured current choices under mocks", {
  areas <- tibble::tibble(
    name = "Oregon", code = "41000000000", name_key = "oregon"
  )
  qcew_areas <- tibble::tibble(
    geo_type = "State", area_type = "01", geo_code = "00000",
    qcew_area = "41010000000", geography = "Oregon", geography_short = "Oregon"
  )
  testthat::local_mocked_bindings(
    laus_live_page_config = function(PageUrl) list(page_url = PageUrl),
    laus_live_areas = function(config) areas,
    laus_live_available_years = function(config) 2020:2025,
    qcew_get_geography_lookup = function() qcew_areas,
    qcew_get_years = function() 2020:2025,
    .package = "OEDloadR"
  )
  laus <- OED_LAUS_Options("https://example.org/uesti")
  qcew <- OED_QCEW_Options()
  testthat::expect_equal(laus$years, 2020:2025)
  testthat::expect_equal(laus$geographies$name, "Oregon")
  testthat::expect_true(all(c(
    "geographies", "years", "periods", "ownerships", "report_types", "industry_levels"
  ) %in% names(qcew)))
})

testthat::test_that("QCEW year resolution covers latest, history, and invalid inputs", {
  testthat::local_mocked_bindings(
    qcew_get_years = function() c(2023L, 2024L, 2025L),
    .package = "OEDloadR"
  )
  testthat::expect_equal(OEDloadR:::qcew_resolve_years("all"), c(2023L, 2024L, 2025L))
  testthat::expect_equal(OEDloadR:::qcew_resolve_years(c(2024, 2025)), c(2025L, 2024L))
  testthat::expect_equal(OEDloadR:::qcew_get_latest_year("Annual"), 2025L)
  testthat::expect_error(OEDloadR:::qcew_resolve_years("bad"), "numeric years")
})

testthat::test_that("public loader guardrails fail before network work", {
  testthat::expect_error(
    OED_Data(
      Category = "industry projections", Geographies = "Oregon",
      DownloadDir = tempfile("data-offline-"), Offline = TRUE
    ),
    class = "oed_offline_cache_miss"
  )
  testthat::expect_error(
    OED_QCEW_Table(
      Years = 2025, DownloadDir = tempfile("qcew-offline-"), Offline = TRUE
    ),
    class = "oed_offline_cache_miss"
  )
  testthat::expect_error(
    OED_QCEW_Table(Paths = qcew_fixture_path(), NAICS = "invalid"),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OED_QCEW_Table(Paths = "missing.xlsx"),
    "File not found"
  )
})

testthat::test_that("preview and request limits expose intent without mutation", {
  selected <- OEDloadR:::oed_data_catalog()[1L, , drop = FALSE]
  selected$download_url <- "https://example.org/workbook.xlsx"
  selected$data_link_label <- selected$file_title
  selected$catalog_match <- "exact-title"
  testthat::local_mocked_bindings(
    data_page_catalog = function(...) selected,
    .package = "OEDloadR"
  )
  preview <- OED_Data(
    Category = selected$category_key,
    Geographies = selected$geography,
    DownloadDir = tempfile("data-preview-"),
    PreviewOnly = TRUE,
    MaxDownloads = 0
  )
  testthat::expect_equal(preview$download_status, "planned")
  testthat::expect_error(
    OED_Data(
      Category = selected$category_key,
      Geographies = selected$geography,
      DownloadDir = tempfile("data-limit-"),
      MaxDownloads = 0
    ),
    "would download 1"
  )
  local_preview <- OED_LAUS_Table(Paths = qcew_fixture_path(), PreviewOnly = TRUE)
  testthat::expect_true(local_preview$exists)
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
    laus_live_available_years = function(config) 2020:2025,
    .package = "OEDloadR"
  )
  plan <- OEDloadR:::laus_live_catalog(
    PageUrl = "https://example.org/uesti",
    Geographies = "Oregon",
    DownloadDir = tempfile("laus-catalog-"),
    Measures = "ur"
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

testthat::test_that("generic path classification is explicit for known and unknown files", {
  known <- OEDloadR:::data_classify_path(
    "Oregon Industry Employment Projections 2024-2034.xlsx"
  )
  unknown <- OEDloadR:::data_classify_path("unrecognized workbook.xlsx")
  testthat::expect_equal(known$category_key, "industry_projections")
  testthat::expect_true(is.na(known$download_url))
  testthat::expect_true(is.na(unknown$category_key))
  metadata <- OEDloadR:::data_metadata_for_path("unrecognized workbook.xlsx")
  testthat::expect_equal(metadata$file_title, "unrecognized workbook")
})

testthat::test_that("page discovery parses workbook links without real network access", {
  title <- "Oregon Industry Employment Projections 2024-2034"
  html <- paste0(
    '<html><body><a href="/files/', title, '.xlsx">', title, "</a>",
    '<a href="/about">About</a></body></html>'
  )
  response <- httr2::response(
    status_code = 200,
    url = "https://example.org/data",
    headers = list(`content-type` = "text/html"),
    body = charToRaw(html)
  )
  testthat::local_mocked_bindings(
    oed_request_perform = function(...) response,
    .package = "OEDloadR"
  )
  page <- OEDloadR:::data_page_workbook_catalog("https://example.org/data")
  catalog <- OEDloadR:::data_page_catalog("https://example.org/data")
  testthat::expect_equal(page$file_title, title)
  testthat::expect_equal(
    unname(page$download_url),
    paste0("https://example.org/files/", gsub(" ", "%20", title), ".xlsx")
  )
  matched <- catalog[catalog$category_key == "industry_projections" &
    catalog$geography == "Oregon", , drop = FALSE]
  testthat::expect_equal(unname(matched$catalog_match), "exact-title")
  testthat::expect_false(is.na(matched$download_url))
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
    Areas = areas,
    Geographies = NULL,
    StartYear = 2020,
    EndYear = 2025,
    DownloadDir = tempfile("laus-all-plan-"),
    Measures = c("unemployment_rate", "labor_force", "unemployed", "employed")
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
  payload <- OEDloadR:::laus_live_service_json("https://example.org/service")
  testthat::expect_equal(as.character(payload$PeriodYear$periodyear), "2025")
})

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
    OEDloadR:::data_hidden_input_value(first, "jsGetReportXlsxUrl"),
    "/report?p_p_lifecycle=2&p_p_resource_id=getReportXlsx"
  )
  testthat::expect_equal(
    OEDloadR:::data_hidden_input_value(second, "jsGetReportXlsxUrl"),
    "https://example.org/report?x=1&y=2"
  )
  testthat::expect_error(
    OEDloadR:::data_hidden_input_value("<html></html>", "missing"),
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
    data_service_json = service,
    .package = "OEDloadR"
  )

  plan <- OEDloadR:::data_iprofile_catalog(
    PageUrl = config$page_url,
    Geographies = "Oregon",
    Industries = "000000"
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
      PageUrl = config$page_url,
      Geographies = "Not Oregon",
      Industries = "000000"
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
    PageUrl = config$page_url,
    Name = "forest",
    Geographies = "Oregon",
    NAICS = "11",
    Ownership = "Private",
    MaxRows = 25
  )
  testthat::expect_equal(plan$area_code, "4101000000")
  testthat::expect_equal(plan$ownership_code, "5")
  testthat::expect_equal(plan$max_rows, 25L)
  testthat::expect_match(plan$download_url, "name=forest", fixed = TRUE)
  testthat::expect_match(plan$download_url, "seccode=11", fixed = TRUE)
  testthat::expect_match(plan$download_url, "limit=25", fixed = TRUE)
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, MaxRows = 35001),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, NAICS = "bad"),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(config$page_url, Geographies = "Portland"),
    class = "oed_invalid_input"
  )
})

testthat::test_that("interactive downloads establish a page session and validate XLSX", {
  destination <- tempfile(fileext = ".xlsx")
  fixture <- qcew_fixture_path()
  calls <- 0L
  response <- httr2::response(
    status_code = 200,
    url = "https://example.org/page",
    headers = list(`content-type` = "text/html"),
    body = charToRaw("<html></html>")
  )
  testthat::local_mocked_bindings(
    oed_request_perform = function(req, path = NULL, ...) {
      calls <<- calls + 1L
      if (!is.null(path)) file.copy(fixture, path, overwrite = TRUE)
      response
    },
    .package = "OEDloadR"
  )

  result <- OEDloadR:::data_interactive_download_one(
    "https://example.org/report.xlsx",
    destination,
    PageUrl = "https://example.org/page"
  )
  testthat::expect_equal(result, destination)
  testthat::expect_true(OEDloadR:::data_is_xlsx(destination))
  testthat::expect_equal(calls, 2L)
})

testthat::test_that("public interactive loaders route live defaults into preview plans", {
  iprofile <- tibble::tibble(
    file_title = "Industry Profile - Oregon",
    download_url = "https://example.org/lipro.xlsx",
    data_link_label = "Industry Profile - Oregon",
    request_type = "interactive"
  )
  businesses <- tibble::tibble(
    file_title = "Businesses - Oregon",
    download_url = "https://example.org/blist.xlsx",
    data_link_label = "Businesses - Oregon",
    request_type = "interactive"
  )
  testthat::local_mocked_bindings(
    data_iprofile_catalog = function(...) iprofile,
    data_business_catalog = function(...) businesses,
    .package = "OEDloadR"
  )

  iprofile_plan <- OED_IProfile(
    DownloadDir = tempfile("iprofile-preview-"),
    PreviewOnly = TRUE
  )
  business_plan <- OED_Businesses(
    DownloadDir = tempfile("business-preview-"),
    PreviewOnly = TRUE,
    MaxRows = 10
  )
  testthat::expect_equal(iprofile_plan$request_type, "interactive")
  testthat::expect_equal(business_plan$request_type, "interactive")
  testthat::expect_equal(iprofile_plan$download_status, "planned")
  testthat::expect_equal(business_plan$download_status, "planned")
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
    Clean = FALSE
  )
  raw_business <- OEDloadR:::business_parse_matrix(
    matrix(c("a", "b"), nrow = 1L),
    "businesses.xlsx",
    "Businesses by Industry",
    Clean = FALSE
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
    data_service_json = function(...) list(Geog = data.frame(unexpected = "x")),
    .package = "OEDloadR"
  )
  testthat::expect_error(
    OEDloadR:::data_iprofile_areas(config),
    class = "oed_service_schema_drift"
  )

  testthat::local_mocked_bindings(
    data_service_json = function(...) list(NaicsCode = data.frame(unexpected = "x")),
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
    OEDloadR:::data_business_catalog(config$page_url, Name = c("a", "b")),
    class = "oed_invalid_input"
  )
  testthat::expect_error(
    OEDloadR:::data_business_catalog(
      config$page_url,
      Ownership = c("Private", "Federal")
    ),
    class = "oed_invalid_input"
  )
  industry_plan <- OEDloadR:::data_business_catalog(
    config$page_url,
    Geographies = c(Portland = "4107000000"),
    NAICS = "541",
    MaxRows = 5L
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
    OEDloadR:::data_service_json("https://example.org/service"),
    class = "oed_service_schema_drift"
  )
})
