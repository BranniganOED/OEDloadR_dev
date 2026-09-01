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
  filename <- OEDloadR:::data_safe_filename("Portland: Metro / 2026")

  testthat::expect_false(grepl("[\\\\/:*?\"<>|]", filename))
  testthat::expect_true(grepl("\\.xlsx$", filename))
})

testthat::test_that("explicit workbook URLs produce a preview plan", {
  plan <- OED_IProfile(
    Urls = c("Example workbook" = "https://example.org/example.xlsx"),
    PreviewOnly = TRUE
  )

  testthat::expect_s3_class(plan, "data.frame")
  testthat::expect_equal(plan$command, "OED_IProfile")
  testthat::expect_equal(plan$download_url, "https://example.org/example.xlsx")
  testthat::expect_equal(plan$download_status, "planned")
  testthat::expect_true(is.na(plan$completed_at))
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

testthat::test_that("LAUS all-area workbooks retain the published schema", {
  fixture_dir <- testthat::test_path("fixtures", "laus")
  paths <- file.path(
    fixture_dir,
    c(
      "laus_all_areas_sa_2000_2026.xlsx",
      "laus_all_areas_nsa_2000_2026.xlsx"
    )
  )
  areas <- utils::read.csv(
    file.path(fixture_dir, "laus_area_lookup.csv"),
    stringsAsFactors = FALSE
  )

  raw_data <- OEDloadR:::laus_read_workbooks(paths, AreaLookup = areas)
  measures <- c("unemployment_rate", "labor_force", "employed", "unemployed")

  testthat::expect_equal(dplyr::n_distinct(raw_data$geography), 46)
  testthat::expect_true(all(!is.na(raw_data$area_code)))
  testthat::expect_setequal(
    unique(raw_data$frequency),
    c("monthly", "annual")
  )
  testthat::expect_setequal(
    unique(raw_data$seasonal_adjustment),
    c("seasonally adjusted", "not seasonally adjusted", "annual average")
  )
  testthat::expect_true(all(vapply(raw_data[measures], function(x) all(!is.na(x)), logical(1))))
  testthat::expect_false(any(grepl("prov", names(raw_data))))
  testthat::expect_true("Multnomah County" %in% raw_data$geography)
  testthat::expect_equal(
    max(raw_data$date[raw_data$frequency == "monthly"]),
    as.Date("2026-06-01")
  )

  annual <- dplyr::filter(raw_data, .data$frequency == "annual")
  testthat::expect_equal(
    nrow(annual),
    nrow(dplyr::distinct(annual, geography, date))
  )
  testthat::expect_equal(nrow(annual), 46 * 26)

  compact <- OED_LAUS_Table(Paths = paths, AreaLookup = areas)
  testthat::expect_identical(
    names(compact),
    c("year", "month", "area_code", "geography", "sa_ur", "sa_lf",
      "sa_unemployed", "sa_employed")
  )
  testthat::expect_equal(
    nrow(compact),
    nrow(dplyr::distinct(compact, geography, year, month))
  )
  october <- compact[compact$year == 2025L & compact$month == 10L, ]
  testthat::expect_equal(nrow(october), 46L)
  testthat::expect_true(all(vapply(october[5:8], function(x) all(is.na(x)), logical(1))))
  observed <- compact[!(compact$year == 2025L & compact$month == 10L), ]
  testthat::expect_true(all(vapply(observed[5:8], function(x) all(!is.na(x)), logical(1))))
  testthat::expect_equal(OED_Diagnostics(compact)$missing_months, "2025-10")

  expanded <- OED_LAUS_Table(
    Paths = paths,
    AreaLookup = areas,
    SeasonalAdjustment = "both",
    Frequency = "both",
    metadata = TRUE
  )
  testthat::expect_true(all(c("sa_ur", "nsa_ur", "annual_ur", "date", "frequency") %in%
    names(expanded)))
  testthat::expect_true(any(expanded$frequency == "annual"))

  selected_paths <- file.path(
    fixture_dir,
    c(
      "selected-all-sa-unemprate.xlsx",
      "selected-all-sa-laborforce.xlsx",
      "selected-all-sa-employed.xlsx",
      "selected-all-sa-unemployed.xlsx"
    )
  )
  selected_default <- OED_LAUS_Table(
    Paths = selected_paths,
    AreaLookup = areas
  )
  testthat::expect_identical(names(selected_default), names(compact))
  testthat::expect_equal(dplyr::n_distinct(selected_default$geography), 46)
  testthat::expect_false(any(selected_default$sa_ur <= 0, na.rm = TRUE))
  selected_october <- selected_default[
    selected_default$year == 2025L & selected_default$month == 10L,
  ]
  testthat::expect_equal(nrow(selected_october), 46L)
  testthat::expect_true(all(vapply(
    selected_october[c("sa_ur", "sa_lf", "sa_unemployed", "sa_employed")],
    function(x) all(is.na(x)),
    logical(1)
  )))
  testthat::expect_equal(OED_Diagnostics(selected_default)$missing_months, "2025-10")
})

testthat::test_that("LAUS output gives ggplot an explicit October line break", {
  testthat::skip_if_not_installed("ggplot2")
  fixture_dir <- testthat::test_path("fixtures", "laus")
  areas <- utils::read.csv(
    file.path(fixture_dir, "laus_area_lookup.csv"),
    stringsAsFactors = FALSE
  )
  compact <- OED_LAUS_Table(
    Paths = file.path(fixture_dir, "laus_all_areas_sa_2000_2026.xlsx"),
    AreaLookup = areas,
    Geographies = "Clatsop County"
  ) |>
    dplyr::mutate(date = as.Date(sprintf("%04d-%02d-01", .data$year, .data$month)))

  plot <- ggplot2::ggplot(compact, ggplot2::aes(.data$date, .data$sa_ur)) +
    ggplot2::geom_line()
  plotted <- ggplot2::ggplot_build(plot)$data[[1L]]
  october_x <- as.numeric(as.Date("2025-10-01"))

  testthat::expect_equal(sum(plotted$x == october_x), 1L)
  testthat::expect_true(is.na(plotted$y[plotted$x == october_x]))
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
    Areas = areas,
    StartYear = 2000,
    EndYear = 2026,
    DownloadDir = tempfile("laus-plan-")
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
    Areas = areas,
    StartYear = 2000,
    EndYear = 2026,
    DownloadDir = tempfile("laus-plan-both-"),
    SeasonalAdjustment = "both",
    Measures = "ur"
  )
  testthat::expect_equal(nrow(both), 2)
  testthat::expect_setequal(both$adjustment_code, c("0", "1"))
})

testthat::test_that("explicit LAUS URLs honor AreaLookup in cached and offline modes", {
  fixture_dir <- testthat::test_path("fixtures", "laus")
  areas <- utils::read.csv(
    file.path(fixture_dir, "laus_area_lookup.csv"),
    stringsAsFactors = FALSE
  )
  download_dir <- tempfile("laus-explicit-lookup-")
  dir.create(download_dir)
  destination <- file.path(
    download_dir,
    OEDloadR:::data_safe_filename("Explicit LAUS")
  )
  file.copy(
    file.path(fixture_dir, "laus_all_areas_sa_2000_2026.xlsx"),
    destination
  )

  result <- OED_LAUS_Table(
    Urls = c("Explicit LAUS" = "https://example.org/laus.xlsx"),
    DownloadDir = download_dir,
    AreaLookup = areas,
    Offline = TRUE,
    MaxDownloads = 0
  )

  testthat::expect_true(all(!is.na(result$area_code)))
  testthat::expect_equal(dplyr::n_distinct(result$area_code), 46L)
  testthat::expect_equal(OED_Diagnostics(result)$files_reused, 1L)
})

testthat::test_that("explicit LAUS URL downloads honor caller AreaLookup", {
  fixture_dir <- testthat::test_path("fixtures", "laus")
  fixture <- file.path(fixture_dir, "laus_all_areas_sa_2000_2026.xlsx")
  areas <- utils::read.csv(
    file.path(fixture_dir, "laus_area_lookup.csv"),
    stringsAsFactors = FALSE
  )
  download_dir <- tempfile("laus-explicit-download-")

  testthat::local_mocked_bindings(
    data_download_one = function(download_url, destination_path, ...) {
      dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
      file.copy(fixture, destination_path, overwrite = TRUE)
      destination_path
    },
    .package = "OEDloadR"
  )

  result <- OED_LAUS_Table(
    Urls = c("Explicit LAUS" = "https://example.org/laus.xlsx"),
    DownloadDir = download_dir,
    AreaLookup = areas,
    ThrottleSeconds = 0
  )

  testthat::expect_true(all(!is.na(result$area_code)))
  testthat::expect_equal(dplyr::n_distinct(result$area_code), 46L)
  testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 1L)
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

testthat::test_that("LAUS cache hits do not consume the download limit", {
  fixture_dir <- testthat::test_path("fixtures", "laus")
  download_dir <- tempfile("laus-cache-")
  dir.create(download_dir)
  destination <- file.path(
    download_dir,
    OEDloadR:::data_safe_filename("Example SA")
  )
  file.copy(
    file.path(fixture_dir, "laus_all_areas_sa_2000_2026.xlsx"),
    destination
  )

  result <- OED_LAUS_Table(
    Urls = c("Example SA" = "https://example.org/example.xlsx"),
    DownloadDir = download_dir,
    MaxDownloads = 0
  )

  testthat::expect_true(nrow(result) > 0)
  testthat::expect_equal(OED_Diagnostics(result)$uncached_requests, 0)
  testthat::expect_equal(OED_Diagnostics(result)$cache_hits, 1)
})

testthat::test_that("generic cache hits do not consume MaxDownloads", {
  fixture_dir <- testthat::test_path("fixtures", "laus")
  download_dir <- tempfile("generic-cache-")
  dir.create(download_dir)
  destination <- file.path(
    download_dir,
    OEDloadR:::data_safe_filename("Cached workbook")
  )
  file.copy(
    file.path(fixture_dir, "laus_all_areas_sa_2000_2026.xlsx"),
    destination
  )

  result <- OED_IProfile(
    Urls = c("Cached workbook" = "https://example.org/cached.xlsx"),
    DownloadDir = download_dir,
    MaxDownloads = 0,
    Read = FALSE
  )

  testthat::expect_equal(result$download_status, "cached")
  testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 0)
  testthat::expect_equal(OED_Diagnostics(result)$files_reused, 1)
})

testthat::test_that("both page-based generic loaders reuse caches at a zero limit", {
  fixture <- testthat::test_path(
    "fixtures", "laus", "laus_all_areas_sa_2000_2026.xlsx"
  )
  for (loader in list(OED_IProfile, OED_Businesses)) {
    download_dir <- tempfile("generic-page-cache-")
    dir.create(download_dir)
    destination <- file.path(
      download_dir,
      OEDloadR:::data_safe_filename("Cached workbook")
    )
    file.copy(fixture, destination)

    result <- loader(
      Urls = c("Cached workbook" = "https://example.org/cached.xlsx"),
      DownloadDir = download_dir,
      MaxDownloads = 0,
      Read = FALSE
    )
    testthat::expect_equal(result$download_status, "cached")
    testthat::expect_equal(OED_Diagnostics(result)$files_downloaded, 0L)
  }
})

testthat::test_that("data listing remains discoverable", {
  catalog <- OED_Data(List = TRUE)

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

testthat::test_that("download diagnostics have a common shape", {
  result <- OEDloadR:::oed_attach_download_diagnostics(
    tibble::tibble(value = 1),
    command = "test",
    plan = tibble::tibble(download_status = c("cached", "downloaded"))
  )
  diagnostics <- OED_Diagnostics(result)

  testthat::expect_equal(diagnostics$files_requested, 2)
  testthat::expect_equal(diagnostics$network_downloads_planned, 1)
  testthat::expect_equal(diagnostics$files_downloaded, 1)
  testthat::expect_equal(diagnostics$files_reused, 1)
})

testthat::test_that("download diagnostics retain completed network intent", {
  result <- OEDloadR:::oed_attach_download_diagnostics(
    tibble::tibble(value = 1),
    command = "test",
    plan = tibble::tibble(
      download_status = c("planned", "stale", "downloaded", "failed", "cached")
    )
  )

  diagnostics <- OED_Diagnostics(result)
  testthat::expect_equal(diagnostics$network_downloads_planned, 4)
  testthat::expect_equal(diagnostics$files_downloaded, 1)
  testthat::expect_equal(diagnostics$files_failed, 0)
})

testthat::test_that("QualityInfo URLs encode spaces", {
  href <- paste0(
    "/documents/20118/37537/",
    "Portland Tri-County Industry Projections 2024-2034/",
    "8dd44f95-dd35-5255-0e17-86b562938864?version=1.0"
  )

  url <- OEDloadR:::data_url_absolute(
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
