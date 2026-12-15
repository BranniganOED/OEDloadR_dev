qcew_fixture_path <- function() testthat::test_path(
  "fixtures", "qcew", "qcew_oregon_2025_annual.xlsx"
)

testthat::test_that("generic cleaning and catalog helpers cover boundary inputs", {
  testthat::expect_equal(
    OEDloadR:::oed_clean_names(c("A value", "A value", "", NA)),
    c("a_value", "a_value_1", "blank_1", "blank_2")
  )
  testthat::expect_equal(
    OEDloadR:::oed_html_decode("A&amp;B&nbsp;&#39;x&#39;"),
    "A&B 'x'"
  )
  testthat::expect_equal(
    OEDloadR:::data_title_family_key("Oregon projections 2024-2034.xlsx"),
    "oregonprojections"
  )
  testthat::expect_error(
    OEDloadR:::data_resolve_categories("not a category"),
    "No matching data category"
  )
  testthat::expect_error(
    OEDloadR:::data_resolve_geographies("not a geography"),
    "No matching data geography"
  )
  catalog <- OEDloadR:::oed_data_catalog()
  testthat::expect_error(
    OEDloadR:::data_select_catalog(catalog, "industry projections", "Clackamas"),
    "No data files"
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
    OEDloadR:::oed_absolute_url("//cdn.example.org/a.xlsx", "https://example.org/data"),
    "https://cdn.example.org/a.xlsx"
  )
  testthat::expect_equal(
    OEDloadR:::oed_absolute_url("relative.xlsx", "https://example.org/data"),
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


testthat::test_that("generic workbook readers cover clean and raw modes", {
  path <- qcew_fixture_path()
  sheets <- readxl::excel_sheets(path)
  clean <- OEDloadR:::data_read_sheet(path, sheets[[1L]], clean = TRUE)
  raw <- OEDloadR:::data_read_sheet(path, sheets[[1L]], clean = FALSE)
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
