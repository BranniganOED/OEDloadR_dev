testthat::test_that("QCEW scalar helpers cover alternate and invalid inputs", {
  testthat::expect_equal(OEDloadR:::oed_clean_names(c("A", "A", "")), c("a", "a_1", "blank_1"))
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
  testthat::expect_error(OEDloadR:::qcew_resolve_periods(NULL), "periods must")
  testthat::expect_length(OEDloadR:::qcew_resolve_periods("all"), 5L)
  testthat::expect_error(OEDloadR:::qcew_validate_code("1", "Industry", "^[0-9]{4}$", "0000"), class = "oed_invalid_input")
})


testthat::test_that("QCEW portlet discovery uses live IDs with a versioned fallback", {
  response <- httr2::response(
    body = charToRaw('<div id="QiDatatoolQcew_INSTANCE_Fresh123"></div>')
  )
  fallback_spec <- OEDloadR:::qcew_portlet_fallback()
  live <- OEDloadR:::oed_discover_portlet_id(
    response,
    pattern = "QiDatatoolQcew_INSTANCE_[A-Za-z0-9]+",
    fallback_id = fallback_spec$id,
    fallback_registry_version = fallback_spec$registry_version
  )
  fallback <- OEDloadR:::oed_discover_portlet_id(
    NULL,
    pattern = "QiDatatoolQcew_INSTANCE_[A-Za-z0-9]+",
    fallback_id = fallback_spec$id,
    fallback_registry_version = fallback_spec$registry_version
  )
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
  availability <- OEDloadR:::qcew_naics_availability(data, plan, naics = c("54", "11"))
  testthat::expect_setequal(availability$status, c("partially found", "not found"))
})


testthat::test_that("request destinations are portable", {
  geography <- tibble::tibble(geography = "Oregon", qcew_area = "41010000000")
  path <- OEDloadR:::qcew_destination_path(
    geography, 2025, list(value = "00", label = "Annual"),
    list(value = "00", label = "All"), list(value = "1", label = "All Industries"),
    list(value = "0"), "0000", "00", "0000", tempfile("qcew-dest-")
  )
  testthat::expect_lte(nchar(basename(path), type = "bytes"), 120L)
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
    laus_live_page_config = function(page_url) list(page_url = page_url),
    laus_live_areas = function(config) areas,
    laus_live_available_years = function(config) 2020:2025,
    qcew_get_geography_lookup = function() qcew_areas,
    qcew_get_years = function() 2020:2025,
    .package = "OEDloadR"
  )
  laus <- oed_laus_options("https://example.org/uesti")
  qcew <- oed_qcew_options()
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
