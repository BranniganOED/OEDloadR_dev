# Quarterly Census of Employment and Wages source.

qcew_discover <- function(request) {
  filters <- request$filters
  years <- qcew_resolve_years(filters$years, periods = filters$periods)
  periods <- qcew_resolve_periods(filters$periods)
  ownership <- qcew_match_lookup(
    filters$ownership, qcew_ownership_lookup,
    "ownership_input", "qcew_ownership", "qcew_ownership_label", "ownership"
  )
  report_type <- qcew_match_lookup(
    filters$report_type, qcew_report_type_lookup,
    "report_input", "qcew_report_type", "qcew_report_type_label", "report_type"
  )
  industry_level <- qcew_match_lookup(
    filters$industry_level, qcew_industry_level_lookup,
    "level_input", "qcew_industry_level", arg_name = "industry_level"
  )
  supersector <- qcew_validate_code(filters$industry_supersector, "industry_supersector", "^[0-9]{4}$", "0000")
  sector <- qcew_validate_code(filters$industry_sector, "industry_sector", "^[0-9]{2}$", "00")
  industry <- qcew_validate_code(filters$industry, "industry", "^[0-9]{4}$", "0000")
  if (industry_level$value == "0") {
    supersector <- "0000"
    sector <- "00"
    industry <- "0000"
  }
  geographies <- qcew_select_geographies(filters$geographies)
  plan <- qcew_build_request_plan(geographies, years, periods)
  plan$geo_type <- geographies$geo_type[plan$geo_id]
  plan$area_type <- geographies$area_type[plan$geo_id]
  plan$geo_code <- geographies$geo_code[plan$geo_id]
  plan$qcew_ownership <- ownership$value
  plan$qcew_ownership_label <- ownership$label
  plan$qcew_report_type <- report_type$value
  plan$qcew_report_type_label <- report_type$label
  plan$qcew_industry_level <- industry_level$value
  plan$destination_path <- vapply(seq_len(nrow(plan)), function(i) {
    qcew_destination_path(
      geography_row = plan[i, , drop = FALSE],
      year = plan$year[[i]],
      period = list(value = plan$qcew_period_code[[i]], label = plan$qcew_period_label[[i]]),
      ownership = ownership,
      report_type = report_type,
      industry_level = industry_level,
      industry_supersector = supersector,
      industry_sector = sector,
      industry = industry,
      download_dir = request$destination
    )
  }, character(1))
  plan$item <- basename(plan$destination_path)
  plan$download_url <- "https://www.qualityinfo.org/ewind"
  current_cutoff <- as.integer(format(Sys.Date(), "%Y")) - 1L
  plan$cache_max_age <- ifelse(plan$year >= current_cutoff, 7, 90)
  plan$parameters <- lapply(seq_len(nrow(plan)), function(i) {
    list(
      geography = plan[i, , drop = FALSE],
      period = list(value = plan$qcew_period_code[[i]], label = plan$qcew_period_label[[i]]),
      ownership = ownership,
      report_type = report_type,
      industry_level = industry_level,
      industry_supersector = supersector,
      industry_sector = sector,
      industry = industry
    )
  })
  plan
}

qcew_open_session <- function(request) {
  cookie_file <- tempfile(fileext = ".cookies")
  landing <- httr2::request("https://www.qualityinfo.org/ewind") |>
    httr2::req_user_agent(oed_user_agent()) |>
    httr2::req_options(cookiejar = cookie_file, cookiefile = cookie_file) |>
    oed_request_perform(timeout_seconds = request$timeout)
  fallback <- qcew_portlet_fallback()
  structure(list(
    page_url = "https://www.qualityinfo.org/ewind",
    cookie_file = cookie_file,
    portlet_id = oed_discover_portlet_id(
      response = landing,
      pattern = "QiDatatoolQcew_INSTANCE_[A-Za-z0-9]+",
      fallback_id = fallback$id,
      fallback_registry_version = fallback$registry_version
    )
  ), class = "oed_session")
}

qcew_fetch_source <- function(row, session, request) {
  parameters <- row$parameters[[1L]]
  qcew_download_one(
    geography_row = parameters$geography,
    year = parameters$geography$year[[1L]],
    period = parameters$period,
    ownership = parameters$ownership,
    report_type = parameters$report_type,
    industry_level = parameters$industry_level,
    industry_supersector = parameters$industry_supersector,
    industry_sector = parameters$industry_sector,
    industry = parameters$industry,
    cookie_file = session$cookie_file,
    destination_path = row$destination_path[[1L]],
    portlet_id = session$portlet_id,
    timeout_seconds = request$timeout
  )
}

qcew_parse_source <- function(path, parameters, request, plan_row) {
  if (isTRUE(parameters$local)) {
    return(qcew_read_workbooks(paths = path, keep_raw_values = FALSE) |>
      qcew_filter_naics(
        naics = request$filters$naics,
        naics_match = request$filters$naics_match
      ))
  }
  row <- parameters$geography
  qcew_read_workbooks(paths = path, keep_raw_values = FALSE) |>
    qcew_filter_naics(
      naics = request$filters$naics,
      naics_match = request$filters$naics_match
    ) |>
    dplyr::mutate(
      geo_type = row$geo_type[[1L]],
      area_type = row$area_type[[1L]],
      geo_code = row$geo_code[[1L]],
      qcew_area = row$qcew_area[[1L]],
      qcew_ownership = row$qcew_ownership[[1L]],
      qcew_ownership_label = row$qcew_ownership_label[[1L]],
      qcew_report_type = row$qcew_report_type[[1L]],
      qcew_report_type_label = row$qcew_report_type_label[[1L]],
      qcew_period_code = row$qcew_period_code[[1L]],
      qcew_period_label = row$qcew_period_label[[1L]],
      .after = "geography"
    )
}

qcew_finalize_schema <- function(data) {
  data <- tibble::as_tibble(data)
  rows <- nrow(data)
  prototypes <- list(
    workbook = NA_character_, path = NA_character_, sheet = NA_character_,
    title = NA_character_, downloaded = NA_character_, source = NA_character_,
    geography = NA_character_, geo_type = NA_character_, area_type = NA_character_,
    geo_code = NA_character_, qcew_area = NA_character_, year = NA_integer_,
    quarter = NA_integer_, period_type = NA_character_, period = NA_character_,
    qcew_period_code = NA_character_, qcew_period_label = NA_character_,
    date = as.Date(NA), qcew_ownership = NA_character_,
    qcew_ownership_label = NA_character_, qcew_report_type = NA_character_,
    qcew_report_type_label = NA_character_
  )
  for (name in names(prototypes)) {
    if (!name %in% names(data)) data[[name]] <- rep(prototypes[[name]], rows)
  }
  data$year <- suppressWarnings(as.integer(data$year))
  data$quarter <- suppressWarnings(as.integer(data$quarter))
  data$date <- qcew_period_date(data$year, data$quarter)
  missing_code <- is.na(data$qcew_period_code) | !nzchar(data$qcew_period_code)
  data$qcew_period_code[missing_code] <- ifelse(
    is.na(data$quarter[missing_code]), "00", sprintf("%02d", data$quarter[missing_code])
  )
  missing_label <- is.na(data$qcew_period_label) | !nzchar(data$qcew_period_label)
  data$qcew_period_label[missing_label] <- ifelse(
    is.na(data$quarter[missing_label]),
    "Annual",
    paste0(data$quarter[missing_label], c("st", "nd", "rd", "th")[pmin(data$quarter[missing_label], 4L)], " Quarter")
  )
  data |>
    dplyr::select(dplyr::all_of(names(prototypes)), dplyr::everything()) |>
    dplyr::select(-dplyr::any_of(c("workbook", "path", "downloaded"))) |>
    dplyr::arrange(.data$geography, dplyr::if_else(is.na(.data$naics), "", .data$naics), .data$date)
}

qcew_finalize_source <- function(parsed, request, source) {
  data <- dplyr::bind_rows(parsed$data)
  if (nrow(data) == 0L) {
    oed_abort("oed_no_data", "No QCEW rows matched the request.", failures = oed_plan_failures(parsed$plan))
  }
  data <- qcew_finalize_schema(data)
  availability_plan <- parsed$plan
  required_plan_fields <- c("geography", "qcew_area", "year", "qcew_period_label")
  if (!all(required_plan_fields %in% names(availability_plan))) {
    availability_plan <- data |>
      dplyr::distinct(dplyr::across(dplyr::all_of(required_plan_fields)))
  }
  availability <- qcew_naics_availability(
    data = data,
    request_plan = availability_plan,
    naics = request$filters$naics,
    naics_match = request$filters$naics_match
  )
  new_oed_result(
    data,
    request,
    parsed$plan,
    source_metadata = list(
      naics_availability = availability,
      reconciliation = qcew_reconciliation(data)
    )
  )
}

qcew_source <- function() {
  new_oed_source(
    id = "qcew",
    dataset = "QCEW",
    discover = qcew_discover,
    open_session = qcew_open_session,
    fetch = qcew_fetch_source,
    parse = qcew_parse_source,
    finalize = qcew_finalize_source,
    default_max_age = 7
  )
}

#' Download and standardize Quarterly Census of Employment and Wages data
#' @inheritParams oed_data
#' @param geographies Geography names or QCEW area codes.
#' @param years Release years or `"all"`; NULL selects the latest release.
#' @param periods Annual or quarterly periods.
#' @param naics Optional one-to-six-digit NAICS filters.
#' @param naics_match Exact or prefix matching.
#' @param ownership,report_type,industry_level QualityInfo report selections.
#' @param industry_supersector,industry_sector,industry QualityInfo codes.
#' @export
oed_qcew <- function(years = NULL,
                     periods = "Annual",
                     geographies = "Oregon",
                     naics = NULL,
                     naics_match = c("exact", "prefix"),
                     ownership = "All Ownerships",
                     report_type = "All Industries",
                     industry_level = "Total, all industries",
                     industry_supersector = "0000",
                     industry_sector = "00",
                     industry = "0000",
                     paths = NULL,
                     destination = NULL,
                     refresh = c("auto", "always", "never"),
                     max_age = NULL,
                     max_downloads = 100L,
                     preview = FALSE,
                     offline = FALSE,
                     allow_partial = FALSE,
                     progress = FALSE,
                     timeout = 60) {
  naics_match <- match.arg(naics_match)
  if (!is.null(naics)) {
    invalid <- is.na(naics) | !grepl("^[0-9]{1,6}$", as.character(naics))
    if (any(invalid)) {
      oed_abort("oed_invalid_input", "naics values must contain one to six digits.", argument = "naics")
    }
  }
  source <- qcew_source()
  destination <- oed_cache_dir(source$dataset, destination)
  request <- new_oed_request(
    source = source$id,
    filters = list(
      years = years,
      periods = periods,
      geographies = geographies,
      naics = naics,
      naics_match = naics_match,
      ownership = ownership,
      report_type = report_type,
      industry_level = industry_level,
      industry_supersector = industry_supersector,
      industry_sector = industry_sector,
      industry = industry
    ),
    paths = paths,
    destination = destination,
    refresh = refresh,
    max_age = max_age,
    max_downloads = max_downloads,
    preview = preview,
    offline = offline,
    allow_partial = allow_partial,
    progress = progress,
    timeout = timeout
  )
  oed_load(source, request)
}

#' Discover current QCEW request options
#' @export
oed_qcew_options <- function() {
  list(
    geographies = qcew_get_geography_lookup(),
    years = qcew_get_years(),
    periods = qcew_period_lookup |>
      dplyr::distinct(dplyr::across(dplyr::all_of(c("qcew_period_code", "qcew_period_label")))),
    ownerships = qcew_ownership_lookup |>
      dplyr::distinct(dplyr::across(dplyr::all_of(c("qcew_ownership", "qcew_ownership_label")))),
    report_types = qcew_report_type_lookup |>
      dplyr::distinct(dplyr::across(dplyr::all_of(c("qcew_report_type", "qcew_report_type_label")))),
    industry_levels = qcew_industry_level_lookup |>
      dplyr::distinct(dplyr::across(dplyr::all_of("qcew_industry_level")))
  )
}
