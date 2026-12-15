# Local Area Unemployment Statistics source.

laus_year_bounds <- function(years) {
  if (is.null(years)) return(list(start = NULL, end = NULL))
  years <- suppressWarnings(as.integer(years))
  if (length(years) < 1L || length(years) > 2L || anyNA(years) || any(years < 1976L)) {
    oed_abort("oed_invalid_input", "years must be NULL, one year, or an inclusive two-year range.", argument = "years")
  }
  list(start = min(years), end = max(years))
}

laus_discover <- function(request) {
  bounds <- laus_year_bounds(request$filters$years)
  selected <- laus_live_catalog(
    page_url = request$filters$page_url,
    geographies = request$filters$geographies,
    start_year = bounds$start,
    end_year = bounds$end,
    download_dir = request$destination,
    seasonal_adjustment = request$filters$adjustment,
    frequency = request$filters$frequency,
    measures = request$filters$measures,
    metadata_cache_days = 7,
    refresh_metadata = request$refresh == "always",
    offline = FALSE,
    timeout_seconds = request$timeout
  )
  area_lookup <- attr(selected, "area_lookup")
  metadata <- attr(selected, "metadata")
  selected$item <- selected$file_title
  selected$parameters <- lapply(seq_len(nrow(selected)), function(i) {
    list(
      referer = request$filters$page_url,
      area_lookup = area_lookup,
      metadata = metadata
    )
  })
  selected
}

laus_open_download_context <- function(request) {
  context <- new.env(parent = emptyenv())
  context$last_download <- NULL
  context
}

laus_fetch_source <- function(row, session, request) {
  throttle <- request$filters$throttle
  if (!is.null(session$last_download) && throttle > 0) {
    elapsed <- as.numeric(difftime(Sys.time(), session$last_download, units = "secs"))
    if (elapsed < throttle) Sys.sleep(throttle - elapsed)
  }
  value <- oed_fetch_static(row, session, request)
  session$last_download <- Sys.time()
  value
}

laus_parse_source <- function(path, parameters, request, plan_row) {
  area_lookup <- request$filters$area_lookup
  if (is.null(area_lookup)) area_lookup <- parameters$area_lookup
  if (is.null(area_lookup)) area_lookup <- laus_read_area_sidecars(path)
  if (!isTRUE(parameters$local) && !is.null(area_lookup)) {
    laus_write_workbook_sidecar(path, area_lookup = area_lookup, request = plan_row)
  }
  laus_read_workbooks(
    paths = path,
    geographies = request$filters$geographies,
    area_lookup = area_lookup,
    seasonal_adjustment = request$filters$adjustment,
    frequency = request$filters$frequency
  )
}

laus_source_metadata <- function(data, parsed) {
  monthly_dates <- if (all(c("year", "month") %in% names(data))) {
    as.Date(sprintf("%04d-%02d-01", data$year, data$month))
  } else {
    as.Date(character())
  }
  monthly_dates <- sort(unique(monthly_dates[!is.na(monthly_dates)]))
  missing_months <- if (length(monthly_dates) > 1L) {
    setdiff(seq(min(monthly_dates), max(monthly_dates), by = "month"), monthly_dates)
  } else {
    as.Date(character())
  }
  measure_columns <- grep(
    "^(sa|nsa)_(ur|lf|unemployed|employed)$",
    names(data),
    value = TRUE
  )
  if (length(measure_columns) > 0L && nrow(data) > 0L) {
    observation_dates <- as.Date(sprintf("%04d-%02d-01", data$year, data$month))
    explicit_missing <- observation_dates[rowSums(!is.na(data[measure_columns])) == 0L]
    missing_months <- sort(unique(c(missing_months, explicit_missing[!is.na(explicit_missing)])))
  }
  list(
    missing_months = format(missing_months, "%Y-%m"),
    parsed_workbooks = sum(parsed$plan$status == "parsed"),
    rows = nrow(data)
  )
}

laus_finalize_source <- function(parsed, request, source) {
  raw <- dplyr::bind_rows(parsed$data)
  raw <- laus_pivot_measures(raw)
  bounds <- laus_year_bounds(request$filters$years)
  range <- if (is.null(bounds$start)) NULL else list(start = bounds$start, end = bounds$end)
  raw <- laus_filter_year_range(raw, range)
  data <- laus_compact_table(
    raw,
    seasonal_adjustment = request$filters$adjustment,
    frequency = request$filters$frequency,
    measures = request$filters$measures,
    metadata = FALSE
  )
  new_oed_result(
    data,
    request,
    parsed$plan,
    source_metadata = laus_source_metadata(data, parsed)
  )
}

laus_source <- function() {
  new_oed_source(
    id = "laus",
    dataset = "LAUS",
    discover = laus_discover,
    open_session = laus_open_download_context,
    fetch = laus_fetch_source,
    parse = laus_parse_source,
    finalize = laus_finalize_source,
    default_max_age = 1
  )
}

#' Download and standardize Local Area Unemployment Statistics
#' @inheritParams oed_data
#' @param geographies Geography names or QualityInfo area codes. NULL selects
#'   all discoverable geographies in live mode.
#' @param years NULL, one year, or an inclusive two-year range.
#' @param adjustment Seasonal-adjustment selection.
#' @param frequency `"monthly"`, `"annual"`, or both.
#' @param measures Requested LAUS measures.
#' @param area_lookup Optional data frame with `name` and `code` columns.
#' @param throttle Minimum seconds between downloads.
#' @param page_url QualityInfo LAUS URL.
#' @export
oed_laus <- function(geographies = NULL,
                     years = NULL,
                     adjustment = "seasonally adjusted",
                     frequency = "monthly",
                     measures = c("unemployment_rate", "labor_force", "unemployed", "employed"),
                     area_lookup = NULL,
                     throttle = 0.25,
                     paths = NULL,
                     destination = NULL,
                     refresh = c("auto", "always", "never"),
                     max_age = NULL,
                     max_downloads = 10L,
                     preview = FALSE,
                     offline = FALSE,
                     allow_partial = FALSE,
                     progress = FALSE,
                     timeout = 60,
                     page_url = "https://www.qualityinfo.org/uesti") {
  if (length(throttle) != 1L || !is.numeric(throttle) || !is.finite(throttle) || throttle < 0) {
    oed_abort("oed_invalid_input", "throttle must be one non-negative number.", argument = "throttle")
  }
  source <- laus_source()
  destination <- oed_cache_dir(source$dataset, destination)
  request <- new_oed_request(
    source = source$id,
    filters = list(
      geographies = geographies,
      years = years,
      adjustment = adjustment,
      frequency = frequency,
      measures = measures,
      area_lookup = area_lookup,
      throttle = throttle,
      page_url = page_url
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

#' Discover current LAUS geographies and years
#' @param page_url QualityInfo LAUS URL.
#' @export
oed_laus_options <- function(page_url = "https://www.qualityinfo.org/uesti") {
  config <- laus_live_page_config(page_url)
  list(
    geographies = laus_live_areas(config) |>
      dplyr::select(dplyr::all_of(c("name", "code"))),
    years = laus_live_available_years(config),
    page_url = page_url
  )
}
