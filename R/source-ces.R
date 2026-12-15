# Current Employment Statistics source.

ces_discover <- function(request) {
  geographies <- ces_select_geographies(request$filters$geographies)
  geographies$download_url <- request$filters$page_url
  geographies$destination_path <- vapply(
    paste("CES", geographies$geography),
    oed_workbook_path,
    character(1),
    destination = request$destination
  )
  geographies$item <- basename(geographies$destination_path)
  geographies$parameters <- lapply(seq_len(nrow(geographies)), function(i) {
    list(geography = geographies[i, c(
      "geo_type", "area_type", "geography", "geo_code", "ces_area"
    ), drop = FALSE])
  })
  geographies
}

ces_open_session <- function(request) {
  session <- oed_open_page_session(request$filters$page_url, request$timeout)
  fallback <- ces_portlet_fallback()
  session$portlet_id <- oed_discover_portlet_id(
    response = session$response,
    pattern = "QiDatatoolCes_INSTANCE_[A-Za-z0-9]+",
    fallback_id = fallback$id,
    fallback_registry_version = fallback$registry_version
  )
  session
}

ces_fetch_source <- function(row, session, request) {
  if (is.null(session) || is.null(session$cookie_file) || is.null(session$portlet_id)) {
    oed_abort("oed_invalid_session", "A CES page session is required for this download.")
  }
  geography <- row$parameters[[1L]]$geography
  req <- httr2::request(request$filters$page_url) |>
    httr2::req_url_query(
      p_p_id = session$portlet_id,
      p_p_lifecycle = 2,
      p_p_state = "normal",
      p_p_mode = "view",
      p_p_resource_id = "getReportXlsx",
      p_p_cacheability = "cacheLevelPage",
      rt = 6,
      cesSeries = "or",
      cesCode = "00000000",
      cesArea = geography$ces_area[[1L]],
      cesYear = 2019,
      cesSeasAdj = 1
    ) |>
    httr2::req_headers(
      Referer = session$page_url,
      Accept = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet,*/*"
    ) |>
    httr2::req_user_agent(oed_user_agent()) |>
    httr2::req_options(
      cookiejar = session$cookie_file,
      cookiefile = session$cookie_file
    )
  oed_atomic_replace(
    row$destination_path[[1L]],
    writer = function(path) {
      oed_request_perform(req, path = path, timeout_seconds = request$timeout)
    },
    validator = oed_validate_xlsx
  )
  row$destination_path[[1L]]
}

ces_parse_source <- function(path, parameters, request, plan_row) {
  geography <- if (isTRUE(parameters$local)) NULL else parameters$geography
  ces_read_workbook(path, request$filters$type, geography)
}

ces_finalize_source <- function(parsed, request, source) {
  data <- dplyr::bind_rows(parsed$data) |>
    dplyr::arrange(.data$geography, .data$series, .data$date)
  if (nrow(data) == 0L) {
    oed_abort(
      "oed_no_data",
      "No CES observations matched the request.",
      failures = oed_plan_failures(parsed$plan)
    )
  }
  new_oed_result(
    data,
    request,
    parsed$plan,
    source_metadata = list(
      table_type = request$filters$type,
      geographies = sort(unique(data$geography)),
      rows = nrow(data)
    )
  )
}

ces_source <- function() {
  new_oed_source(
    id = "ces",
    dataset = "CES",
    discover = ces_discover,
    open_session = ces_open_session,
    fetch = ces_fetch_source,
    parse = ces_parse_source,
    finalize = ces_finalize_source,
    default_max_age = 1
  )
}

#' Download and standardize Current Employment Statistics data
#'
#' @inheritParams oed_data
#' @param type One of `"annual"`, `"seasonally adjusted"`, or
#'   `"not seasonally adjusted"`.
#' @param geographies Geography names or QualityInfo CES area codes. `NULL`
#'   selects every available geography.
#' @param page_url QualityInfo CES URL.
#' @return A tibble with one employment observation per geography, series, and
#'   date, plus the standard OEDloadR result metadata.
#' @export
oed_ces <- function(type = c(
                      "annual",
                      "seasonally adjusted",
                      "not seasonally adjusted"
                    ),
                    geographies = "Oregon",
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
                    page_url = "https://www.qualityinfo.org/ceest") {
  type <- match.arg(type)
  source <- ces_source()
  destination <- oed_cache_dir(source$dataset, destination)
  request <- new_oed_request(
    source = source$id,
    filters = list(
      type = type,
      geographies = geographies,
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

#' List Current Employment Statistics request options
#' @export
oed_ces_options <- function() {
  list(
    geographies = ces_geography_lookup(),
    types = ces_type_lookup()
  )
}
