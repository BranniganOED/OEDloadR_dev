# Interactive Industry Profile and Business List sources.

reports_prepare_plan <- function(selected, request) {
  selected$destination_path <- vapply(
    selected$file_title,
    oed_workbook_path,
    character(1),
    destination = request$destination
  )
  selected$item <- selected$file_title
  selected$parameters <- lapply(seq_len(nrow(selected)), function(i) {
    list(referer = request$filters$page_url)
  })
  selected
}

iprofile_discover <- function(request) {
  data_iprofile_catalog(
    page_url = request$filters$page_url,
    geographies = request$filters$geographies,
    industries = request$filters$industries,
    timeout_seconds = request$timeout
  ) |>
    reports_prepare_plan(request)
}

business_discover <- function(request) {
  data_business_catalog(
    page_url = request$filters$page_url,
    name = request$filters$name,
    geographies = request$filters$geographies,
    naics = request$filters$naics,
    ownership = request$filters$ownership,
    max_rows = request$filters$max_rows,
    timeout_seconds = request$timeout
  ) |>
    reports_prepare_plan(request)
}

reports_open_session <- function(request) {
  oed_open_page_session(request$filters$page_url, request$timeout)
}

iprofile_parse_source <- function(path, parameters, request, plan_row) {
  data_read_specialized_workbooks(
    paths = path,
    clean = TRUE,
    file_catalog = plan_row,
    parser = iprofile_parse_matrix
  )
}

business_parse_source <- function(path, parameters, request, plan_row) {
  data_read_specialized_workbooks(
    paths = path,
    clean = TRUE,
    file_catalog = plan_row,
    parser = business_parse_matrix
  )
}

iprofile_source <- function() {
  new_oed_source(
    id = "industry_profiles",
    dataset = "Industry Profiles",
    discover = iprofile_discover,
    open_session = reports_open_session,
    fetch = oed_fetch_session,
    parse = iprofile_parse_source,
    default_max_age = 30
  )
}

business_source <- function() {
  new_oed_source(
    id = "businesses",
    dataset = "Businesses",
    discover = business_discover,
    open_session = reports_open_session,
    fetch = oed_fetch_session,
    parse = business_parse_source,
    default_max_age = 30
  )
}

#' Download and standardize Industry Profile reports
#' @inheritParams oed_data
#' @param geographies Geography names or 10-digit QualityInfo area codes.
#' @param industries Industry names or six-digit codes.
#' @param page_url QualityInfo Industry Profile URL.
#' @export
oed_industry_profiles <- function(geographies = "Oregon",
                                  industries = "000000",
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
                                   page_url = "https://www.qualityinfo.org/lipro") {
  source <- iprofile_source()
  destination <- oed_cache_dir(source$dataset, destination)
  request <- new_oed_request(
    source = source$id,
    filters = list(
      geographies = geographies,
      industries = industries,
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

#' Download and standardize Business List reports
#' @inheritParams oed_data
#' @param name Optional business-name search text.
#' @param geographies Geography names or 10-digit QualityInfo area codes.
#' @param naics Optional two-to-six-digit industry codes.
#' @param ownership One ownership category.
#' @param max_rows Maximum report rows, from 1 through 35,000.
#' @param page_url QualityInfo Business List URL.
#' @export
oed_businesses <- function(name = NULL,
                           geographies = "Oregon",
                           naics = NULL,
                           ownership = "All Ownerships",
                           max_rows = 35000L,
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
                           page_url = "https://www.qualityinfo.org/blist") {
  source <- business_source()
  destination <- oed_cache_dir(source$dataset, destination)
  request <- new_oed_request(
    source = source$id,
    filters = list(
      name = name,
      geographies = geographies,
      naics = naics,
      ownership = ownership,
      max_rows = max_rows,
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
