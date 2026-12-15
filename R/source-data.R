# General QualityInfo workbook source.

data_discover <- function(request) {
  selected <- data_page_catalog(request$filters$page_url) |>
    data_select_catalog(
      category = request$filters$category,
      geographies = request$filters$geographies
    )
  missing <- is.na(selected$download_url) | !nzchar(selected$download_url)
  if (any(missing)) {
    oed_abort(
      "oed_discovery_failed",
      paste0("The data page did not expose ", sum(missing), " selected workbook link(s).")
    )
  }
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

data_parse_source <- function(path, parameters, request, plan_row) {
  data_read_workbooks(
    paths = path,
    clean = TRUE,
    file_catalog = plan_row
  )
}

data_source <- function() {
  new_oed_source(
    id = "data",
    dataset = "Data",
    discover = data_discover,
    fetch = oed_fetch_static,
    parse = data_parse_source,
    default_max_age = 30
  )
}

#' Download and standardize QualityInfo data workbooks
#'
#' @param category,geographies Catalog filters.
#' @param paths Optional local workbook paths. Local and downloaded workbooks
#'   use the same parsing and finalization pipeline.
#' @param destination Cache directory.
#' @param refresh Cache policy: `"auto"`, `"always"`, or `"never"`.
#' @param max_age Maximum accepted cache age in days.
#' @param max_downloads Maximum network downloads.
#' @param preview Return the canonical request plan without mutation.
#' @param offline Forbid network work and use the saved plan.
#' @param allow_partial Return successful rows when individual requests fail.
#' @param progress Emit concise progress messages.
#' @param timeout Per-request timeout in seconds.
#' @param page_url QualityInfo catalog URL.
#' @export
oed_data <- function(category = "industry_projections",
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
                     page_url = "https://www.qualityinfo.org/data") {
  source <- data_source()
  destination <- oed_cache_dir(source$dataset, destination)
  request <- new_oed_request(
    source = source$id,
    filters = list(
      category = category,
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

#' List the built-in QualityInfo data catalog
#' @param category,geographies Optional catalog filters.
#' @export
oed_catalog <- function(category = NULL, geographies = NULL) {
  data_select_catalog(
    oed_data_catalog(),
    category = category,
    geographies = geographies
  )
}
