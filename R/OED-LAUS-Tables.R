# Local Area Unemployment Statistics (LAUS) download and parsing.
#
# Local workbooks are parsed from the QualityInfo LAUS schema. Live mode reads
# the report endpoint and lookup services exposed by /uesti, then downloads
# the returned Excel workbook.

# Public LAUS loader. Paths reads local workbooks; Urls accepts explicit
# workbook links; otherwise the function builds a live portlet request.
#' Acquire and standardize Local Area Unemployment Statistics
#'
#' @param Geographies Geography names or QualityInfo area codes. `NULL` selects
#'   all available areas in live mode.
#' @param Paths Existing LAUS workbooks.
#' @param Urls Optional named explicit workbook URLs.
#' @param DownloadDir Persistent cache directory.
#' @param Overwrite Force refresh of existing workbooks; retained as an alias
#'   for `Refresh = "always"`.
#' @param Refresh Cache policy: `"auto"`, `"always"`, or `"never"`.
#' @param MaxAge Maximum cache age in days for `Refresh = "auto"`. `NULL` uses
#'   the LAUS default of one day. `CacheMaxAgeDays` remains a compatibility alias.
#' @param PreviewOnly Return a mutation-free request plan.
#' @param MaxDownloads Maximum actual network downloads.
#' @param Sheets Optional workbook sheets.
#' @param PageUrl QualityInfo LAUS page.
#' @param StartYear,EndYear Optional inclusive year range. Supply both or
#'   neither; the range is enforced in local, explicit-URL, cached, and live
#'   modes.
#' @param CacheMaxAgeDays Freshness limit for rolling monthly requests.
#' @param ThrottleSeconds Minimum delay between real downloads.
#' @param MetadataCacheDays Freshness limit for live metadata.
#' @param RefreshMetadata Force metadata refresh unless offline.
#' @param AreaLookup Data frame with `name` and `code` columns.
#' @param SeasonalAdjustment Seasonally adjusted, not seasonally adjusted, or both.
#' @param Frequency Monthly, annual, or both.
#' @param Measures Requested LAUS measures.
#' @param metadata Retain workbook/date/frequency metadata columns.
#' @param Offline Forbid network access and require valid cached inputs.
#' @param allow_partial Permit an explicitly warned partial download result.
#' @param progress Emit concise progress messages.
#' @param TimeoutSeconds Per-request timeout.
#' @return An `oed_laus` tibble or request-plan tibble.
#' @export
OED_LAUS_Table <- function(Geographies = NULL,
                           Paths = NULL,
                           Urls = NULL,
                           DownloadDir = NULL,
                           Overwrite = FALSE,
                           Refresh = c("auto", "always", "never"),
                           MaxAge = NULL,
                           PreviewOnly = FALSE,
                           MaxDownloads = 10,
                           Sheets = NULL,
                           PageUrl = "https://www.qualityinfo.org/uesti",
                           StartYear = NULL,
                           EndYear = NULL,
                           CacheMaxAgeDays = 1,
                           ThrottleSeconds = 0.25,
                           MetadataCacheDays = 7,
                           RefreshMetadata = FALSE,
                           AreaLookup = NULL,
                           SeasonalAdjustment = "seasonally adjusted",
                           Frequency = "monthly",
                           Measures = c(
                             "unemployment_rate",
                             "labor_force",
                             "unemployed",
                             "employed"
                           ),
                           metadata = FALSE,
                           Offline = FALSE,
                           allow_partial = FALSE,
                           progress = FALSE,
                           TimeoutSeconds = 60) {
  Refresh <- oed_refresh_policy(Refresh, Overwrite)
  DownloadDir <- oed_dataset_download_dir("LAUS", DownloadDir)
  year_range <- laus_resolve_year_range(StartYear, EndYear)
  effective_max_age <- if (is.null(MaxAge)) CacheMaxAgeDays else MaxAge
  effective_max_age <- oed_cache_max_age("LAUS", effective_max_age)
  MaxDownloads <- oed_validate_download_limit(MaxDownloads, "MaxDownloads")
  if (length(ThrottleSeconds) != 1L || !is.numeric(ThrottleSeconds) ||
      !is.finite(ThrottleSeconds) || ThrottleSeconds < 0) {
    oed_abort(
      "oed_invalid_input",
      "ThrottleSeconds must be one non-negative number.",
      argument = "ThrottleSeconds"
    )
  }
  if (!is.null(Paths)) {
    plan <- oed_local_path_plan(Paths, "OED_LAUS_Table")
    if (isTRUE(PreviewOnly)) return(plan)
    area_lookup <- data_or(AreaLookup, laus_read_area_sidecars(Paths))
    raw_result <- laus_read_workbooks(
      Paths = Paths,
      Sheets = Sheets,
      Geographies = Geographies,
      AreaLookup = area_lookup,
      SeasonalAdjustment = SeasonalAdjustment,
      Frequency = Frequency
    )
    raw_result <- laus_filter_year_range(raw_result, year_range)
    result <- laus_compact_table(
      raw_result,
      SeasonalAdjustment = SeasonalAdjustment,
      Frequency = Frequency,
      Measures = Measures,
      Metadata = metadata
    )
    result <- oed_attach_download_diagnostics(
      result,
      command = "OED_LAUS_Table",
      plan = plan
    )
    result <- laus_attach_laus_diagnostics(
      result,
      plan = plan,
      parsing = list(
        workbooks = length(Paths),
        rows = nrow(raw_result),
        area_codes_recovered = sum(!is.na(raw_result$area_code)),
        frequencies = unique(raw_result$frequency),
        seasonal_adjustments = unique(raw_result$seasonal_adjustment)
      )
    )
    class(result) <- unique(c("oed_laus", class(result)))
    return(result)
  }

  selected <- if (!is.null(Urls)) {
    laus_explicit_catalog(
      PageUrl = PageUrl,
      Urls = Urls,
      DownloadDir = DownloadDir,
      Overwrite = Overwrite
    )
  } else {
    laus_live_catalog(
      PageUrl = PageUrl,
      Geographies = Geographies,
      StartYear = StartYear,
      EndYear = EndYear,
      DownloadDir = DownloadDir,
      SeasonalAdjustment = SeasonalAdjustment,
      Frequency = Frequency,
      Measures = Measures,
      CacheMaxAgeDays = CacheMaxAgeDays,
      Overwrite = Refresh == "always",
      MetadataCacheDays = MetadataCacheDays,
      RefreshMetadata = RefreshMetadata,
      Offline = Offline
    )
  }
  selected <- oed_apply_cache_policy(
    selected,
    dataset = "LAUS",
    Refresh = Refresh,
    MaxAge = effective_max_age
  )
  live_metadata <- attr(selected, "metadata")
  planned_lookup <- attr(selected, "area_lookup")
  area_lookup <- data_or(AreaLookup, planned_lookup)
  selected$page_url <- PageUrl
  selected <- oed_prepare_plan(selected, "OED_LAUS_Table")
  selected <- dplyr::relocate(selected, "command", "page_url")
  if (isTRUE(PreviewOnly)) return(selected)
  if (!isTRUE(Offline)) oed_write_manifest(selected, DownloadDir, "OED_LAUS_Table")

  network_count <- sum(oed_network_required(selected$download_status))
  if (is.finite(MaxDownloads) && network_count > MaxDownloads) {
    stop(
      "OED_LAUS_Table would download ", network_count,
      " QualityInfo Excel files. Provide fewer Urls, set PreviewOnly = TRUE, ",
      "or raise MaxDownloads.",
      call. = FALSE
    )
  }

  last_download <- NULL
  execution <- oed_run_download_plan(
    selected,
    command = "OED_LAUS_Table",
    offline = Offline,
    allow_partial = allow_partial,
    progress = progress,
    download_one = function(i) {
      if (!is.null(last_download) && ThrottleSeconds > 0) {
        elapsed <- as.numeric(difftime(Sys.time(), last_download, units = "secs"))
        if (elapsed < ThrottleSeconds) Sys.sleep(ThrottleSeconds - elapsed)
      }
      value <- data_download_one(
        selected$download_url[i],
        selected$destination_path[i],
        Overwrite = isTRUE(Overwrite) || selected$download_status[i] == "stale",
        DataUrl = PageUrl,
        TimeoutSeconds = TimeoutSeconds
      )
      last_download <<- Sys.time()
      value
    }
  )
  downloaded <- dplyr::mutate(execution$plan, path = execution$paths)
  if (!isTRUE(Offline)) oed_write_manifest(downloaded, DownloadDir, "OED_LAUS_Table")
  downloaded_now <- which(downloaded$download_status == "downloaded")
  if (!is.null(area_lookup)) {
    for (i in downloaded_now) {
      laus_write_workbook_sidecar(
        downloaded$path[i],
        AreaLookup = area_lookup,
        Request = downloaded[i, , drop = FALSE]
      )
    }
  }
  successful <- downloaded$download_status != "failed"
  if (is.null(area_lookup)) {
    area_lookup <- laus_read_area_sidecars(downloaded$path[successful])
  }
  read_geographies <- Geographies
  raw_result <- laus_read_workbooks(
    Paths = downloaded$path[successful],
    Sheets = Sheets,
    Geographies = read_geographies,
    AreaLookup = area_lookup,
    SeasonalAdjustment = SeasonalAdjustment,
    Frequency = Frequency
  )
  raw_result <- laus_filter_year_range(raw_result, year_range)
  result <- laus_compact_table(
    raw_result,
    SeasonalAdjustment = SeasonalAdjustment,
    Frequency = Frequency,
    Measures = Measures,
    Metadata = metadata
  )
  result <- oed_attach_download_diagnostics(
    result,
    command = "OED_LAUS_Table",
    plan = downloaded,
    failed_requests = execution$failures
  )
  result <- laus_attach_laus_diagnostics(
    result,
    plan = downloaded,
    metadata = live_metadata,
    parsing = list(
      workbooks = length(unique(downloaded$path)),
      rows = nrow(raw_result),
      geographies = dplyr::n_distinct(raw_result$geography),
      area_codes_recovered = sum(!is.na(raw_result$area_code)),
      frequencies = sort(unique(raw_result$frequency)),
      seasonal_adjustments = sort(unique(raw_result$seasonal_adjustment)),
      latest_month = if (any(raw_result$frequency == "monthly")) {
        max(raw_result$date[raw_result$frequency == "monthly"], na.rm = TRUE)
      } else {
        as.Date(NA)
      }
    )
  )
  class(result) <- unique(c("oed_laus", class(result)))
  result
}
