# Shared helpers for QualityInfo's static workbook catalogs and downloads.
#
# OED_Data selects workbooks from the public /data page, downloads them with
# caching and overwrite controls, and optionally performs generic spreadsheet
# cleanup. OED_IProfile and OED_Businesses reuse the same workflow for pages
# that expose direct workbook links.

data_or <- function(x, y) {
  if (is.null(x) || length(x) == 0) {
    return(y)
  }

  x
}

data_clean_names <- function(x) {
  names <- x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_lower() |>
    str_replace_all("[^a-z0-9]+", "_") |>
    str_replace_all("^_|_$", "")

  blank_names <- !nzchar(names) | is.na(names)
  names[blank_names] <- paste0("blank_", seq_len(sum(blank_names)))
  make.unique(names, sep = "_")
}

data_is_xlsx <- function(path) {
  oed_xlsx_is_valid(path)
}

# QualityInfo occasionally responds slowly or transiently with a server error.
# Retry idempotent page, service, and workbook requests a small number of times
# while leaving the source-specific request construction to each loader.
oed_request_perform <- function(req,
                                path = NULL,
                                max_tries = 3L,
                                timeout_seconds = 60) {
  req <- req |>
    httr2::req_timeout(seconds = timeout_seconds) |>
    httr2::req_retry(
      max_tries = max_tries,
      retry_on_failure = TRUE,
      backoff = function(tries) min(2^(tries - 1), 8)
    )

  if (is.null(path)) {
    return(httr2::req_perform(req))
  }

  httr2::req_perform(req, path = path)
}

oed_download_diagnostics <- function(command, plan, failed_requests = NULL) {
  status <- if ("download_status" %in% names(plan)) {
    as.character(plan$download_status)
  } else {
    character()
  }

  failures <- oed_normalize_failures(failed_requests)
  # Diagnostics are attached after execution, when planned/stale requests have
  # become downloaded/failed. Count both pre- and post-execution network states
  # so this field records the work represented by the plan rather than only
  # requests that remain pending.
  network_states <- oed_network_required(status) |
    status %in% c("downloaded", "failed", "stale_cache_used")
  structure(list(
    command = command,
    files_requested = nrow(plan),
    network_downloads_planned = sum(network_states, na.rm = TRUE),
    files_downloaded = sum(status == "downloaded", na.rm = TRUE),
    files_reused = sum(status %in% c("cached", "stale_cache_used"), na.rm = TRUE),
    files_stale = sum(status %in% c("stale", "stale_cache_used"), na.rm = TRUE),
    files_failed = nrow(failures),
    failed_requests = failures,
    generated_at = Sys.time()
  ), class = c("oed_diagnostics", "list"))
}

oed_attach_download_diagnostics <- function(data,
                                            command,
                                            plan,
                                            failed_requests = NULL) {
  attr(data, "download_plan") <- plan
  attr(data, "download_diagnostics") <- oed_download_diagnostics(
    command = command,
    plan = plan,
    failed_requests = failed_requests
  )
  attr(data, "oed_failures") <- oed_normalize_failures(failed_requests)
  data
}

#' Extract loader diagnostics
#'
#' @param x An object returned by an OEDloadR loader.
#' @return A structured `oed_diagnostics` list, or `NULL` for an unrelated object.
#' @export
OED_Diagnostics <- function(x) {
  attr(x, "download_diagnostics")
}

data_safe_filename <- function(file_title) {
  oed_portable_filename(file_title, key = file_title, extension = ".xlsx")
}

data_destination_path <- function(file_title, DownloadDir) {
  file.path(DownloadDir, data_safe_filename(file_title))
}

data_download_one <- function(download_url,
                              destination_path,
                              Overwrite = FALSE,
                              DataUrl = "https://www.qualityinfo.org/data",
                              TimeoutSeconds = 60) {
  dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(destination_path) && !isTRUE(Overwrite)) {
    if (!data_is_xlsx(destination_path)) {
      stop(
        "Existing file is not an xlsx workbook: ", destination_path,
        ". Remove it or set Overwrite = TRUE.",
        call. = FALSE
      )
    }

    return(destination_path)
  }

  req <- request(download_url) |>
    req_headers(
      Referer = DataUrl,
      Accept = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet,*/*"
    ) |>
    req_user_agent(oed_user_agent())

  oed_atomic_replace(
    destination_path,
    writer = function(path) {
      oed_request_perform(req, path = path, timeout_seconds = TimeoutSeconds)
    },
    validator = oed_xlsx_is_valid
  )

  destination_path
}

# Generic workbook cleaning starts by locating the first dense header area.
# Specialized loaders use stricter schema-aware header detection.
#' Download or read QualityInfo data workbooks
#'
#' @param Category,Geographies Catalog selectors. Use `OED_Data(List = TRUE)`
#'   to inspect supported values.
#' @param DownloadDir Directory for persistent workbook and manifest caches.
#'   `NULL` uses the shared OEDloadR data root.
#' @param Overwrite Force a validated cache refresh; retained as an alias for
#'   `Refresh = "always"`.
#' @param Refresh Cache policy: `"auto"`, `"always"`, or `"never"`.
#' @param MaxAge Maximum cache age in days for `Refresh = "auto"`. `NULL` uses
#'   the dataset default (30 days for general data workbooks).
#' @param Read Read selected workbooks after acquisition.
#' @param Clean Apply conservative generic column cleaning.
#' @param PreviewOnly Return the request plan without filesystem or network mutation.
#' @param List Return the built-in discoverability catalog.
#' @param MaxDownloads Maximum number of actual network downloads.
#' @param Paths Existing workbook paths; bypasses discovery and downloading.
#' @param Sheets Optional sheet names to read.
#' @param DataUrl QualityInfo data catalog URL.
#' @param Offline Forbid network access and require a valid saved plan/cache.
#' @param allow_partial Return successful requests when some fail, with a
#'   typed warning and details from [OED_Failures()].
#' @param progress Emit concise progress messages.
#' @param TimeoutSeconds Per-request timeout.
#' @return A tibble, or a request-plan tibble when `PreviewOnly = TRUE`.
#' @export
OED_Data <- function(Category = NULL,
                     Geographies = NULL,
                     DownloadDir = NULL,
                     Overwrite = FALSE,
                     Refresh = c("auto", "always", "never"),
                     MaxAge = NULL,
                     Read = TRUE,
                     Clean = TRUE,
                     PreviewOnly = FALSE,
                     List = FALSE,
                     MaxDownloads = 10,
                     Paths = NULL,
                     Sheets = NULL,
                     DataUrl = "https://www.qualityinfo.org/data",
                     Offline = FALSE,
                     allow_partial = FALSE,
                     progress = FALSE,
                     TimeoutSeconds = 60) {
  Refresh <- oed_refresh_policy(Refresh, Overwrite)
  DownloadDir <- oed_dataset_download_dir("Data", DownloadDir)
  MaxDownloads <- oed_validate_download_limit(MaxDownloads, "MaxDownloads")
  if (isTRUE(List)) {
    return(data_select_catalog(oed_data_catalog(), Category = Category, Geographies = Geographies))
  }

  # A bare OED_Data() call should be useful without attempting the entire
  # Oregon catalog. Explicit NULL values still request all matching entries.
  if (missing(Category) && missing(Geographies)) {
    Category <- "industry_projections"
    Geographies <- "Oregon"
  }

  if (!is.null(Paths)) {
    plan <- oed_local_path_plan(Paths, "OED_Data")
    if (isTRUE(PreviewOnly)) return(plan)
    if (!isTRUE(Read)) {
      return(oed_attach_download_diagnostics(
        plan,
        command = "OED_Data",
        plan = plan
      ))
    }
    result <- data_read_workbooks(Paths, Sheets = Sheets, Clean = Clean)
    return(oed_attach_download_diagnostics(
      result,
      command = "OED_Data",
      plan = plan
    ))
  }

  selected <- if (isTRUE(Offline)) {
    oed_read_manifest(DownloadDir, "OED_Data") |>
      data_select_catalog(Category = Category, Geographies = Geographies)
  } else {
    data_page_catalog(DataUrl) |>
      data_select_catalog(Category = Category, Geographies = Geographies)
  }

  missing_links <- selected |>
    filter(is.na(.data$download_url) | !nzchar(.data$download_url))

  if (nrow(missing_links) > 0) {
    stop(
      "Could not find downloadable QualityInfo links for ",
      nrow(missing_links),
      " selected file(s). Run OED_Data(List = TRUE) to inspect the built-in catalog, ",
      "or check the data page for changed titles.",
      call. = FALSE
    )
  }

  selected$destination_path <- unname(vapply(
    selected$file_title,
    data_destination_path,
    character(1),
    DownloadDir = DownloadDir
  ))
  selected <- oed_apply_cache_policy(
    selected,
    dataset = "Data",
    Refresh = Refresh,
    MaxAge = MaxAge
  )
  selected <- oed_prepare_plan(selected, "OED_Data")
  if (isTRUE(PreviewOnly)) {
    return(selected)
  }
  if (!isTRUE(Offline)) oed_write_manifest(selected, DownloadDir, "OED_Data")

  network_count <- sum(oed_network_required(selected$download_status))
  if (is.finite(MaxDownloads) && network_count > MaxDownloads) {
    stop(
      "This call would download ", network_count, " QualityInfo Excel files. ",
      "Narrow Category or Geographies, set PreviewOnly = TRUE, or raise MaxDownloads.",
      call. = FALSE
    )
  }

  execution <- oed_run_download_plan(
    selected,
    command = "OED_Data",
    offline = Offline,
    allow_partial = allow_partial,
    progress = progress,
    download_one = function(i) {
      data_download_one(
        download_url = selected$download_url[i],
        destination_path = selected$destination_path[i],
        Overwrite = selected$download_status[i] == "stale",
        DataUrl = DataUrl,
        TimeoutSeconds = TimeoutSeconds
      )
    }
  )
  downloaded <- mutate(execution$plan, path = execution$paths)
  if (!isTRUE(Offline)) oed_write_manifest(downloaded, DownloadDir, "OED_Data")

  if (!isTRUE(Read)) {
    return(oed_attach_download_diagnostics(
      downloaded,
      command = "OED_Data",
      plan = downloaded,
      failed_requests = execution$failures
    ))
  }

  successful <- downloaded$download_status != "failed"
  result <- data_read_workbooks(
    Paths = downloaded$path[successful],
    Sheets = Sheets,
    Clean = Clean,
    file_catalog = downloaded[successful, , drop = FALSE]
  )
  oed_attach_download_diagnostics(
    result,
    command = "OED_Data",
    plan = downloaded,
    failed_requests = execution$failures
  )
}
