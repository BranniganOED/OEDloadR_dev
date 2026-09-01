# Shared page-workbook acquisition used by Industry Profile and Business List.

data_page_workbook_catalog <- function(PageUrl, Urls = NULL) {
  if (!is.null(Urls)) {
    if (length(Urls) == 0 || anyNA(Urls)) {
      stop("Urls must contain at least one non-missing workbook URL.", call. = FALSE)
    }

    if (any(!stringr::str_detect(as.character(Urls), "^https?://"))) {
      stop("Urls must contain absolute HTTP(S) workbook URLs.", call. = FALSE)
    }

    labels <- names(Urls)
    Urls <- as.character(Urls)
    if (is.null(labels)) {
      labels <- rep("", length(Urls))
    }

    fallback <- Urls |>
      stringr::str_remove("[?#].*$") |>
      basename() |>
      utils::URLdecode() |>
      tools::file_path_sans_ext()

    labels[is.na(labels) | !nzchar(stringr::str_squish(labels))] <- fallback[
      is.na(labels) | !nzchar(stringr::str_squish(labels))
    ]
    blank <- is.na(labels) | !nzchar(stringr::str_squish(labels))
    labels[blank] <- paste("QualityInfo workbook", which(blank))

    return(tibble::tibble(
      file_title = labels,
      download_url = Urls,
      data_link_label = labels
    ))
  }

  html <- request(PageUrl) |>
    req_user_agent("Mozilla/5.0") |>
    oed_request_perform() |>
    httr2::resp_body_string()

  links <- data_extract_links(html, PageUrl)
  keep <- stringr::str_detect(
    links$download_url,
    stringr::regex("\\.xlsx(?:[?#].*)?$|getReportXlsx", ignore_case = TRUE)
  ) | stringr::str_detect(
    links$data_link_label,
    stringr::regex("\\.xlsx$|download.*excel|excel.*download", ignore_case = TRUE)
  )
  links <- links[keep, , drop = FALSE]

  if (nrow(links) == 0) {
    stop(
      "No direct Excel workbook links were found on ", PageUrl, ". ",
      "The page may use an interactive request rather than static links. ",
      "Provide already-downloaded Paths or explicit workbook Urls.",
      call. = FALSE
    )
  }

  fallback <- links$download_url |>
    stringr::str_remove("[?#].*$") |>
    basename() |>
    utils::URLdecode() |>
    tools::file_path_sans_ext()
  titles <- stringr::str_squish(links$data_link_label)
  titles[is.na(titles) | !nzchar(titles)] <- fallback[is.na(titles) | !nzchar(titles)]
  blank <- is.na(titles) | !nzchar(titles)
  titles[blank] <- paste("QualityInfo workbook", which(blank))

  tibble::tibble(
    file_title = titles,
    download_url = links$download_url,
    data_link_label = links$data_link_label
  ) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("download_url")), .keep_all = TRUE)
}

# Run the shared page-link workflow used by the static IProfile and Business
# List pages. Interactive report pages require a specialized loader instead.
data_page_workbooks <- function(Command,
                                PageUrl,
                                Paths = NULL,
                                Urls = NULL,
                                DownloadDir,
                                Overwrite = FALSE,
                                Refresh = c("auto", "always", "never"),
                                MaxAge = NULL,
                                Dataset,
                                Read = TRUE,
                                Clean = TRUE,
                                PreviewOnly = FALSE,
                                MaxDownloads = 10,
                                Sheets = NULL,
                                Offline = FALSE,
                                allow_partial = FALSE,
                                progress = FALSE,
                                TimeoutSeconds = 60,
                                Catalog = NULL,
                                Reader = data_read_workbooks) {
  MaxDownloads <- oed_validate_download_limit(MaxDownloads, "MaxDownloads")
  if (!is.null(Paths)) {
    plan <- oed_local_path_plan(Paths, Command)
    if (isTRUE(PreviewOnly)) return(plan)
    if (!isTRUE(Read)) {
      return(oed_attach_download_diagnostics(
        plan,
        command = Command,
        plan = plan
      ))
    }
    result <- Reader(Paths, Sheets = Sheets, Clean = Clean)
    return(oed_attach_download_diagnostics(
      result,
      command = Command,
      plan = plan
    ))
  }

  selected <- if (isTRUE(Offline) && is.null(Urls)) {
    oed_read_manifest(DownloadDir, Command)
  } else if (!is.null(Urls)) {
    data_page_workbook_catalog(PageUrl = PageUrl, Urls = Urls)
  } else if (is.function(Catalog)) {
    Catalog()
  } else {
    data_page_workbook_catalog(PageUrl = PageUrl)
  }
  if (!"request_type" %in% names(selected)) selected$request_type <- "static"
  selected$destination_path <- unname(vapply(
    selected$file_title,
    data_destination_path,
    character(1),
    DownloadDir = DownloadDir
  ))
  selected$page_url <- PageUrl
  selected <- oed_apply_cache_policy(
    selected,
    dataset = Dataset,
    Refresh = Refresh,
    Overwrite = Overwrite,
    MaxAge = MaxAge
  )
  selected <- oed_prepare_plan(selected, Command)
  selected <- dplyr::relocate(selected, "command", "page_url")
  if (isTRUE(PreviewOnly)) {
    return(selected)
  }
  if (!isTRUE(Offline)) oed_write_manifest(selected, DownloadDir, Command)

  network_count <- sum(oed_network_required(selected$download_status))
  if (is.finite(MaxDownloads) && network_count > MaxDownloads) {
    stop(
      Command, " would download ", network_count, " QualityInfo Excel files. ",
      "Provide fewer Urls, set PreviewOnly = TRUE, or raise MaxDownloads.",
      call. = FALSE
    )
  }

  execution <- oed_run_download_plan(
    selected,
    command = Command,
    offline = Offline,
    allow_partial = allow_partial,
    progress = progress,
    download_one = function(i) {
      if (identical(selected$request_type[[i]], "interactive")) {
        data_interactive_download_one(
          download_url = selected$download_url[i],
          destination_path = selected$destination_path[i],
          PageUrl = PageUrl,
          Overwrite = selected$download_status[i] == "stale",
          TimeoutSeconds = TimeoutSeconds
        )
      } else {
        data_download_one(
          download_url = selected$download_url[i],
          destination_path = selected$destination_path[i],
          Overwrite = selected$download_status[i] == "stale",
          DataUrl = PageUrl,
          TimeoutSeconds = TimeoutSeconds
        )
      }
    }
  )
  downloaded <- dplyr::mutate(execution$plan, path = execution$paths)
  if (!isTRUE(Offline)) oed_write_manifest(downloaded, DownloadDir, Command)

  if (!isTRUE(Read)) {
    return(oed_attach_download_diagnostics(
      downloaded,
      command = Command,
      plan = downloaded,
      failed_requests = execution$failures
    ))
  }

  successful <- downloaded$download_status != "failed"
  result <- Reader(
    Paths = downloaded$path[successful],
    Sheets = Sheets,
    Clean = Clean,
    file_catalog = downloaded[successful, , drop = FALSE]
  )
  oed_attach_download_diagnostics(
    result,
    command = Command,
    plan = downloaded,
    failed_requests = execution$failures
  )
}

#' Download or read Industry Profile workbooks
#'
#' @inheritParams OED_Data
#' @param Urls Optional named explicit workbook URLs.
#' @param PageUrl QualityInfo Industry Profile page.
#' @param Geographies Industry Profile geography names or 10-digit area codes.
#' @param Industries Industry names or six-digit codes available for each area.
#' @return A tibble or request plan.
#' @export
OED_IProfile <- function(Paths = NULL,
                         Urls = NULL,
                         DownloadDir = NULL,
                         Overwrite = FALSE,
                         Refresh = c("auto", "always", "never"),
                         MaxAge = NULL,
                         Read = TRUE,
                         Clean = TRUE,
                         PreviewOnly = FALSE,
                         MaxDownloads = 10,
                         Sheets = NULL,
                         PageUrl = "https://www.qualityinfo.org/lipro",
                         Offline = FALSE,
                         allow_partial = FALSE,
                         progress = FALSE,
                         TimeoutSeconds = 60,
                         Geographies = "Oregon",
                         Industries = "000000") {
  Refresh <- oed_refresh_policy(Refresh, Overwrite)
  DownloadDir <- oed_dataset_download_dir("Industry Profiles", DownloadDir)
  data_page_workbooks(
    Command = "OED_IProfile",
    PageUrl = PageUrl,
    Paths = Paths,
    Urls = Urls,
    DownloadDir = DownloadDir,
    Overwrite = Overwrite,
    Refresh = Refresh,
    MaxAge = MaxAge,
    Dataset = "Industry Profiles",
    Read = Read,
    Clean = Clean,
    PreviewOnly = PreviewOnly,
    MaxDownloads = MaxDownloads,
    Sheets = Sheets,
    Offline = Offline,
    allow_partial = allow_partial,
    progress = progress,
    TimeoutSeconds = TimeoutSeconds,
    Catalog = function() data_iprofile_catalog(
      PageUrl = PageUrl,
      Geographies = Geographies,
      Industries = Industries,
      TimeoutSeconds = TimeoutSeconds
    ),
    Reader = iprofile_read_workbooks
  )
}

#' Download or read Business List workbooks
#'
#' @inheritParams OED_Data
#' @param Urls Optional named explicit workbook URLs.
#' @param PageUrl QualityInfo Business List page.
#' @param Name Optional business-name search text.
#' @param Geographies `"Oregon"` or named QualityInfo 10-digit area codes.
#' @param NAICS Optional two-to-six-digit industry codes.
#' @param Ownership One ownership label or code.
#' @param MaxRows Maximum returned businesses, from 1 through the official
#'   QualityInfo limit of 35,000.
#' @return A tibble or request plan.
#' @export
OED_Businesses <- function(Paths = NULL,
                           Urls = NULL,
                           DownloadDir = NULL,
                           Overwrite = FALSE,
                           Refresh = c("auto", "always", "never"),
                           MaxAge = NULL,
                           Read = TRUE,
                           Clean = TRUE,
                           PreviewOnly = FALSE,
                           MaxDownloads = 10,
                           Sheets = NULL,
                           PageUrl = "https://www.qualityinfo.org/blist",
                           Offline = FALSE,
                           allow_partial = FALSE,
                           progress = FALSE,
                           TimeoutSeconds = 60,
                           Name = NULL,
                           Geographies = "Oregon",
                           NAICS = NULL,
                           Ownership = "All Ownerships",
                           MaxRows = 35000L) {
  Refresh <- oed_refresh_policy(Refresh, Overwrite)
  DownloadDir <- oed_dataset_download_dir("Businesses", DownloadDir)
  data_page_workbooks(
    Command = "OED_Businesses",
    PageUrl = PageUrl,
    Paths = Paths,
    Urls = Urls,
    DownloadDir = DownloadDir,
    Overwrite = Overwrite,
    Refresh = Refresh,
    MaxAge = MaxAge,
    Dataset = "Businesses",
    Read = Read,
    Clean = Clean,
    PreviewOnly = PreviewOnly,
    MaxDownloads = MaxDownloads,
    Sheets = Sheets,
    Offline = Offline,
    allow_partial = allow_partial,
    progress = progress,
    TimeoutSeconds = TimeoutSeconds,
    Catalog = function() data_business_catalog(
      PageUrl = PageUrl,
      Name = Name,
      Geographies = Geographies,
      NAICS = NAICS,
      Ownership = Ownership,
      MaxRows = MaxRows,
      TimeoutSeconds = TimeoutSeconds
    ),
    Reader = business_read_workbooks
  )
}
