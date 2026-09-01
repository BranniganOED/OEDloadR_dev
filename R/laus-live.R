# LAUS live discovery, request planning, cache metadata, and diagnostics.

# Live mode is metadata-driven: /uesti exposes the report URL, while the
# QualityInfo services provide current geography codes and available years.
# This avoids relying on static links that the interactive page does not have.
laus_live_absolute_url <- function(href, base_url) {
  href <- stringr::str_squish(as.character(href))
  if (length(href) != 1L || is.na(href) || !nzchar(href)) return(NA_character_)
  if (stringr::str_detect(href, "^https?://")) return(href)
  if (stringr::str_starts(href, "//")) return(paste0("https:", href))

  origin <- stringr::str_match(base_url, "^(https?://[^/]+)")[, 2]
  if (stringr::str_starts(href, "/")) return(paste0(origin, href))
  paste0(stringr::str_replace(base_url, "/[^/]*$", "/"), href)
}

laus_live_input_value <- function(html, id) {
  patterns <- c(
    paste0(
      "<input\\b[^>]*\\bid=[\\\"']", id,
      "[\\\"'][^>]*\\bvalue=[\\\"']([^\\\"']+)[\\\"']"
    ),
    paste0(
      "<input\\b[^>]*\\bvalue=[\\\"']([^\\\"']+)[\\\"'][^>]*\\bid=[\\\"']",
      id, "[\\\"']"
    )
  )

  for (pattern in patterns) {
    match <- stringr::str_match(
      html,
      stringr::regex(pattern, ignore_case = TRUE, dotall = TRUE)
    )
    if (nrow(match) > 0 && !is.na(match[1, 2])) {
      return(data_html_decode(match[1, 2]))
    }
  }

  stop(
    "QualityInfo LAUS page did not expose the expected ", id,
    " input. The page layout or report endpoint may have changed.",
    call. = FALSE
  )
}

laus_live_page_config <- function(PageUrl) {
  response <- tryCatch(
    httr2::request(PageUrl) |>
      httr2::req_user_agent("Mozilla/5.0") |>
      oed_request_perform(),
    error = function(error) {
      stop(
        "Could not load the QualityInfo LAUS page: ",
        conditionMessage(error),
        call. = FALSE
      )
    }
  )

  html <- httr2::resp_body_string(response)
  origin <- stringr::str_match(PageUrl, "^(https?://[^/]+)")[, 2]
  if (is.na(origin) || !nzchar(origin)) {
    stop("PageUrl must be an absolute HTTP(S) URL.", call. = FALSE)
  }

  all_areas_href <- tryCatch(
    laus_live_input_value(html, "jsGetReportXlsxAllAreasUrl"),
    error = function(error) NA_character_
  )
  list(
    page_url = PageUrl,
    report_xlsx_url = laus_live_absolute_url(
      laus_live_input_value(html, "jsGetReportXlsxUrl"),
      PageUrl
    ),
    report_xlsx_all_areas_url = laus_live_absolute_url(all_areas_href, PageUrl),
    service_url = paste0(origin, "/lmiservice/service")
  )
}

laus_live_service_json <- function(url) {
  response <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent("Mozilla/5.0") |>
      oed_request_perform(),
    error = function(error) {
      stop(
        "Could not load the QualityInfo LAUS service: ",
        conditionMessage(error),
        call. = FALSE
      )
    }
  )

  tryCatch(
    jsonlite::fromJSON(
      httr2::resp_body_string(response),
      simplifyVector = TRUE
    ),
    error = function(error) {
      stop(
        "QualityInfo returned invalid JSON for the LAUS service: ",
        conditionMessage(error),
        call. = FALSE
      )
    }
  )
}

laus_live_key <- function(x) {
  stringr::str_replace_all(
    stringr::str_to_lower(stringr::str_squish(as.character(x))),
    "[^a-z0-9]+",
    ""
  )
}

laus_live_areas <- function(config) {
  payload <- laus_live_service_json(
    paste0(config$service_url, "/geog/areas/41/laus")
  )
  areas <- payload$Geog

  if (is.null(areas) || nrow(areas) == 0) {
    stop("QualityInfo returned no LAUS geographies.", call. = FALSE)
  }

  tibble::as_tibble(areas) |>
    dplyr::transmute(
      name = as.character(.data$areaname),
      code = paste0(
        as.character(.data$stfips),
        as.character(.data$areatype),
        as.character(.data$area)
      )
    ) |>
    dplyr::mutate(name_key = laus_live_key(.data$name))
}

laus_live_resolve_areas <- function(config,
                                    Geographies = NULL,
                                    Areas = NULL) {
  areas <- if (is.null(Areas)) laus_live_areas(config) else Areas
  requested <- as.character(Geographies)

  if (is.null(Geographies) || length(Geographies) == 0) {
    return(areas[, c("name", "code"), drop = FALSE])
  }

  requested_keys <- laus_live_key(requested)
  matched <- integer(length(requested_keys))

  for (i in seq_along(requested_keys)) {
    exact <- which(
      areas$name_key == requested_keys[i] |
        laus_live_key(areas$code) == requested_keys[i]
    )
    if (length(exact) == 0 && !stringr::str_ends(requested_keys[i], "county")) {
      exact <- which(areas$name_key == paste0(requested_keys[i], "county"))
    }
    if (length(exact) == 0 && requested_keys[i] == "statewide") {
      exact <- which(areas$name_key == "oregon")
    }

    if (length(exact) == 0) {
      stop(
        "No matching QualityInfo LAUS geography for: ", requested[i],
        ". Available examples include: ",
        paste(utils::head(areas$name, 10), collapse = ", "), ".",
        call. = FALSE
      )
    }
    matched[i] <- exact[1]
  }

  areas[unique(matched), c("name", "code"), drop = FALSE]
}

laus_live_available_years <- function(config) {
  payload <- laus_live_service_json(
    paste0(config$service_url, "/employment/labforceyear?laussort=desc")
  )
  years <- suppressWarnings(as.integer(payload$PeriodYear$periodyear))
  years[!is.na(years)]
}

laus_live_years <- function(config, StartYear = NULL, EndYear = NULL) {
  if (is.null(StartYear)) {
    if (!is.null(EndYear)) {
      laus_resolve_year_range(StartYear, EndYear)
    }
    years <- laus_live_available_years(config)
    if (length(years) == 0) {
      stop("QualityInfo returned no LAUS years.", call. = FALSE)
    }
    StartYear <- 2000
    EndYear <- max(years)
  }
  range <- laus_resolve_year_range(StartYear, EndYear)
  list(start = as.character(range$start), end = as.character(range$end))
}

laus_metadata_cache_path <- function(DownloadDir, PageUrl) {
  file.path(
    DownloadDir,
    paste0("LAUS_metadata_", data_title_key(PageUrl), ".rds")
  )
}

laus_load_live_metadata <- function(PageUrl,
                                    DownloadDir,
                                    MetadataCacheDays = 7,
                                    RefreshMetadata = FALSE,
                                    Offline = FALSE) {
  cache_path <- laus_metadata_cache_path(DownloadDir, PageUrl)
  cache_valid <- FALSE
  cached <- NULL

  if (!isTRUE(RefreshMetadata) && file.exists(cache_path)) {
    age_days <- as.numeric(
      difftime(Sys.time(), file.info(cache_path)$mtime, units = "days")
    )
    cache_valid <- isTRUE(Offline) || (is.finite(age_days) && age_days <= MetadataCacheDays)
    if (cache_valid) {
      cached <- tryCatch(readRDS(cache_path), error = function(error) NULL)
      cache_valid <- is.list(cached) &&
        !is.null(cached$config) &&
        !is.null(cached$areas) &&
        !is.null(cached$years) && (
          is.null(cached$config$page_url) ||
            identical(as.character(cached$config$page_url)[1L], as.character(PageUrl)[1L])
        )
    }
  }

  if (cache_valid) {
    cached$metadata_cache_path <- cache_path
    cached$metadata_cache_status <- "cached"
    return(cached)
  }

  if (isTRUE(Offline)) {
    oed_abort(
      "oed_offline_cache_miss",
      paste0("Offline LAUS mode has no valid metadata cache at: ", cache_path),
      path = cache_path
    )
  }

  config <- laus_live_page_config(PageUrl)
  areas <- laus_live_areas(config)
  years <- laus_live_available_years(config)
  if (length(years) == 0) {
    stop("QualityInfo returned no LAUS years.", call. = FALSE)
  }

  metadata <- list(
    config = config,
    areas = areas,
    years = years,
    fetched_at = Sys.time(),
    metadata_cache_path = cache_path,
    metadata_cache_status = "downloaded"
  )
  oed_atomic_replace(
    cache_path,
    writer = function(path) saveRDS(metadata, path, version = 3),
    validator = function(path) {
      value <- tryCatch(readRDS(path), error = function(error) NULL)
      is.list(value) && all(c("config", "areas", "years") %in% names(value))
    }
  )
  metadata
}

laus_request_key <- function(scope,
                             area_codes,
                             adjustment_code,
                             start_year,
                             end_year,
                             measure = "all") {
  paste(
    scope,
    paste(sort(as.character(area_codes)), collapse = ","),
    adjustment_code,
    measure,
    start_year,
    end_year,
    sep = "|"
  )
}

laus_cache_status <- function(path,
                              RollingMonthly = FALSE,
                              CacheMaxAgeDays = 1,
                              Overwrite = FALSE) {
  oed_cache_status(
    path,
    overwrite = Overwrite,
    rolling = RollingMonthly,
    max_age_days = CacheMaxAgeDays,
    validator = oed_xlsx_is_valid
  )
}

laus_build_request_plan <- function(config,
                                    Areas,
                                    Geographies = NULL,
                                    StartYear,
                                    EndYear,
                                    DownloadDir,
                                    SeasonalAdjustment = "seasonally adjusted",
                                    Frequency = "monthly",
                                    Measures = c(
                                      "unemployment_rate",
                                      "labor_force",
                                      "unemployed",
                                      "employed"
                                    ),
                                    RollingMonthly = FALSE,
                                    CacheMaxAgeDays = 1,
                                    Overwrite = FALSE) {
  selected_areas <- laus_live_resolve_areas(
    config,
    Geographies = Geographies,
    Areas = Areas
  )
  all_areas_endpoint <- if (!is.null(config$report_xlsx_all_areas_url)) {
    as.character(config$report_xlsx_all_areas_url)[[1L]]
  } else {
    NA_character_
  }
  use_all_areas_endpoint <- (is.null(Geographies) || length(Geographies) == 0L) &&
    !is.na(all_areas_endpoint) && nzchar(all_areas_endpoint)
  scope <- if (use_all_areas_endpoint) "all_areas" else "selected_areas"
  endpoint <- if (use_all_areas_endpoint) all_areas_endpoint else config$report_xlsx_url
  frequencies <- laus_resolve_frequencies(Frequency)
  measures <- laus_resolve_measures(Measures)
  request_measures <- if (use_all_areas_endpoint || !"monthly" %in% frequencies) "all" else measures
  adjustment_names <- laus_resolve_adjustments(SeasonalAdjustment)
  adjustments <- tibble::tibble(
    adjustment = adjustment_names,
    adjustment_code = ifelse(
      adjustment_names == "seasonally adjusted", "1", "0"
    ),
    short = ifelse(
      adjustment_names == "seasonally adjusted", "sa", "nsa"
    )
  )
  area_codes <- selected_areas$code
  area_names <- selected_areas$name
  geography_label <- if (use_all_areas_endpoint) "all published areas" else paste(area_names, collapse = ", ")
  measure_codes <- c(
    all = "all",
    unemployment_rate = "unemprate",
    labor_force = "laborforce",
    employed = "emplab",
    unemployed = "unemp"
  )
  measure_labels <- c(
    all = "all",
    unemployment_rate = "ur",
    labor_force = "lf",
    employed = "employed",
    unemployed = "unemployed"
  )
  request_grid <- expand.grid(
    adjustment_index = seq_len(nrow(adjustments)),
    measure = request_measures,
    stringsAsFactors = FALSE
  )

  plan <- lapply(seq_len(nrow(request_grid)), function(i) {
    adjustment_name <- adjustments$adjustment[request_grid$adjustment_index[i]]
    adjustment_code <- adjustments$adjustment_code[request_grid$adjustment_index[i]]
    adjustment_short <- adjustments$short[request_grid$adjustment_index[i]]
    measure_name <- request_grid$measure[i]
    measure_code <- unname(measure_codes[measure_name])
    measure_label <- unname(measure_labels[measure_name])
    request <- httr2::request(endpoint) |>
      httr2::req_url_query(
        lf_measure = measure_code,
        lf_adjusted = adjustment_code,
        lf_syear = as.character(StartYear),
        lf_eyear = as.character(EndYear)
      )
    if (!use_all_areas_endpoint) {
      request <- request |>
        httr2::req_url_query(
          lf_areanames = paste(area_names, collapse = ";"),
          lf_areacode = paste(area_codes, collapse = ",")
        )
    }

    cache_key <- laus_request_key(
      scope = scope,
      area_codes = area_codes,
      adjustment_code = adjustment_code,
      start_year = StartYear,
      end_year = EndYear,
      measure = measure_code
    )
    title <- paste0(
      "LAUS_",
      data_title_key(geography_label),
      "_",
      adjustment_short,
      "_",
      measure_label,
      "_",
      StartYear,
      "-",
      EndYear
    )
    destination_path <- data_destination_path(title, DownloadDir)

    tibble::tibble(
      file_title = title,
      download_url = request$url,
      data_link_label = title,
      geography = geography_label,
      area_codes = paste(area_codes, collapse = ","),
      scope = scope,
      adjustment = adjustment_name,
      adjustment_code = adjustment_code,
      measure = measure_name,
      measure_code = measure_code,
      frequency = paste(frequencies, collapse = ","),
      start_year = as.integer(StartYear),
      end_year = as.integer(EndYear),
      rolling_monthly = isTRUE(RollingMonthly),
      cache_key = cache_key,
      destination_path = destination_path,
      download_status = laus_cache_status(
        destination_path,
        RollingMonthly = RollingMonthly,
        CacheMaxAgeDays = CacheMaxAgeDays,
        Overwrite = Overwrite
      )
    )
  }) |>
    dplyr::bind_rows()

  attr(plan, "area_lookup") <- selected_areas
  plan
}

# Return the current QualityInfo LAUS geography codes and available years so
# users can discover valid inputs before requesting a workbook.
#' Discover LAUS geographies and release years
#'
#' @param PageUrl QualityInfo LAUS page.
#' @return A list containing geography codes, available years, and source URL.
#' @export
OED_LAUS_Options <- function(PageUrl = "https://www.qualityinfo.org/uesti") {
  config <- laus_live_page_config(PageUrl)

  list(
    geographies = laus_live_areas(config) |>
      dplyr::select(dplyr::all_of(c("name", "code"))),
    years = laus_live_available_years(config),
    page_url = PageUrl
  )
}

laus_live_catalog <- function(PageUrl,
                              Geographies = NULL,
                              StartYear = NULL,
                              EndYear = NULL,
                              DownloadDir,
                              SeasonalAdjustment = "seasonally adjusted",
                              Frequency = "monthly",
                              Measures = c(
                                "unemployment_rate",
                                "labor_force",
                                "unemployed",
                                "employed"
                              ),
                              CacheMaxAgeDays = 1,
                              Overwrite = FALSE,
                              MetadataCacheDays = 7,
                              RefreshMetadata = FALSE,
                              Offline = FALSE) {
  metadata <- laus_load_live_metadata(
    PageUrl = PageUrl,
    DownloadDir = DownloadDir,
    MetadataCacheDays = MetadataCacheDays,
    RefreshMetadata = RefreshMetadata,
    Offline = Offline
  )
  years <- laus_live_years(
    metadata$config,
    StartYear = StartYear,
    EndYear = EndYear
  )
  plan <- laus_build_request_plan(
    config = metadata$config,
    Areas = metadata$areas,
    Geographies = Geographies,
    StartYear = years$start,
    EndYear = years$end,
    DownloadDir = DownloadDir,
    SeasonalAdjustment = SeasonalAdjustment,
    Frequency = Frequency,
    Measures = Measures,
    RollingMonthly = is.null(EndYear),
    CacheMaxAgeDays = CacheMaxAgeDays,
    Overwrite = Overwrite
  )
  attr(plan, "metadata") <- metadata
  attr(plan, "years_source") <- if (is.null(StartYear)) "live available years" else "user supplied"
  plan
}

laus_explicit_catalog <- function(PageUrl, Urls, DownloadDir, Overwrite = FALSE) {
  data_page_workbook_catalog(PageUrl = PageUrl, Urls = Urls) |>
    dplyr::mutate(
      geography = NA_character_,
      area_codes = NA_character_,
      scope = "explicit_url",
      adjustment = NA_character_,
      adjustment_code = NA_character_,
      measure = "all",
      start_year = NA_integer_,
      end_year = NA_integer_,
      rolling_monthly = FALSE,
      cache_key = paste0("explicit_url|", .data$download_url),
      destination_path = unname(vapply(
        .data$file_title,
        data_destination_path,
        character(1),
        DownloadDir = DownloadDir
      )),
      download_status = unname(vapply(
        .data$destination_path,
        laus_cache_status,
        character(1),
        RollingMonthly = FALSE,
        Overwrite = Overwrite
      ))
    )
}

laus_workbook_sidecar_path <- function(path) {
  paste0(path, ".metadata.rds")
}

laus_read_area_sidecars <- function(Paths) {
  sidecars <- vapply(Paths, laus_workbook_sidecar_path, character(1))
  sidecars <- sidecars[file.exists(sidecars)]
  if (length(sidecars) == 0) return(NULL)

  metadata <- lapply(sidecars, function(path) {
    tryCatch(readRDS(path), error = function(error) NULL)
  })
  metadata <- Filter(Negate(is.null), metadata)
  lookups <- lapply(metadata, function(item) item$area_lookup)
  lookups <- Filter(function(x) !is.null(x) && nrow(x) > 0, lookups)
  if (length(lookups) == 0) NULL else dplyr::bind_rows(lookups) |> dplyr::distinct()
}

laus_write_workbook_sidecar <- function(path, AreaLookup, Request = NULL) {
  if (is.null(AreaLookup) || nrow(AreaLookup) == 0) return(invisible(NULL))

  value <- list(
      area_lookup = AreaLookup,
      request = Request,
      saved_at = Sys.time()
    )
  oed_atomic_replace(
    laus_workbook_sidecar_path(path),
    writer = function(temporary_path) saveRDS(value, temporary_path, version = 3),
    validator = function(temporary_path) {
      saved <- tryCatch(readRDS(temporary_path), error = function(error) NULL)
      is.list(saved) && !is.null(saved$area_lookup)
    }
  )
  invisible(NULL)
}

laus_attach_laus_diagnostics <- function(data,
                                         plan,
                                         metadata = NULL,
                                         parsing = NULL) {
  monthly_dates <- if (all(c("year", "month") %in% names(data))) {
    as.Date(sprintf("%04d-%02d-01", data$year, data$month))
  } else if ("date" %in% names(data)) {
    as.Date(data$date)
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
    observation_dates <- if (all(c("year", "month") %in% names(data))) {
      as.Date(sprintf("%04d-%02d-01", data$year, data$month))
    } else {
      as.Date(data$date)
    }
    explicit_missing <- observation_dates[
      rowSums(!is.na(data[measure_columns])) == 0L
    ]
    missing_months <- sort(unique(c(
      missing_months,
      explicit_missing[!is.na(explicit_missing)]
    )))
  }

  diagnostics <- attr(data, "download_diagnostics")
  diagnostics <- data_or(diagnostics, list())
  diagnostics$planned_requests <- nrow(plan)
  diagnostics$uncached_requests <- sum(plan$download_status != "cached", na.rm = TRUE)
  diagnostics$cache_hits <- sum(plan$download_status == "cached", na.rm = TRUE)
  diagnostics$metadata_cache_status <- if (is.null(metadata)) {
    "not used"
  } else {
    metadata$metadata_cache_status
  }
  diagnostics$metadata_cache_path <- if (is.null(metadata)) {
    NA_character_
  } else {
    metadata$metadata_cache_path
  }
  diagnostics$missing_months <- format(missing_months, "%Y-%m")
  diagnostics$parsing <- parsing
  attr(data, "download_diagnostics") <- diagnostics
  attr(data, "laus_diagnostics") <- list(
    planned_requests = nrow(plan),
    uncached_requests = sum(plan$download_status != "cached", na.rm = TRUE),
    cache_hits = sum(plan$download_status == "cached", na.rm = TRUE),
    metadata_requests = if (is.null(metadata) || metadata$metadata_cache_status == "cached") 0L else 3L,
    missing_months = format(missing_months, "%Y-%m"),
    parsing = parsing
  )
  data
}
