# LAUS live discovery, request planning, cache metadata, and diagnostics.

# Live mode is metadata-driven: /uesti exposes the report URL, while the
# QualityInfo services provide current geography codes and available years.
laus_live_page_config <- function(page_url, timeout_seconds = 60) {
  response <- tryCatch(
    httr2::request(page_url) |>
      httr2::req_user_agent("Mozilla/5.0") |>
      oed_request_perform(timeout_seconds = timeout_seconds),
    error = function(error) {
      stop(
        "Could not load the QualityInfo LAUS page: ",
        conditionMessage(error),
        call. = FALSE
      )
    }
  )

  html <- httr2::resp_body_string(response)
  origin <- stringr::str_match(page_url, "^(https?://[^/]+)")[, 2]
  if (is.na(origin) || !nzchar(origin)) {
    stop("page_url must be an absolute HTTP(S) URL.", call. = FALSE)
  }

  all_areas_href <- tryCatch(
    oed_qualityinfo_hidden_input_value(html, "jsGetReportXlsxAllAreasUrl"),
    error = function(error) NA_character_
  )
  list(
    page_url = page_url,
    report_xlsx_url = oed_absolute_url(
      oed_qualityinfo_hidden_input_value(html, "jsGetReportXlsxUrl"),
      page_url
    ),
    report_xlsx_all_areas_url = oed_absolute_url(all_areas_href, page_url),
    service_url = paste0(origin, "/lmiservice/service")
  )
}

laus_live_key <- function(x) {
  stringr::str_replace_all(
    stringr::str_to_lower(stringr::str_squish(as.character(x))),
    "[^a-z0-9]+",
    ""
  )
}

laus_live_areas <- function(config, timeout_seconds = 60) {
  payload <- oed_qualityinfo_service_json(
    paste0(config$service_url, "/geog/areas/41/laus"),
    timeout_seconds = timeout_seconds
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
                                    geographies = NULL,
                                    areas = NULL) {
  areas <- if (is.null(areas)) laus_live_areas(config) else areas
  requested <- as.character(geographies)

  if (is.null(geographies) || length(geographies) == 0) {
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

laus_live_available_years <- function(config, timeout_seconds = 60) {
  payload <- oed_qualityinfo_service_json(
    paste0(config$service_url, "/employment/labforceyear?laussort=desc"),
    timeout_seconds = timeout_seconds
  )
  years <- suppressWarnings(as.integer(payload$PeriodYear$periodyear))
  years[!is.na(years)]
}

laus_live_years <- function(config, start_year = NULL, end_year = NULL, timeout_seconds = 60) {
  if (is.null(start_year)) {
    if (!is.null(end_year)) {
      laus_resolve_year_range(start_year, end_year)
    }
    years <- laus_live_available_years(config, timeout_seconds = timeout_seconds)
    if (length(years) == 0) {
      stop("QualityInfo returned no LAUS years.", call. = FALSE)
    }
    start_year <- 2000
    end_year <- max(years)
  }
  range <- laus_resolve_year_range(start_year, end_year)
  list(start = as.character(range$start), end = as.character(range$end))
}

laus_metadata_cache_path <- function(download_dir, page_url) {
  file.path(
    download_dir,
    paste0("LAUS_metadata_", data_title_key(page_url), ".rds")
  )
}

laus_load_live_metadata <- function(page_url,
                                    download_dir,
                                    metadata_cache_days = 7,
                                    refresh_metadata = FALSE,
                                    offline = FALSE,
                                    timeout_seconds = 60) {
  cache_path <- laus_metadata_cache_path(download_dir, page_url)
  cache_valid <- FALSE
  cached <- NULL

  if (!isTRUE(refresh_metadata) && file.exists(cache_path)) {
    age_days <- as.numeric(
      difftime(Sys.time(), file.info(cache_path)$mtime, units = "days")
    )
    cache_valid <- isTRUE(offline) || (is.finite(age_days) && age_days <= metadata_cache_days)
    if (cache_valid) {
      cached <- tryCatch(readRDS(cache_path), error = function(error) NULL)
      cache_valid <- is.list(cached) &&
        !is.null(cached$config) &&
        !is.null(cached$areas) &&
        !is.null(cached$years) && (
          is.null(cached$config$page_url) ||
          identical(as.character(cached$config$page_url)[1L], as.character(page_url)[1L])
        )
    }
  }

  if (cache_valid) {
    cached$metadata_cache_path <- cache_path
    cached$metadata_cache_status <- "cached"
    return(cached)
  }

  if (isTRUE(offline)) {
    oed_abort(
      "oed_offline_cache_miss",
      paste0("Offline LAUS mode has no valid metadata cache at: ", cache_path),
      path = cache_path
    )
  }

  config <- laus_live_page_config(page_url, timeout_seconds = timeout_seconds)
  areas <- laus_live_areas(config, timeout_seconds = timeout_seconds)
  years <- laus_live_available_years(config, timeout_seconds = timeout_seconds)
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

laus_build_request_plan <- function(config,
                                    areas,
                                    geographies = NULL,
                                    start_year,
                                    end_year,
                                    download_dir,
                                    seasonal_adjustment = "seasonally adjusted",
                                    frequency = "monthly",
                                    measures = c(
                                      "unemployment_rate",
                                      "labor_force",
                                      "unemployed",
                                      "employed"
                                    ),
                                    rolling_monthly = FALSE) {
  selected_areas <- laus_live_resolve_areas(
    config,
    geographies = geographies,
    areas = areas
  )
  all_areas_endpoint <- if (!is.null(config$report_xlsx_all_areas_url)) {
    as.character(config$report_xlsx_all_areas_url)[[1L]]
  } else {
    NA_character_
  }
  use_all_areas_endpoint <- (is.null(geographies) || length(geographies) == 0L) &&
    !is.na(all_areas_endpoint) && nzchar(all_areas_endpoint)
  scope <- if (use_all_areas_endpoint) "all_areas" else "selected_areas"
  endpoint <- if (use_all_areas_endpoint) all_areas_endpoint else config$report_xlsx_url
  frequencies <- laus_resolve_frequencies(frequency)
  measures <- laus_resolve_measures(measures)
  request_measures <- if (use_all_areas_endpoint || !"monthly" %in% frequencies) "all" else measures
  adjustment_names <- laus_resolve_adjustments(seasonal_adjustment)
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
         lf_syear = as.character(start_year),
         lf_eyear = as.character(end_year)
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
      start_year = start_year,
      end_year = end_year,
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
      start_year,
      "-",
      end_year
    )
    destination_path <- oed_workbook_path(title, download_dir)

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
      start_year = as.integer(start_year),
      end_year = as.integer(end_year),
      rolling_monthly = isTRUE(rolling_monthly),
      cache_key = cache_key,
      destination_path = destination_path
    )
  }) |>
    dplyr::bind_rows()

  attr(plan, "area_lookup") <- selected_areas
  plan
}

laus_live_catalog <- function(page_url,
                              geographies = NULL,
                              start_year = NULL,
                              end_year = NULL,
                              download_dir,
                              seasonal_adjustment = "seasonally adjusted",
                              frequency = "monthly",
                              measures = c(
                                "unemployment_rate",
                                "labor_force",
                                "unemployed",
                                "employed"
                              ),
                               metadata_cache_days = 7,
                               refresh_metadata = FALSE,
                               offline = FALSE,
                               timeout_seconds = 60) {
  metadata <- laus_load_live_metadata(
    page_url = page_url,
    download_dir = download_dir,
    metadata_cache_days = metadata_cache_days,
    refresh_metadata = refresh_metadata,
    offline = offline,
    timeout_seconds = timeout_seconds
  )
  years <- laus_live_years(
    metadata$config,
    start_year = start_year,
    end_year = end_year,
    timeout_seconds = timeout_seconds
  )
  plan <- laus_build_request_plan(
    config = metadata$config,
    areas = metadata$areas,
    geographies = geographies,
    start_year = years$start,
    end_year = years$end,
    download_dir = download_dir,
    seasonal_adjustment = seasonal_adjustment,
    frequency = frequency,
    measures = measures,
    rolling_monthly = is.null(end_year)
  )
  attr(plan, "metadata") <- metadata
  attr(plan, "years_source") <- if (is.null(start_year)) "live available years" else "user supplied"
  plan
}

laus_workbook_sidecar_path <- function(path) {
  paste0(path, ".metadata.rds")
}

laus_read_area_sidecars <- function(paths) {
  sidecars <- vapply(paths, laus_workbook_sidecar_path, character(1))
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

laus_write_workbook_sidecar <- function(path, area_lookup, request = NULL) {
  if (is.null(area_lookup) || nrow(area_lookup) == 0) return(invisible(NULL))

  value <- list(
      area_lookup = area_lookup,
      request = request,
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
