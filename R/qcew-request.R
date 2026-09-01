# QCEW option discovery, request construction, download, and final schema.

qcew_match_lookup <- function(value, lookup, input_col, value_col, label_col = NULL, arg_name = "value") {
  if (length(value) != 1L || is.na(value) || !nzchar(stringr::str_squish(as.character(value)))) {
    oed_abort(
      "oed_invalid_input",
      paste0(arg_name, " must contain exactly one non-missing value."),
      argument = arg_name,
      invalid_values = as.character(value)
    )
  }
  value <- as.character(value)
  hit <- lookup |>
    filter(stringr::str_to_lower(.data[[input_col]]) == stringr::str_to_lower(value))

  if (nrow(hit) == 0) {
    oed_abort(
      "oed_invalid_input",
      paste0("No matching ", arg_name, ": ", value, ". Inspect OED_QCEW_Options() for valid values."),
      argument = arg_name,
      invalid_values = value
    )
  }

  out <- hit[[value_col]][1]
  label <- if (is.null(label_col)) out else hit[[label_col]][1]
  list(value = out, label = label)
}

qcew_match_lookup_vec <- function(values, lookup, input_col, value_col, label_col = NULL, arg_name = "value") {
  lapply(values, function(value) {
    qcew_match_lookup(
      value = value,
      lookup = lookup,
      input_col = input_col,
      value_col = value_col,
      label_col = label_col,
      arg_name = arg_name
    )
  })
}

qcew_get_years <- function() {
  body <- request("https://www.qualityinfo.org/lmiservice/service/industry/qcewyears") |>
    req_url_query(indcodty = 10) |>
    req_user_agent("Mozilla/5.0") |>
    oed_request_perform() |>
    httr2::resp_body_string()

  years <- stringr::str_match_all(
    body,
    "<(?:[^:<>]+:)?periodyear>([0-9]{4})</(?:[^:<>]+:)?periodyear>"
  )[[1]][, 2]

  as.integer(years)
}

qcew_get_latest_year <- function(Periods = "Annual") {
  years <- qcew_get_years()
  if (length(years) == 0) {
    stop("QualityInfo returned no QCEW years.", call. = FALSE)
  }

  period_keys <- stringr::str_to_lower(as.character(Periods))
  annual_requested <- any(period_keys %in% c("annual", "00", "all"))

  if (annual_requested) {
    prior_years <- years[years < as.integer(format(Sys.Date(), "%Y"))]
    if (length(prior_years) > 0) {
      return(max(prior_years))
    }
  }

  max(years)
}

qcew_resolve_years <- function(Years, Periods = "Annual") {
  if (is.null(Years)) {
    return(qcew_get_latest_year(Periods = Periods))
  }

  if (length(Years) == 1 && stringr::str_to_lower(as.character(Years)) %in% c("all", "history", "timeseries", "time_series")) {
    return(qcew_get_years())
  }

  years <- suppressWarnings(as.integer(Years))

  if (any(is.na(years))) {
    stop("Years must be numeric years or \"all\".", call. = FALSE)
  }

  sort(unique(years), decreasing = TRUE)
}

qcew_resolve_periods <- function(Periods) {
  if (is.null(Periods) || length(Periods) == 0) {
    stop(
      "Periods must include Annual, Q1, Q2, Q3, Q4, quarterly, or all.",
      call. = FALSE
    )
  }

  if (length(Periods) == 1 && stringr::str_to_lower(as.character(Periods)) == "all") {
    Periods <- c("Annual", "Q1", "Q2", "Q3", "Q4")
  }

  if (length(Periods) == 1 && stringr::str_to_lower(as.character(Periods)) %in% c("quarterly", "quarters")) {
    Periods <- c("Q1", "Q2", "Q3", "Q4")
  }

  qcew_match_lookup_vec(
    values = Periods,
    lookup = qcew_period_lookup,
    input_col = "period_input",
    value_col = "qcew_period_code",
    label_col = "qcew_period_label",
    arg_name = "Period"
  )
}

qcew_build_request_plan <- function(geo_selected, years, periods) {
  request_rows <- list()

  for (geo_id in seq_len(nrow(geo_selected))) {
    for (year in years) {
      for (period in periods) {
        request_rows[[length(request_rows) + 1]] <- tibble::tibble(
          geo_id = geo_id,
          geography = geo_selected$geography[geo_id],
          qcew_area = geo_selected$qcew_area[geo_id],
          year = year,
          qcew_period_code = period$value,
          qcew_period_label = period$label
        )
      }
    }
  }

  bind_rows(request_rows)
}

qcew_get_geography_lookup <- function() {
  body <- request("https://www.qualityinfo.org/lmiservice/service/geog/areas/41/qcew") |>
    req_url_query(includestatewide = "y") |>
    req_user_agent("Mozilla/5.0") |>
    oed_request_perform() |>
    httr2::resp_body_string()

  json <- jsonlite::fromJSON(body, flatten = TRUE)

  tibble::as_tibble(json$Geog) |>
    dplyr::transmute(
      geo_type = dplyr::case_when(
        .data$areatype == "01" ~ "State",
        .data$areatype == "04" ~ "County",
        .data$areatype %in% c("02", "21", "56") ~ "MSA",
        TRUE ~ paste0("Area type ", .data$areatype)
      ),
      area_type = .data$areatype,
      geo_code = .data$area,
      qcew_area = paste0(.data$stfips, .data$areatype, .data$area),
      geography = .data$areaname,
      geography_short = stringr::str_remove(.data$areaname, "\\s+County$")
    )
}

qcew_select_geographies <- function(Geographies) {
  geography_lookup <- qcew_get_geography_lookup()

  if (is.null(Geographies)) {
    return(geography_lookup)
  }

  geography_keys <- stringr::str_to_lower(stringr::str_squish(as.character(Geographies)))

  matches <- lapply(seq_along(geography_keys), function(index) {
    key <- geography_keys[[index]]
    geography_lookup |>
      filter(
        stringr::str_to_lower(.data$geography) == key |
          stringr::str_to_lower(.data$geography_short) == key |
          stringr::str_to_lower(.data$qcew_area) == key
      )
  })
  missing <- vapply(matches, nrow, integer(1)) == 0L
  if (any(missing)) {
    invalid <- as.character(Geographies)[missing]
    oed_abort(
      "oed_invalid_input",
      paste0(
        "No matching QCEW geography for: ", paste(invalid, collapse = ", "),
        ". Inspect OED_QCEW_Options()$geographies for valid names and area codes."
      ),
      argument = "Geographies",
      invalid_values = invalid
    )
  }

  dplyr::bind_rows(matches) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("qcew_area")), .keep_all = TRUE)
}

# Return the current QualityInfo choices used by OED_QCEW_Table(). The
# geography and year entries are fetched from QualityInfo so the helper also
# reveals current releases and area codes to interactive users.
#' Discover QCEW request options
#'
#' @return A list of current geographies and years plus supported periods,
#'   ownerships, report types, and industry levels.
#' @export
OED_QCEW_Options <- function() {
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

qcew_destination_path <- function(geography_row,
                                   year,
                                   period,
                                   ownership,
                                   report_type,
                                   industry_level,
                                   industry_supersector,
                                   industry_sector,
                                   industry,
                                   DownloadDir) {
  title <- paste(
    "QCEW",
    geography_row$geography,
    year,
    period$label,
    paste0("ownership", ownership$value),
    paste0("report", report_type$value),
    paste0("level", industry_level$value),
    paste0("supersector", industry_supersector),
    paste0("sector", industry_sector),
    paste0("industry", industry),
    sep = "_"
  )

  data_destination_path(title, DownloadDir)
}

qcew_download_one <- function(geography_row,
                              year,
                              period,
                              ownership,
                              report_type,
                              industry_level,
                              industry_supersector,
                              industry_sector,
                              industry,
                              cookie_file,
                              destination_path,
                              PortletId = qcew_portlet_fallback()$id,
                              Overwrite = FALSE,
                              TimeoutSeconds = 60) {
  dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)

  if (file.exists(destination_path) && !isTRUE(Overwrite)) {
    if (!qcew_is_xlsx(destination_path)) {
      stop(
        "Existing file is not an xlsx workbook: ", destination_path,
        ". Remove it or set Overwrite = TRUE.",
        call. = FALSE
      )
    }

    return(destination_path)
  }

  req <- request("https://www.qualityinfo.org/ewind") |>
    req_url_query(
      p_p_id = PortletId,
      p_p_lifecycle = 2,
      p_p_state = "normal",
      p_p_mode = "view",
      p_p_resource_id = "getReportXlsx",
      p_p_cacheability = "cacheLevelPage",
      rt = report_type$value,
      qcewArea = geography_row$qcew_area,
      qcewOwnership = ownership$value,
      qcewIndustryLvl = industry_level$value,
      qcewIndustrySuperSector = industry_supersector,
      qcewIndustrySector = industry_sector,
      qcewIndustry = industry,
      qcewAreaDesc = geography_row$geography,
      qcewIndustrySectorDesc = if (industry_sector == "00") "All" else industry_sector,
      qcewOwnershipDesc = ownership$label,
      qcewIndustrySuperSectorDesc = if (industry_supersector == "0000") "All" else industry_supersector,
      qcewIndustryDesc = if (industry == "0000") "Total, All Industries" else industry,
      qcewPeriodyear = year,
      qcewPeriod = period$value
    ) |>
    req_headers(
      Referer = "https://www.qualityinfo.org/ewind",
      Accept = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet,*/*"
    ) |>
    req_user_agent(oed_user_agent()) |>
    req_options(
      cookiejar = cookie_file,
      cookiefile = cookie_file
    )

  oed_atomic_replace(
    destination_path,
    writer = function(path) {
      oed_request_perform(req, path = path, timeout_seconds = TimeoutSeconds)
    },
    validator = qcew_is_xlsx
  )

  destination_path
}

qcew_request_signature <- function(Years,
                                   Periods,
                                   Geographies,
                                   Ownership,
                                   ReportType,
                                   IndustryLevel,
                                   IndustrySuperSector,
                                   IndustrySector,
                                   Industry) {
  normalize <- function(value, missing_label) {
    if (is.null(value) || length(value) == 0L) missing_label else sort(as.character(value))
  }
  oed_hash(c(
    "qcew-v2",
    normalize(Years, "latest"),
    normalize(Periods, "Annual"),
    normalize(Geographies, "all"),
    as.character(Ownership),
    as.character(ReportType),
    as.character(IndustryLevel),
    as.character(IndustrySuperSector),
    as.character(IndustrySector),
    as.character(Industry)
  ))
}

qcew_validate_code <- function(value, argument, pattern, example) {
  value <- as.character(value)
  invalid <- is.na(value) | !grepl(pattern, value)
  if (length(value) != 1L || any(invalid)) {
    oed_abort(
      "oed_invalid_input",
      paste0(argument, " must be one value shaped like ", example, "."),
      argument = argument,
      invalid_values = value
    )
  }
  value
}

qcew_reconciliation <- function(data) {
  required <- c("geography", "year", "qcew_period_label", "naics", "ownership", "units", "employment", "wages")
  if (!all(required %in% names(data))) return(tibble::tibble())

  components <- c("Private", "Federal Govt.", "State Govt.", "Local Govt.")
  data |>
    dplyr::filter(.data$naics == "All", .data$ownership %in% c("All", components)) |>
    dplyr::group_by(.data$geography, .data$year, .data$qcew_period_label) |>
    dplyr::summarise(
      complete = sum(.data$ownership == "All") == 1L && dplyr::n_distinct(.data$ownership[.data$ownership %in% components]) == 4L,
      units_gap = dplyr::first(.data$units[.data$ownership == "All"], default = NA_real_) - sum(.data$units[.data$ownership %in% components], na.rm = TRUE),
      employment_gap = dplyr::first(.data$employment[.data$ownership == "All"], default = NA_real_) - sum(.data$employment[.data$ownership %in% components], na.rm = TRUE),
      wages_gap = dplyr::first(.data$wages[.data$ownership == "All"], default = NA_real_) - sum(.data$wages[.data$ownership %in% components], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(c("units_gap", "employment_gap", "wages_gap")),
      ~ dplyr::if_else(.data$complete, .x, NA_real_)
    ))
}

qcew_finalize <- function(data,
                          plan,
                          failures = NULL,
                          KeepDownloadMetadata = FALSE) {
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
    is.na(data$quarter[missing_code]),
    "00",
    sprintf("%02d", data$quarter[missing_code])
  )
  missing_label <- is.na(data$qcew_period_label) | !nzchar(data$qcew_period_label)
  data$qcew_period_label[missing_label] <- ifelse(
    is.na(data$quarter[missing_label]),
    "Annual",
    paste0(data$quarter[missing_label], c("st", "nd", "rd", "th")[pmin(data$quarter[missing_label], 4L)], " Quarter")
  )
  metadata_order <- names(prototypes)
  data <- data |>
    dplyr::select(dplyr::all_of(metadata_order), dplyr::everything()) |>
    dplyr::arrange(.data$geography, dplyr::if_else(is.na(.data$naics), "", .data$naics), .data$date)

  if (!isTRUE(KeepDownloadMetadata)) {
    data <- data |>
      dplyr::select(-dplyr::any_of(c("workbook", "path", "downloaded")))
  }
  reconciliation <- qcew_reconciliation(data)
  data <- oed_attach_download_diagnostics(
    data,
    command = "OED_QCEW_Table",
    plan = plan,
    failed_requests = failures
  )
  diagnostics <- attr(data, "download_diagnostics")
  diagnostics$reconciliation <- reconciliation
  attr(data, "download_diagnostics") <- diagnostics
  class(data) <- unique(c("oed_qcew", class(data)))
  data
}
