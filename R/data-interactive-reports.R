# Interactive Industry Profile and Business List discovery and downloads.

data_hidden_input_value <- function(html, id) {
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
    if (nrow(match) > 0L && !is.na(match[1L, 2L])) {
      return(data_html_decode(match[1L, 2L]))
    }
  }

  oed_abort(
    "oed_page_drift",
    paste0(
      "QualityInfo did not expose the expected ", id,
      " input. The interactive page contract may have changed."
    ),
    input_id = id
  )
}

data_url_with_query <- function(url, query) {
  request <- do.call(
    httr2::req_url_query,
    c(list(httr2::request(url)), query)
  )
  request$url
}

data_interactive_page_config <- function(PageUrl, TimeoutSeconds = 60) {
  response <- httr2::request(PageUrl) |>
    httr2::req_user_agent(oed_user_agent()) |>
    oed_request_perform(timeout_seconds = TimeoutSeconds)
  html <- httr2::resp_body_string(response)
  origin <- stringr::str_match(PageUrl, "^(https?://[^/]+)")[, 2L]

  list(
    page_url = PageUrl,
    report_xlsx_url = data_url_absolute(
      data_hidden_input_value(html, "jsGetReportXlsxUrl"),
      PageUrl
    ),
    service_url = paste0(origin, "/lmiservice/service")
  )
}

data_service_json <- function(url, TimeoutSeconds = 60) {
  response <- httr2::request(url) |>
    httr2::req_user_agent(oed_user_agent()) |>
    oed_request_perform(timeout_seconds = TimeoutSeconds)

  tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(response), simplifyVector = TRUE),
    error = function(error) {
      oed_abort(
        "oed_service_schema_drift",
        paste0("QualityInfo returned unreadable service JSON: ", conditionMessage(error)),
        url = url
      )
    }
  )
}

data_match_interactive_options <- function(values,
                                           lookup,
                                           code_col,
                                           label_col,
                                           argument) {
  values <- as.character(values)
  if (length(values) == 0L || anyNA(values) || any(!nzchar(stringr::str_squish(values)))) {
    oed_abort(
      "oed_invalid_input",
      paste0(argument, " must contain non-missing values."),
      argument = argument,
      invalid_values = values
    )
  }

  code_keys <- stringr::str_to_lower(as.character(lookup[[code_col]]))
  label_keys <- stringr::str_to_lower(as.character(lookup[[label_col]]))
  value_keys <- stringr::str_to_lower(stringr::str_squish(values))
  indices <- vapply(value_keys, function(value) {
    hit <- which(code_keys == value | label_keys == value)
    if (length(hit) == 0L) NA_integer_ else hit[[1L]]
  }, integer(1))

  if (anyNA(indices)) {
    invalid <- values[is.na(indices)]
    examples <- utils::head(unique(as.character(lookup[[label_col]])), 8L)
    oed_abort(
      "oed_invalid_input",
      paste0(
        "Invalid ", argument, ": ", paste(invalid, collapse = ", "),
        ". Examples: ", paste(examples, collapse = ", "), "."
      ),
      argument = argument,
      invalid_values = invalid
    )
  }

  lookup[unique(indices), , drop = FALSE]
}

data_iprofile_areas <- function(config, TimeoutSeconds = 60) {
  url <- data_url_with_query(
    paste0(config$service_url, "/geog/areas/41/wfrproj"),
    list(includestatewide = "y", orderby = "1")
  )
  payload <- data_service_json(url, TimeoutSeconds = TimeoutSeconds)
  areas <- payload$Geog
  if (!is.data.frame(areas) || !all(c("stfips", "areatype", "area", "areaname") %in% names(areas))) {
    oed_abort(
      "oed_service_schema_drift",
      "QualityInfo Industry Profile geography metadata changed unexpectedly.",
      url = url
    )
  }

  tibble::tibble(
    geography = as.character(areas$areaname),
    area_code = paste0(areas$stfips, areas$areatype, areas$area),
    stfips = as.character(areas$stfips),
    area_type = as.character(areas$areatype),
    area = as.character(areas$area)
  ) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("area_code")), .keep_all = TRUE)
}

data_iprofile_industries <- function(config, area_row, TimeoutSeconds = 60) {
  url <- data_url_with_query(
    paste0(config$service_url, "/lip/industries"),
    list(
      stfips = area_row$stfips,
      areatype = area_row$area_type,
      area = area_row$area
    )
  )
  payload <- data_service_json(url, TimeoutSeconds = TimeoutSeconds)
  industries <- payload$NaicsCode
  if (!is.data.frame(industries) || !all(c("naicscode", "naicstitle") %in% names(industries))) {
    oed_abort(
      "oed_service_schema_drift",
      "QualityInfo Industry Profile industry metadata changed unexpectedly.",
      url = url
    )
  }

  tibble::tibble(
    industry_code = as.character(industries$naicscode),
    industry = as.character(industries$naicstitle)
  ) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("industry_code")), .keep_all = TRUE)
}

data_iprofile_catalog <- function(PageUrl,
                                  Geographies = "Oregon",
                                  Industries = "000000",
                                  TimeoutSeconds = 60) {
  config <- data_interactive_page_config(PageUrl, TimeoutSeconds = TimeoutSeconds)
  areas <- data_iprofile_areas(config, TimeoutSeconds = TimeoutSeconds)
  selected_areas <- data_match_interactive_options(
    Geographies,
    areas,
    code_col = "area_code",
    label_col = "geography",
    argument = "Geographies"
  )

  plans <- lapply(seq_len(nrow(selected_areas)), function(index) {
    area <- selected_areas[index, , drop = FALSE]
    industries <- data_iprofile_industries(
      config,
      area,
      TimeoutSeconds = TimeoutSeconds
    )
    selected_industries <- data_match_interactive_options(
      Industries,
      industries,
      code_col = "industry_code",
      label_col = "industry",
      argument = "Industries"
    )
    industry_codes <- paste(selected_industries$industry_code, collapse = ",")
    industry_labels <- paste(selected_industries$industry, collapse = ", ")
    file_title <- paste("Industry Profile", area$geography, industry_labels, sep = " - ")
    download_url <- data_url_with_query(
      config$report_xlsx_url,
      list(rhp = "1", lipArea = area$area_code, lipIndustry = industry_codes)
    )

    tibble::tibble(
      category_key = "industry_profile",
      category = "Industry Profile",
      file_title = file_title,
      download_url = download_url,
      data_link_label = file_title,
      request_type = "interactive",
      geography = area$geography,
      area_code = area$area_code,
      industry_codes = industry_codes,
      industry_labels = industry_labels,
      request_signature = oed_hash(c(
        "OED_IProfile", PageUrl, area$area_code, industry_codes
      ))
    )
  })

  dplyr::bind_rows(plans)
}

data_business_ownership_lookup <- function() {
  tibble::tibble(
    ownership = c(
      "All Ownerships", "Private", "Federal", "State", "Local",
      "All Public Ownerships"
    ),
    ownership_code = c("00", "5", "1", "2", "3", "8")
  )
}

data_business_areas <- function(Geographies) {
  values <- as.character(Geographies)
  if (length(values) == 0L || anyNA(values) || any(!nzchar(stringr::str_squish(values)))) {
    oed_abort(
      "oed_invalid_input",
      "Geographies must contain Oregon or QualityInfo 10-digit area codes.",
      argument = "Geographies",
      invalid_values = values
    )
  }

  is_oregon <- stringr::str_to_lower(stringr::str_squish(values)) %in%
    c("oregon", "statewide", "4101000000")
  is_code <- stringr::str_detect(values, "^[0-9]{10}$")
  if (any(!is_oregon & !is_code)) {
    invalid <- values[!is_oregon & !is_code]
    oed_abort(
      "oed_invalid_input",
      paste0(
        "Invalid Business List Geographies: ", paste(invalid, collapse = ", "),
        ". Use Oregon or QualityInfo 10-digit area codes."
      ),
      argument = "Geographies",
      invalid_values = invalid
    )
  }

  labels <- names(Geographies)
  if (is.null(labels)) labels <- rep("", length(values))
  codes <- ifelse(is_oregon, "4101000000", values)
  labels[is_oregon] <- "Oregon"
  blank <- is.na(labels) | !nzchar(stringr::str_squish(labels))
  labels[blank] <- codes[blank]
  tibble::tibble(geography = labels, area_code = codes) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("area_code")), .keep_all = TRUE)
}

data_business_catalog <- function(PageUrl,
                                  Name = NULL,
                                  Geographies = "Oregon",
                                  NAICS = NULL,
                                  Ownership = "All Ownerships",
                                  MaxRows = 35000L,
                                  TimeoutSeconds = 60) {
  if (length(Name) > 1L || anyNA(Name)) {
    oed_abort(
      "oed_invalid_input",
      "Name must be NULL or one non-missing search string.",
      argument = "Name",
      invalid_values = as.character(Name)
    )
  }
  Name <- if (is.null(Name)) "" else stringr::str_squish(as.character(Name))

  MaxRows <- suppressWarnings(as.integer(MaxRows))
  if (length(MaxRows) != 1L || is.na(MaxRows) || MaxRows < 1L || MaxRows > 35000L) {
    oed_abort(
      "oed_invalid_input",
      "MaxRows must be one integer from 1 through the QualityInfo limit of 35000.",
      argument = "MaxRows",
      invalid_values = as.character(MaxRows)
    )
  }

  ownership_row <- data_match_interactive_options(
    Ownership,
    data_business_ownership_lookup(),
    code_col = "ownership_code",
    label_col = "ownership",
    argument = "Ownership"
  )
  if (nrow(ownership_row) != 1L) {
    oed_abort(
      "oed_invalid_input",
      "Ownership must select exactly one ownership category.",
      argument = "Ownership",
      invalid_values = as.character(Ownership)
    )
  }

  if (is.null(NAICS)) {
    naics <- character()
  } else {
    naics <- stringr::str_squish(as.character(NAICS))
    invalid <- !stringr::str_detect(naics, "^[0-9]{2,6}$")
    if (any(invalid)) {
      oed_abort(
        "oed_invalid_input",
        paste0("NAICS values must contain two to six digits. Invalid: ", paste(naics[invalid], collapse = ", ")),
        argument = "NAICS",
        invalid_values = naics[invalid]
      )
    }
  }

  areas <- data_business_areas(Geographies)
  config <- data_interactive_page_config(PageUrl, TimeoutSeconds = TimeoutSeconds)
  sector_code <- if (length(naics) == 1L && nchar(naics) == 2L) naics else ""
  industry_codes <- if (length(naics) == 0L || nzchar(sector_code)) "" else paste(naics, collapse = ",")
  industry_label <- if (length(naics) == 0L) "All Industries" else paste0("NAICS ", paste(naics, collapse = ", "))

  plans <- lapply(seq_len(nrow(areas)), function(index) {
    area <- areas[index, , drop = FALSE]
    file_title <- paste("Businesses", area$geography, industry_label, ownership_row$ownership, sep = " - ")
    download_url <- data_url_with_query(
      config$report_xlsx_url,
      list(
        nametype = "",
        name = Name,
        areas = area$area_code,
        areatext = area$geography,
        seccode = sector_code,
        seccodetitle = if (nzchar(sector_code)) industry_label else "All Industry Sectors",
        indcode = industry_codes,
        indtitles = industry_label,
        ownership = ownership_row$ownership_code,
        owntitle = ownership_row$ownership,
        limit = as.character(MaxRows),
        webcontext = "/o/qi-datatool-indlookup-portlet"
      )
    )

    tibble::tibble(
      file_title = file_title,
      download_url = download_url,
      data_link_label = file_title,
      request_type = "interactive",
      geography = area$geography,
      area_code = area$area_code,
      name_filter = Name,
      naics_filter = if (length(naics) == 0L) NA_character_ else paste(naics, collapse = ","),
      ownership = ownership_row$ownership,
      ownership_code = ownership_row$ownership_code,
      max_rows = MaxRows,
      request_signature = oed_hash(c(
        "OED_Businesses", PageUrl, area$area_code, Name, naics,
        ownership_row$ownership_code, MaxRows
      ))
    )
  })

  dplyr::bind_rows(plans)
}

data_interactive_download_one <- function(download_url,
                                          destination_path,
                                          PageUrl,
                                          Overwrite = FALSE,
                                          TimeoutSeconds = 60) {
  dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(destination_path) && !isTRUE(Overwrite)) {
    if (!data_is_xlsx(destination_path)) {
      oed_abort(
        "oed_cache_corrupt",
        paste0("Existing interactive workbook is invalid: ", destination_path),
        path = destination_path
      )
    }
    return(destination_path)
  }

  cookie_file <- tempfile(fileext = ".cookies")
  on.exit(unlink(cookie_file, force = TRUE), add = TRUE)
  landing_request <- httr2::request(PageUrl) |>
    httr2::req_user_agent(oed_user_agent()) |>
    httr2::req_options(cookiejar = cookie_file, cookiefile = cookie_file)
  oed_request_perform(
    landing_request,
    timeout_seconds = TimeoutSeconds
  )

  report_request <- httr2::request(download_url) |>
    httr2::req_headers(
      Referer = PageUrl,
      Accept = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet,*/*"
    ) |>
    httr2::req_user_agent(oed_user_agent()) |>
    httr2::req_options(cookiejar = cookie_file, cookiefile = cookie_file)

  oed_atomic_replace(
    destination_path,
    writer = function(path) {
      oed_request_perform(
        report_request,
        path = path,
        timeout_seconds = TimeoutSeconds
      )
    },
    validator = data_is_xlsx
  )
  destination_path
}
