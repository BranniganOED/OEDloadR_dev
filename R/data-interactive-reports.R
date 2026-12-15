# Interactive Industry Profile and Business List discovery and downloads.

data_url_with_query <- function(url, query) {
  request <- do.call(
    httr2::req_url_query,
    c(list(httr2::request(url)), query)
  )
  request$url
}

data_interactive_page_config <- function(page_url, timeout_seconds = 60) {
  response <- httr2::request(page_url) |>
    httr2::req_user_agent(oed_user_agent()) |>
    oed_request_perform(timeout_seconds = timeout_seconds)
  html <- httr2::resp_body_string(response)
  origin <- stringr::str_match(page_url, "^(https?://[^/]+)")[, 2L]

  list(
    page_url = page_url,
    report_xlsx_url = oed_absolute_url(
      oed_qualityinfo_hidden_input_value(html, "jsGetReportXlsxUrl"),
      page_url
    ),
    service_url = paste0(origin, "/lmiservice/service")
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

data_iprofile_areas <- function(config, timeout_seconds = 60) {
  url <- data_url_with_query(
    paste0(config$service_url, "/geog/areas/41/wfrproj"),
    list(includestatewide = "y", orderby = "1")
  )
  payload <- oed_qualityinfo_service_json(url, timeout_seconds = timeout_seconds)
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

data_iprofile_industries <- function(config, area_row, timeout_seconds = 60) {
  url <- data_url_with_query(
    paste0(config$service_url, "/lip/industries"),
    list(
      stfips = area_row$stfips,
      areatype = area_row$area_type,
      area = area_row$area
    )
  )
  payload <- oed_qualityinfo_service_json(url, timeout_seconds = timeout_seconds)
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

data_iprofile_catalog <- function(page_url,
                                  geographies = "Oregon",
                                  industries = "000000",
                                  timeout_seconds = 60) {
  config <- data_interactive_page_config(page_url, timeout_seconds = timeout_seconds)
  areas <- data_iprofile_areas(config, timeout_seconds = timeout_seconds)
  selected_areas <- data_match_interactive_options(
    geographies,
    areas,
    code_col = "area_code",
    label_col = "geography",
    argument = "geographies"
  )

  plans <- lapply(seq_len(nrow(selected_areas)), function(index) {
    area <- selected_areas[index, , drop = FALSE]
    available_industries <- data_iprofile_industries(
      config,
      area,
      timeout_seconds = timeout_seconds
    )
    selected_industries <- data_match_interactive_options(
      industries,
      available_industries,
      code_col = "industry_code",
      label_col = "industry",
      argument = "industries"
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
        "industry_profiles", page_url, area$area_code, industry_codes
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

data_business_areas <- function(geographies) {
  values <- as.character(geographies)
  if (length(values) == 0L || anyNA(values) || any(!nzchar(stringr::str_squish(values)))) {
    oed_abort(
      "oed_invalid_input",
      "geographies must contain Oregon or QualityInfo 10-digit area codes.",
      argument = "geographies",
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
        "Invalid Business List geographies: ", paste(invalid, collapse = ", "),
        ". Use Oregon or QualityInfo 10-digit area codes."
      ),
      argument = "geographies",
      invalid_values = invalid
    )
  }

  labels <- names(geographies)
  if (is.null(labels)) labels <- rep("", length(values))
  codes <- ifelse(is_oregon, "4101000000", values)
  labels[is_oregon] <- "Oregon"
  blank <- is.na(labels) | !nzchar(stringr::str_squish(labels))
  labels[blank] <- codes[blank]
  tibble::tibble(geography = labels, area_code = codes) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("area_code")), .keep_all = TRUE)
}

data_business_catalog <- function(page_url,
                                  name = NULL,
                                  geographies = "Oregon",
                                  naics = NULL,
                                  ownership = "All Ownerships",
                                  max_rows = 35000L,
                                  timeout_seconds = 60) {
  if (length(name) > 1L || anyNA(name)) {
    oed_abort(
      "oed_invalid_input",
      "name must be NULL or one non-missing search string.",
      argument = "name",
      invalid_values = as.character(name)
    )
  }
  name <- if (is.null(name)) "" else stringr::str_squish(as.character(name))

  max_rows <- suppressWarnings(as.integer(max_rows))
  if (length(max_rows) != 1L || is.na(max_rows) || max_rows < 1L || max_rows > 35000L) {
    oed_abort(
      "oed_invalid_input",
      "max_rows must be one integer from 1 through the QualityInfo limit of 35000.",
      argument = "max_rows",
      invalid_values = as.character(max_rows)
    )
  }

  ownership_row <- data_match_interactive_options(
    ownership,
    data_business_ownership_lookup(),
    code_col = "ownership_code",
    label_col = "ownership",
    argument = "ownership"
  )
  if (nrow(ownership_row) != 1L) {
    oed_abort(
      "oed_invalid_input",
      "ownership must select exactly one ownership category.",
      argument = "ownership",
      invalid_values = as.character(ownership)
    )
  }

  if (is.null(naics)) {
    naics <- character()
  } else {
    naics <- stringr::str_squish(as.character(naics))
    invalid <- !stringr::str_detect(naics, "^[0-9]{2,6}$")
    if (any(invalid)) {
      oed_abort(
        "oed_invalid_input",
        paste0("NAICS values must contain two to six digits. Invalid: ", paste(naics[invalid], collapse = ", ")),
        argument = "naics",
        invalid_values = naics[invalid]
      )
    }
  }

  areas <- data_business_areas(geographies)
  config <- data_interactive_page_config(page_url, timeout_seconds = timeout_seconds)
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
        name = name,
        areas = area$area_code,
        areatext = area$geography,
        seccode = sector_code,
        seccodetitle = if (nzchar(sector_code)) industry_label else "All Industry Sectors",
        indcode = industry_codes,
        indtitles = industry_label,
        ownership = ownership_row$ownership_code,
        owntitle = ownership_row$ownership,
        limit = as.character(max_rows),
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
      name_filter = name,
      naics_filter = if (length(naics) == 0L) NA_character_ else paste(naics, collapse = ","),
      ownership = ownership_row$ownership,
      ownership_code = ownership_row$ownership_code,
      max_rows = max_rows,
      request_signature = oed_hash(c(
        "businesses", page_url, area$area_code, name, naics,
        ownership_row$ownership_code, max_rows
      ))
    )
  })

  dplyr::bind_rows(plans)
}
