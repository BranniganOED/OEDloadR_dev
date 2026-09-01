# Schema-aware parsers for interactive Industry Profile and Business List files.

data_find_named_header <- function(raw_mat, required_patterns) {
  if (nrow(raw_mat) == 0L || ncol(raw_mat) == 0L) return(NA_integer_)
  normalized <- apply(raw_mat, c(1L, 2L), function(value) {
    stringr::str_to_lower(stringr::str_squish(as.character(value)))
  })
  hits <- which(vapply(seq_len(nrow(normalized)), function(index) {
    row <- normalized[index, ]
    all(vapply(required_patterns, function(pattern) {
      any(stringr::str_detect(row, stringr::regex(pattern, ignore_case = TRUE)), na.rm = TRUE)
    }, logical(1)))
  }, logical(1)))
  if (length(hits) == 0L) NA_integer_ else hits[[1L]]
}

data_table_from_header <- function(raw_mat, header_row) {
  header <- as.character(raw_mat[header_row, , drop = TRUE])
  active <- which(!is.na(header) & nzchar(stringr::str_squish(header)))
  if (length(active) == 0L) return(tibble::tibble())
  last_col <- max(active)
  header <- header[seq_len(last_col)]
  body <- if (header_row >= nrow(raw_mat)) {
    matrix(character(), nrow = 0L, ncol = last_col)
  } else {
    raw_mat[seq.int(header_row + 1L, nrow(raw_mat)), seq_len(last_col), drop = FALSE]
  }
  data <- tibble::as_tibble(body, .name_repair = "minimal")
  names(data) <- data_clean_names(header)
  data |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    dplyr::filter(!dplyr::if_all(
      dplyr::everything(),
      ~ is.na(.x) | !nzchar(stringr::str_squish(.x))
    ))
}

data_read_interactive_raw <- function(path, sheet) {
  raw <- suppressMessages(readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal",
    trim_ws = FALSE
  ))
  raw_mat <- as.matrix(raw)
  storage.mode(raw_mat) <- "character"
  raw_mat
}

iprofile_parse_matrix <- function(raw_mat, path, sheet, meta = NULL, Clean = TRUE) {
  if (!isTRUE(Clean)) {
    data <- tibble::as_tibble(raw_mat, .name_repair = "minimal")
    names(data) <- paste0("col_", seq_len(ncol(data)))
    data <- data_add_metadata(data, path, sheet, meta)
    data$source_category_key[
      is.na(data$source_category_key) | !nzchar(data$source_category_key)
    ] <- "industry_profile"
    data$source_category[
      is.na(data$source_category) | !nzchar(data$source_category)
    ] <- "Industry Profile"
    return(data)
  }

  sheet_key <- stringr::str_to_lower(stringr::str_squish(sheet))
  if (identical(sheet_key, "employment and wages")) {
    table_type <- "employment_wages"
    required <- c("^area$", "^year$", "^employment$")
  } else if (identical(sheet_key, "occupational wages")) {
    table_type <- "occupational_wages"
    required <- c("^soc code$", "^occupation$", "avg hourly")
  } else if (identical(sheet_key, "occupations of employment")) {
    table_type <- "occupations_of_employment"
    required <- c("^soc code$", "^occupation$", "share of this industry")
  } else {
    oed_abort(
      "oed_schema_drift",
      paste0("Unsupported Industry Profile sheet: ", sheet),
      path = path,
      sheet = sheet
    )
  }

  header_row <- data_find_named_header(raw_mat, required)
  if (is.na(header_row)) {
    oed_abort(
      "oed_schema_drift",
      paste0("Industry Profile sheet did not contain its expected header: ", sheet),
      path = path,
      sheet = sheet
    )
  }
  data <- data_table_from_header(raw_mat, header_row)

  if (identical(table_type, "employment_wages")) {
    data$year <- suppressWarnings(as.integer(data$year))
    for (name in intersect(c("units", "employment", "wages", "avg_annual_wage"), names(data))) {
      data[[name]] <- data_parse_number(data[[name]])
    }
    data <- dplyr::filter(
      data,
      !is.na(.data$year),
      !is.na(.data$area),
      nzchar(stringr::str_squish(.data$area))
    )
  } else if (identical(table_type, "occupational_wages")) {
    data$soc_code <- stringr::str_squish(as.character(data$soc_code))
    numeric_columns <- setdiff(names(data), c("soc_code", "occupation"))
    for (name in numeric_columns) data[[name]] <- data_parse_number(data[[name]])
    data <- dplyr::filter(data, stringr::str_detect(.data$soc_code, "^[0-9]{6}$"))
  } else {
    data$soc_code <- stringr::str_squish(as.character(data$soc_code))
    employment_column <- grep("^[0-9]{4}_employment", names(data), value = TRUE)
    if (length(employment_column) != 1L) {
      oed_abort(
        "oed_schema_drift",
        "Industry Profile occupations sheet did not expose one year-specific employment column.",
        path = path,
        sheet = sheet
      )
    }
    employment_year <- suppressWarnings(as.integer(substr(employment_column, 1L, 4L)))
    data$employment <- data_parse_number(data[[employment_column]])
    data[[employment_column]] <- NULL
    share_names <- setdiff(names(data), c("soc_code", "occupation", "employment"))
    for (name in share_names) data[[name]] <- data_parse_number(data[[name]])
    names(data)[names(data) == "this_occupation_s_share_of_this_industry"] <-
      "occupation_share_of_industry_employment"
    names(data)[names(data) == "this_industry_s_share_of_this_occupation"] <-
      "industry_share_of_occupation_employment"
    data$employment_year <- employment_year
    data <- dplyr::filter(data, stringr::str_detect(.data$soc_code, "^[0-9]{6}$"))
  }

  data <- dplyr::mutate(data, profile_table = table_type, .before = 1L)
  data <- data_add_metadata(data, path, sheet, meta, header_row = header_row)
  data$source_category_key[
    is.na(data$source_category_key) | !nzchar(data$source_category_key)
  ] <- "industry_profile"
  data$source_category[
    is.na(data$source_category) | !nzchar(data$source_category)
  ] <- "Industry Profile"
  data
}

business_parse_matrix <- function(raw_mat, path, sheet, meta = NULL, Clean = TRUE) {
  if (!isTRUE(Clean)) {
    data <- tibble::as_tibble(raw_mat, .name_repair = "minimal")
    names(data) <- paste0("col_", seq_len(ncol(data)))
    return(data_add_metadata(data, path, sheet, meta))
  }

  header_row <- data_find_named_header(
    raw_mat,
    c("^trade name$", "^industry$", "^ownership$")
  )
  if (is.na(header_row)) {
    oed_abort(
      "oed_schema_drift",
      "Business List workbook did not contain the expected business header.",
      path = path,
      sheet = sheet
    )
  }
  data <- data_table_from_header(raw_mat, header_row)
  expected <- c("trade_name", "legal_name", "industry", "ownership")
  if (!all(expected %in% names(data))) {
    oed_abort(
      "oed_schema_drift",
      "Business List columns changed unexpectedly.",
      path = path,
      sheet = sheet
    )
  }
  for (name in expected) data[[name]] <- stringr::str_trim(data[[name]])
  data$legal_name[data$legal_name %in% c("", "NA", "N/A")] <- NA_character_
  data$naics <- stringr::str_extract(data$industry, "^[0-9]{2,6}")
  data$industry_title <- stringr::str_squish(
    stringr::str_remove(data$industry, "^[0-9]{2,6}\\s*-\\s*")
  )
  data <- dplyr::filter(
    data,
    !is.na(.data$naics),
    !is.na(.data$trade_name),
    nzchar(stringr::str_squish(.data$trade_name))
  )
  data <- data_add_metadata(data, path, sheet, meta, header_row = header_row)
  data$source_category_key[
    is.na(data$source_category_key) | !nzchar(data$source_category_key)
  ] <- "business_list"
  data$source_category[
    is.na(data$source_category) | !nzchar(data$source_category)
  ] <- "Business List"
  data
}

data_read_specialized_workbooks <- function(Paths,
                                             Sheets = NULL,
                                             Clean = TRUE,
                                             file_catalog = NULL,
                                             parser) {
  results <- lapply(Paths, function(path) {
    if (!file.exists(path)) stop("File not found: ", path, call. = FALSE)
    if (!data_is_xlsx(path)) {
      oed_abort(
        "oed_invalid_workbook",
        paste0("File is not an xlsx workbook: ", path),
        path = path
      )
    }
    workbook_sheets <- readxl::excel_sheets(path)
    selected_sheets <- data_or(Sheets, workbook_sheets)
    missing_sheets <- setdiff(selected_sheets, workbook_sheets)
    if (length(missing_sheets) > 0L) {
      oed_abort(
        "oed_invalid_input",
        paste0("Workbook sheets not found: ", paste(missing_sheets, collapse = ", ")),
        path = path,
        invalid_values = missing_sheets
      )
    }
    meta <- data_metadata_for_path(path, file_catalog)
    dplyr::bind_rows(lapply(selected_sheets, function(sheet) {
      parser(
        data_read_interactive_raw(path, sheet),
        path = path,
        sheet = sheet,
        meta = meta,
        Clean = Clean
      )
    }))
  })
  dplyr::bind_rows(results)
}

iprofile_read_workbooks <- function(Paths, Sheets = NULL, Clean = TRUE, file_catalog = NULL) {
  data_read_specialized_workbooks(
    Paths,
    Sheets = Sheets,
    Clean = Clean,
    file_catalog = file_catalog,
    parser = iprofile_parse_matrix
  )
}

business_read_workbooks <- function(Paths, Sheets = NULL, Clean = TRUE, file_catalog = NULL) {
  data_read_specialized_workbooks(
    Paths,
    Sheets = Sheets,
    Clean = Clean,
    file_catalog = file_catalog,
    parser = business_parse_matrix
  )
}
