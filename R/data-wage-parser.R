# Stable parsing for Occupational Wage Information workbooks.

data_wage_header_column <- function(header, pattern, required = TRUE) {
  hits <- which(stringr::str_detect(header, stringr::regex(pattern, ignore_case = TRUE)))
  if (length(hits) == 0L) {
    if (!isTRUE(required)) return(NA_integer_)
    oed_abort(
      "oed_schema_drift",
      paste0("Occupational wage header did not contain: ", pattern, "."),
      header_pattern = pattern
    )
  }
  hits[[1L]]
}

data_wage_parse_matrix <- function(raw_mat, path, sheet, meta = NULL) {
  header_scan <- raw_mat[seq_len(min(50L, nrow(raw_mat))), , drop = FALSE]
  header_row <- data_find_named_header(
    header_scan,
    c("^occupation code$", "^occupation title$", "mean \\(average\\)")
  )
  if (is.na(header_row)) {
    oed_abort(
      "oed_schema_drift",
      "Occupational wage workbook did not contain the expected wage header.",
      path = path,
      sheet = sheet
    )
  }

  header <- stringr::str_squish(as.character(raw_mat[header_row, , drop = TRUE]))
  active <- which(!is.na(header) & nzchar(header))
  body <- raw_mat[
    seq.int(header_row + 1L, nrow(raw_mat)),
    seq_len(max(active)),
    drop = FALSE
  ]
  normalized <- stringr::str_to_lower(header)
  occupation_code_col <- data_wage_header_column(normalized, "^occupation code$")
  occupation_title_col <- data_wage_header_column(normalized, "^occupation title$")
  soc_level_col <- data_wage_header_column(normalized, "^soc level$")
  area_col <- data_wage_header_column(normalized, "^area name$", required = FALSE)
  employment_col <- data_wage_header_column(normalized, "^(?:19|20)[0-9]{2} employment")
  annual_wage_col <- data_wage_header_column(
    normalized,
    "^(?:19|20)[0-9]{2} annual mean \\(average\\)"
  )

  employment_year <- as.integer(stringr::str_extract(header[employment_col], "(?:19|20)[0-9]{2}"))
  annual_mean_year <- as.integer(stringr::str_extract(header[annual_wage_col], "(?:19|20)[0-9]{2}"))
  area_name <- if (is.na(area_col)) {
    rep(data_or(data_meta_value(meta, "geography"), sheet), nrow(body))
  } else {
    stringr::str_squish(as.character(body[, area_col]))
  }

  value <- function(pattern) {
    column <- data_wage_header_column(normalized, pattern)
    data_parse_number(body[, column])
  }
  data <- tibble::tibble(
    wage_table = if (identical(stringr::str_to_lower(sheet), "all areas")) {
      "all_areas"
    } else {
      "selected_geography"
    },
    area_name = area_name,
    soc_level = suppressWarnings(as.integer(body[, soc_level_col])),
    occupation_code = stringr::str_squish(as.character(body[, occupation_code_col])),
    occupation_title = stringr::str_squish(as.character(body[, occupation_title_col])),
    employment_year = employment_year,
    employment = data_parse_number(body[, employment_col]),
    employment_rse = value("^employment rse"),
    hourly_wage_p10 = value("^10th percentile$"),
    hourly_wage_p25 = value("^25th percentile$"),
    median_hourly_wage = value("^50th percentile"),
    hourly_wage_p75 = value("^75th percentile$"),
    hourly_wage_p90 = value("^90th percentile$"),
    mean_hourly_wage = value("^mean \\(average\\)$"),
    annual_mean_year = annual_mean_year,
    annual_mean_wage = data_parse_number(body[, annual_wage_col]),
    mean_wage_rse = value("^mean wage rse")
  ) |>
    dplyr::filter(stringr::str_detect(.data$occupation_code, "^[0-9]{2}-[0-9]{4}$"))

  data_add_metadata(data, path, sheet, meta, header_row = header_row)
}
