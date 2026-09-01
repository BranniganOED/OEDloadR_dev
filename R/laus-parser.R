# LAUS workbook schema detection, parsing, normalization, and filtering.

laus_clean_names <- function(x) {
  cleaned <- x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_|_$", "")

  blank <- is.na(cleaned) | !nzchar(cleaned)
  cleaned[blank] <- paste0("blank_", seq_len(sum(blank)))
  make.unique(cleaned, sep = "_")
}

laus_find_header_row <- function(raw_mat) {
  if (nrow(raw_mat) == 0 || ncol(raw_mat) == 0) return(NA_integer_)

  row_names <- lapply(seq_len(nrow(raw_mat)), function(row_id) {
    laus_clean_names(raw_mat[row_id, ])
  })
  metric_names <- c(
    "unemp_rate", "unemployment_rate", "labor_force", "employed", "unemployed"
  )

  detailed <- vapply(row_names, function(names) {
    "period" %in% names && sum(names %in% metric_names) >= 3
  }, logical(1))
  if (any(detailed)) return(which(detailed)[1])

  summary <- vapply(row_names, function(names) {
    any(names %in% c("period", "year", "date")) &&
      sum(names %in% metric_names) >= 3
  }, logical(1))
  matches <- which(summary)
  if (length(matches) == 0) NA_integer_ else matches[1]
}

laus_find_column <- function(column_names, candidates) {
  hit <- which(column_names %in% candidates)
  if (length(hit) == 0) NA_character_ else column_names[hit[1]]
}

laus_parse_number <- function(x) {
  value <- x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_remove_all(stringr::regex("\\(p\\)", ignore_case = TRUE)) |>
    stringr::str_replace_all("[,%]", "")
  value[value %in% c("", "-", "--", "NA", "N/A")] <- NA_character_
  suppressWarnings(as.numeric(value))
}

laus_parse_date <- function(x) {
  value <- stringr::str_squish(as.character(x))
  value <- stringr::str_remove_all(
    value, stringr::regex("\\(p\\)", ignore_case = TRUE)
  )
  value <- stringr::str_squish(value)
  value[!nzchar(value)] <- NA_character_

  out <- rep(as.Date(NA), length(value))
  formats <- c(
    "%d-%b-%Y", "%d-%B-%Y", "%d-%b %Y", "%d-%B %Y",
    "%Y-%m-%d", "%m/%d/%Y"
  )
  for (format in formats) {
    missing <- is.na(out) & !is.na(value)
    if (!any(missing)) break
    candidate <- value[missing]
    if (format %in% c("%d-%b-%Y", "%d-%B-%Y", "%d-%b %Y", "%d-%B %Y")) {
      candidate <- paste0("01-", candidate)
    }
    parsed <- tryCatch(
      suppressWarnings(as.Date(candidate, format = format)),
      error = function(error) rep(as.Date(NA), length(candidate))
    )
    out[missing] <- parsed
  }

  year_only <- is.na(out) & !is.na(value) &
    stringr::str_detect(value, "^[0-9]{4}$")
  if (any(year_only)) {
    out[year_only] <- as.Date(
      paste0(value[year_only], "-01-01"),
      format = "%Y-%m-%d"
    )
  }
  out
}

laus_adjustment_from_text <- function(x) {
  text <- stringr::str_to_lower(stringr::str_squish(as.character(x)))

  if (stringr::str_detect(text, "not seasonally adjusted")) {
    return("not seasonally adjusted")
  }
  if (stringr::str_detect(text, "seasonally adjusted")) {
    return("seasonally adjusted")
  }
  if (stringr::str_detect(text, "annual averages?")) {
    return("annual average")
  }

  NA_character_
}

laus_measure_from_text <- function(x) {
  text <- stringr::str_to_lower(stringr::str_squish(as.character(x)))
  text <- stringr::str_replace_all(text, "[^a-z0-9]+", " ")

  if (stringr::str_detect(text, "unemployment rate|unemp rate")) {
    return("unemployment_rate")
  }
  if (stringr::str_detect(text, "civilian labor force|labor force")) {
    return("labor_force")
  }
  if (stringr::str_detect(text, "number of unemployed|unemployed")) {
    return("unemployed")
  }
  if (stringr::str_detect(text, "number of employed|employed")) {
    return("employed")
  }

  NA_character_
}

laus_find_wide_header_row <- function(raw_mat) {
  if (nrow(raw_mat) == 0 || ncol(raw_mat) == 0) {
    return(NA_integer_)
  }

  first_col <- laus_clean_names(raw_mat[, 1])
  hit <- which(first_col == "area")
  if (length(hit) == 0) NA_integer_ else hit[1]
}

laus_wide_sheet_metadata <- function(raw_mat, sheet) {
  header_row <- laus_find_wide_header_row(raw_mat)
  if (is.na(header_row) || nrow(raw_mat) < 3) {
    return(NULL)
  }

  first_values <- as.character(raw_mat[seq_len(min(5, nrow(raw_mat))), 1])
  frequency <- if (any(stringr::str_detect(
    stringr::str_to_lower(first_values), "annual averages?"
  ), na.rm = TRUE)) {
    "annual"
  } else {
    "monthly"
  }

  measure <- laus_measure_from_text(raw_mat[2, 1])
  if (is.na(measure)) {
    return(NULL)
  }

  adjustment_text <- paste(first_values, collapse = " ")
  seasonal_adjustment <- if (frequency == "annual") {
    "annual average"
  } else {
    laus_adjustment_from_text(adjustment_text)
  }

  list(
    header_row = header_row,
    frequency = frequency,
    measure = measure,
    seasonal_adjustment = seasonal_adjustment
  )
}

laus_selected_sheet_metadata <- function(raw_mat, sheet) {
  if (nrow(raw_mat) < 3 || ncol(raw_mat) < 2) return(NULL)

  first_col <- laus_clean_names(raw_mat[, 1])
  header_row <- which(first_col == "year")
  if (length(header_row) == 0) return(NULL)
  header_row <- header_row[1]

  measure_text <- stringr::str_squish(as.character(raw_mat[2, 1]))
  is_annual <- stringr::str_detect(
    stringr::str_to_lower(measure_text),
    "all laus measures"
  )
  measure <- if (is_annual) NA_character_ else laus_measure_from_text(measure_text)
  if (!is_annual && is.na(measure)) return(NULL)

  list(
    header_row = header_row,
    frequency = if (is_annual) "annual" else "monthly",
    measure = measure,
    seasonal_adjustment = if (is_annual) {
      "annual average"
    } else {
      laus_adjustment_from_text(raw_mat[3, 1])
    },
    geography = stringr::str_squish(as.character(raw_mat[1, 1]))
  )
}

laus_read_wide_matrix <- function(raw_mat, path, sheet, metadata) {
  header_row <- metadata$header_row
  last_col <- ncol(raw_mat)
  data_start <- which(
    seq_len(nrow(raw_mat)) > header_row &
      !is.na(raw_mat[, 1]) &
      nzchar(stringr::str_squish(as.character(raw_mat[, 1])))
  )

  if (length(data_start) == 0 || last_col < 2) {
    return(laus_empty_table())
  }

  data_start <- data_start[1]
  data_rows <- seq.int(data_start, nrow(raw_mat))
  geography <- stringr::str_squish(as.character(raw_mat[data_rows, 1]))
  keep_rows <- !is.na(geography) & nzchar(geography)
  geography <- geography[keep_rows]
  data_rows <- data_rows[keep_rows]

  if (metadata$frequency == "monthly") {
    month_values <- raw_mat[header_row, -1, drop = TRUE]
    year_values <- raw_mat[header_row + 1L, -1, drop = TRUE]
    period_values <- paste0(
      stringr::str_squish(as.character(month_values)),
      "-",
      stringr::str_squish(as.character(year_values))
    )
  } else {
    period_values <- stringr::str_squish(as.character(raw_mat[header_row, -1, drop = TRUE]))
  }

  dates <- laus_parse_date(period_values)
  values <- raw_mat[data_rows, -1, drop = FALSE]
  numeric_values <- matrix(
    laus_parse_number(as.vector(values)),
    nrow = nrow(values),
    ncol = ncol(values),
    byrow = FALSE
  )
  n_areas <- length(geography)
  n_periods <- length(dates)

  result <- tibble::tibble(
    workbook = basename(path),
    sheet = sheet,
    geography = rep(geography, each = n_periods),
    area_code = NA_character_,
    date = rep(dates, times = n_areas),
    period = rep(period_values, times = n_areas),
    frequency = metadata$frequency,
    seasonal_adjustment = metadata$seasonal_adjustment,
    measure = as.vector(t(matrix(
      rep(metadata$measure, nrow(numeric_values) * ncol(numeric_values)),
      nrow = nrow(numeric_values),
      ncol = ncol(numeric_values)
    ))),
    value = as.vector(t(numeric_values))
  )

  if (identical(metadata$measure, "unemployment_rate")) {
    result$value[result$value <= 0 | result$value > 100] <- NA_real_
  }

  result |>
    dplyr::filter(!is.na(.data$date), !is.na(.data$value))
}

laus_read_selected_matrix <- function(raw_mat, path, sheet, metadata) {
  header_row <- metadata$header_row
  active <- which(
    !is.na(raw_mat[header_row, ]) &
      nzchar(stringr::str_squish(as.character(raw_mat[header_row, ])))
  )
  if (length(active) < 2 || header_row >= nrow(raw_mat)) {
    return(laus_empty_table())
  }

  data_rows <- seq.int(header_row + 1L, nrow(raw_mat))
  years <- suppressWarnings(as.integer(raw_mat[data_rows, 1]))
  keep_rows <- !is.na(years)
  years <- years[keep_rows]
  data_rows <- data_rows[keep_rows]

  if (length(years) == 0) return(laus_empty_table())

  if (metadata$frequency == "monthly") {
    month_labels <- stringr::str_squish(as.character(raw_mat[header_row, active[-1]]))
    values <- raw_mat[data_rows, active[-1], drop = FALSE]
    numeric_values <- matrix(
      laus_parse_number(as.vector(values)),
      nrow = nrow(values),
      ncol = ncol(values),
      byrow = FALSE
    )
    periods <- paste(
      rep(month_labels, times = length(years)),
      rep(years, each = length(month_labels)),
      sep = "-"
    )
    measures <- rep(metadata$measure, length(periods))
  } else {
    measure_names <- vapply(
      raw_mat[header_row, active[-1]],
      laus_measure_from_text,
      character(1)
    )
    keep_columns <- !is.na(measure_names)
    measure_names <- measure_names[keep_columns]
    values <- raw_mat[data_rows, active[-1][keep_columns], drop = FALSE]
    numeric_values <- matrix(
      laus_parse_number(as.vector(values)),
      nrow = nrow(values),
      ncol = ncol(values),
      byrow = FALSE
    )
    periods <- rep(as.character(years), each = length(measure_names))
    measures <- rep(measure_names, times = length(years))
  }

  result <- tibble::tibble(
    workbook = basename(path),
    sheet = sheet,
    geography = metadata$geography,
    area_code = NA_character_,
    date = laus_parse_date(periods),
    period = periods,
    frequency = metadata$frequency,
    seasonal_adjustment = metadata$seasonal_adjustment,
    measure = measures,
    value = as.vector(t(numeric_values))
  )

  rate_sentinel <- rep(FALSE, nrow(result))
  if (identical(metadata$measure, "unemployment_rate")) {
    rate_sentinel <- !is.na(result$value) &
      (result$value <= 0 | result$value > 100)
    result$value[rate_sentinel] <- NA_real_
  }

  keep <- !is.na(result$date) & (!is.na(result$value) | rate_sentinel)
  result[keep, , drop = FALSE]
}

laus_geography_from_sheet <- function(sheet) {
  sheet |>
    stringr::str_remove(stringr::regex("_col(?:_all)?$", ignore_case = TRUE)) |>
    stringr::str_replace_all("_", " ") |>
    stringr::str_squish()
}

laus_empty_table <- function() {
  tibble::tibble(
    workbook = character(),
    sheet = character(),
    geography = character(),
    area_code = character(),
    date = as.Date(character()),
    period = character(),
    frequency = character(),
    seasonal_adjustment = character(),
    measure = character(),
    value = numeric(),
    unemployment_rate = numeric(),
    labor_force = numeric(),
    employed = numeric(),
    unemployed = numeric()
  )
}

laus_read_sheet <- function(path, sheet) {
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

  wide_metadata <- laus_wide_sheet_metadata(raw_mat, sheet)
  if (!is.null(wide_metadata)) {
    return(laus_read_wide_matrix(
      raw_mat = raw_mat,
      path = path,
      sheet = sheet,
      metadata = wide_metadata
    ))
  }

  selected_metadata <- laus_selected_sheet_metadata(raw_mat, sheet)
  if (!is.null(selected_metadata)) {
    return(laus_read_selected_matrix(
      raw_mat = raw_mat,
      path = path,
      sheet = sheet,
      metadata = selected_metadata
    ))
  }

  header_row <- laus_find_header_row(raw_mat)

  if (is.na(header_row)) {
    stop("Could not find a LAUS header row in ", path, " / ", sheet, call. = FALSE)
  }

  header <- raw_mat[header_row, ]
  active <- which(!is.na(header) & nzchar(stringr::str_squish(header)))
  if (length(active) == 0 || header_row >= nrow(raw_mat)) {
    return(laus_empty_table())
  }

  last_col <- max(active)
  data_mat <- raw_mat[
    seq.int(header_row + 1L, nrow(raw_mat)),
    seq_len(last_col),
    drop = FALSE
  ]
  data <- tibble::as_tibble(data_mat, .name_repair = "minimal")
  names(data) <- laus_clean_names(header[seq_len(last_col)])

  period_col <- laus_find_column(names(data), c("period", "year", "date"))
  rate_col <- laus_find_column(names(data), c("unemp_rate", "unemployment_rate"))
  labor_force_col <- laus_find_column(names(data), "labor_force")
  employed_col <- laus_find_column(names(data), "employed")
  unemployed_col <- laus_find_column(names(data), "unemployed")

  required <- c(period_col, rate_col, labor_force_col, employed_col, unemployed_col)
  if (any(is.na(required))) {
    stop(
      "LAUS columns are incomplete in ", path, " / ", sheet,
      ". Expected period, unemployment rate, labor force, employed, and unemployed.",
      call. = FALSE
    )
  }

  period <- stringr::str_squish(as.character(data[[period_col]]))

  result <- tibble::tibble(
    workbook = basename(path),
    sheet = sheet,
    geography = laus_geography_from_sheet(sheet),
    area_code = NA_character_,
    date = laus_parse_date(data[[period_col]]),
    period = period,
    frequency = ifelse(
      stringr::str_detect(period, "^[0-9]{4}$"),
      "annual",
      "monthly"
    ),
    seasonal_adjustment = laus_adjustment_from_text(sheet),
    unemployment_rate = laus_parse_number(data[[rate_col]]),
    labor_force = laus_parse_number(data[[labor_force_col]]),
    employed = laus_parse_number(data[[employed_col]]),
    unemployed = laus_parse_number(data[[unemployed_col]])
  )

  valid_date <- !is.na(result$date)
  result[valid_date, , drop = FALSE] |>
    dplyr::arrange(.data$geography, .data$date)
}
