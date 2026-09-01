# QCEW workbook parsing, NAICS semantics, and lookup contracts.

qcew_or <- function(x, y) {
  if (is.null(x) || length(x) == 0) {
    return(y)
  }

  x
}

qcew_clean_names <- function(x) {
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

qcew_cell <- function(mat, row, col) {
  if (nrow(mat) < row || ncol(mat) < col) {
    return(NA_character_)
  }

  mat[row, col]
}

qcew_is_xlsx <- function(path) {
  oed_xlsx_is_valid(path)
}

qcew_portlet_fallback <- function() {
  list(
    id = "QiDatatoolQcew_INSTANCE_1dJUOCoo6aWa",
    registry_version = "2026-08-07"
  )
}

qcew_discover_portlet_id <- function(response = NULL) {
  fallback <- qcew_portlet_fallback()
  html <- tryCatch(
    if (is.null(response)) "" else httr2::resp_body_string(response),
    error = function(error) ""
  )
  matches <- stringr::str_extract_all(
    html,
    "QiDatatoolQcew_INSTANCE_[A-Za-z0-9]+"
  )[[1L]]
  matches <- unique(matches[!is.na(matches) & nzchar(matches)])
  value <- if (length(matches) == 1L) matches[[1L]] else fallback$id
  attr(value, "discovery") <- if (length(matches) == 1L) "live-page" else "versioned-fallback"
  attr(value, "fallback_registry_version") <- fallback$registry_version
  value
}

qcew_parse_period <- function(period_line) {
  period_line <- stringr::str_squish(as.character(period_line))
  period_pattern <- "(Annual|Q[1-4]|[1-4](?:st|nd|rd|th)\\s+Quarter|Quarter\\s*[1-4])"
  period_match <- stringr::str_match(
    period_line,
    paste0("^(.*)\\.\\s*([0-9]{4})\\s*", period_pattern, "\\s*$")
  )

  if (is.na(period_match[1, 1])) {
    period_match <- stringr::str_match(
      period_line,
      paste0("^(.*)\\.\\s*", period_pattern, "\\s*([0-9]{4})\\s*$")
    )
    if (!is.na(period_match[1, 1])) {
      period_match <- matrix(
        c(
          period_match[1, 1], period_match[1, 2],
          period_match[1, 4], period_match[1, 3]
        ),
        nrow = 1,
        dimnames = list(NULL, c("match", "geography", "year", "period"))
      )
    }
  }

  if (is.na(period_match[1, 1])) {
    return(tibble::tibble(
      geography = period_line,
      year = NA_integer_,
      quarter = NA_integer_,
      period_type = NA_character_,
      period = NA_character_
    ))
  }

  year <- as.integer(period_match[1, 3])
  period_text <- period_match[1, 4]
  is_annual <- str_detect(stringr::str_to_lower(period_text), "annual")
  quarter <- if (is_annual) NA_integer_ else as.integer(stringr::str_extract(period_text, "[1-4]"))

  tibble::tibble(
    geography = stringr::str_squish(period_match[1, 2]),
    year = year,
    quarter = quarter,
    period_type = if (is_annual) "Annual" else "Quarterly",
    period = if (is_annual) as.character(year) else paste0(year, "Q", quarter)
  )
}

qcew_find_header_row <- function(raw_mat) {
  header_rows <- apply(raw_mat, 1, function(row) {
    row <- stringr::str_to_lower(stringr::str_squish(row))
    any(row == "naics", na.rm = TRUE) && (
      any(row == "industry", na.rm = TRUE) ||
        all(c("units", "employment") %in% row)
    )
  })

  match(TRUE, header_rows)
}

qcew_parse_number <- function(x) {
  x <- stringr::str_squish(as.character(x))
  x <- str_replace_all(x, "[,$]", "")
  x[x %in% c("", "-", "(c)", "(C)")] <- NA_character_
  suppressWarnings(as.numeric(x))
}

qcew_period_date <- function(year, quarter) {
  n <- max(length(year), length(quarter))
  if (n == 0L) return(as.Date(character()))

  year <- rep(suppressWarnings(as.integer(year)), length.out = n)
  quarter <- suppressWarnings(as.integer(quarter))
  quarter <- rep(quarter, length.out = n)
  month <- ifelse(is.na(quarter), 1L, (quarter - 1L) * 3L + 1L)
  valid <- !is.na(year) & (is.na(quarter) | quarter %in% seq.int(1L, 4L))
  out <- rep(as.Date(NA), n)
  out[valid] <- as.Date(sprintf("%04d-%02d-01", year[valid], month[valid]))
  out
}

qcew_normalize_naics <- function(x) {
  str_replace_all(stringr::str_squish(as.character(x)), "\\s+", "")
}

qcew_collapse_unique <- function(x) {
  x <- as.character(x)
  x <- x[!is.na(x) & nzchar(x)]

  if (length(x) == 0) {
    return(NA_character_)
  }

  paste(sort(unique(x)), collapse = ", ")
}

qcew_filter_naics <- function(data, NAICS = NULL, NAICSMatch = c("exact", "prefix")) {
  NAICSMatch <- match.arg(NAICSMatch)

  if (is.null(NAICS) || length(NAICS) == 0 || !"naics" %in% names(data)) {
    return(data)
  }

  naics_keys <- qcew_normalize_naics(NAICS)

  keep <- vapply(data$naics, function(code) {
    parts <- unlist(stringr::str_split(qcew_normalize_naics(code), ","))

    if (NAICSMatch == "exact") {
      any(parts %in% naics_keys)
    } else {
      any(vapply(naics_keys, function(key) {
        any(stringr::str_starts(parts, key))
      }, logical(1)))
    }
  }, logical(1))

  data[keep, , drop = FALSE]
}

qcew_naics_found <- function(data, naics_key, NAICSMatch = c("exact", "prefix")) {
  NAICSMatch <- match.arg(NAICSMatch)

  if (nrow(data) == 0 || !"naics" %in% names(data)) {
    return(rep(FALSE, nrow(data)))
  }

  naics_key <- qcew_normalize_naics(naics_key)

  vapply(data$naics, function(code) {
    parts <- unlist(stringr::str_split(qcew_normalize_naics(code), ","))

    if (NAICSMatch == "exact") {
      any(parts == naics_key)
    } else {
      any(stringr::str_starts(parts, naics_key))
    }
  }, logical(1))
}

qcew_empty_naics_availability <- function() {
  tibble::tibble(
    geography = character(),
    qcew_area = character(),
    requested_naics = character(),
    rows_found = integer(),
    period_years_expected = integer(),
    period_years_found = integer(),
    period_years_missing = integer(),
    years_found = character(),
    years_missing = character(),
    periods_found = character(),
    periods_missing = character(),
    ownerships_found = character(),
    found = logical(),
    complete = logical(),
    status = character()
  )
}

#' Extract requested QCEW NAICS availability
#'
#' @param x An object returned by [OED_QCEW_Table()].
#' @return A tibble with one row per requested geography and NAICS combination.
#'   It has zero rows, with stable columns, when no availability was requested
#'   or `x` is unrelated.
#' @export
OED_NAICS_Availability <- function(x) {
  value <- attr(x, "naics_availability", exact = TRUE)
  if (!is.data.frame(value)) return(qcew_empty_naics_availability())
  tibble::as_tibble(value)
}

qcew_naics_availability <- function(data, request_plan, NAICS = NULL, NAICSMatch = c("exact", "prefix")) {
  NAICSMatch <- match.arg(NAICSMatch)

  if (is.null(NAICS) || length(NAICS) == 0) {
    return(qcew_empty_naics_availability())
  }

  expected_grid <- request_plan |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c(
      "geography", "qcew_area", "year", "qcew_period_label"
    )))) |>
    tidyr::crossing(requested_naics = qcew_normalize_naics(NAICS))

  rows_found <- integer(nrow(expected_grid))
  ownerships_found <- character(nrow(expected_grid))

  for (i in seq_len(nrow(expected_grid))) {
    geo_data <- data |>
      dplyr::filter(
        .data$geography == expected_grid$geography[i],
        .data$year == expected_grid$year[i],
        .data$qcew_period_label == expected_grid$qcew_period_label[i]
      )

    matched <- qcew_naics_found(
      geo_data,
      expected_grid$requested_naics[i],
      NAICSMatch = NAICSMatch
    )
    matched_data <- geo_data[matched, , drop = FALSE]
    rows_found[i] <- sum(matched)
    ownerships_found[i] <- if ("ownership" %in% names(matched_data)) {
      qcew_collapse_unique(matched_data$ownership)
    } else {
      NA_character_
    }
  }

  expected_grid <- expected_grid |>
    dplyr::mutate(
      rows_found = rows_found,
      ownerships_found = ownerships_found,
      found_period = .data$rows_found > 0
    )

  expected_grid |>
    dplyr::group_by(.data$geography, .data$qcew_area, .data$requested_naics) |>
    dplyr::summarise(
      rows_found = sum(.data$rows_found),
      period_years_expected = dplyr::n(),
      period_years_found = sum(.data$found_period),
      period_years_missing = dplyr::n() - sum(.data$found_period),
      years_found = qcew_collapse_unique(.data$year[.data$found_period]),
      years_missing = qcew_collapse_unique(.data$year[!.data$found_period]),
      periods_found = qcew_collapse_unique(.data$qcew_period_label[.data$found_period]),
      periods_missing = qcew_collapse_unique(.data$qcew_period_label[!.data$found_period]),
      ownerships_found = qcew_collapse_unique(.data$ownerships_found),
      found = sum(.data$found_period) > 0,
      complete = dplyr::n() == sum(.data$found_period),
      status = dplyr::case_when(
        dplyr::n() == sum(.data$found_period) ~ "found",
        sum(.data$found_period) > 0 ~ "partially found",
        TRUE ~ "not found"
      ),
      .groups = "drop"
    ) |>
    arrange(.data$geography, .data$requested_naics)
}

qcew_message_naics_availability <- function(availability) {
  if (nrow(availability) == 0) {
    return(invisible(NULL))
  }

  if (nrow(availability) > 50) {
    message(
      "NAICS availability: ",
      sum(availability$found),
      " of ",
      nrow(availability),
      " geography/NAICS combinations found. ",
      "Use OED_NAICS_Availability(result) for details."
    )

    missing <- availability |>
      filter(!.data$found)

    if (nrow(missing) > 0) {
      message("First missing combinations:")
      lines <- missing |>
        dplyr::slice_head(n = 50) |>
        mutate(line = paste0(.data$geography, " ", .data$requested_naics, " ", .data$status)) |>
        dplyr::pull(.data$line)
      invisible(lapply(lines, message))
    }

    return(invisible(NULL))
  }

  message("NAICS availability:")

  lines <- availability |>
    mutate(line = paste0(.data$geography, " ", .data$requested_naics, " ", .data$status)) |>
    dplyr::pull(.data$line)
  invisible(lapply(lines, message))

  invisible(NULL)
}

qcew_add_industry_hierarchy <- function(data) {
  if (!"industry" %in% names(data)) {
    return(data)
  }

  industry_raw <- as.character(data$industry)
  industry <- str_trim(industry_raw, side = "left")
  indent_spaces <- nchar(industry_raw) - nchar(industry)
  parent_industry <- character(length(industry))
  stack_levels <- integer(0)
  stack_labels <- character(0)

  for (row_id in seq_along(industry)) {
    if (is.na(industry[row_id]) || !nzchar(industry[row_id])) {
      parent_industry[row_id] <- NA_character_
      next
    }

    this_level <- indent_spaces[row_id]

    while (length(stack_levels) > 0 && dplyr::last(stack_levels) >= this_level) {
      stack_levels <- utils::head(stack_levels, -1)
      stack_labels <- utils::head(stack_labels, -1)
    }

    parent_industry[row_id] <- if (length(stack_labels) == 0) {
      NA_character_
    } else {
      dplyr::last(stack_labels)
    }

    stack_levels <- c(stack_levels, this_level)
    stack_labels <- c(stack_labels, industry[row_id])
  }

  data |>
    mutate(
      industry_raw = industry_raw,
      industry = industry,
      indent_spaces = indent_spaces,
      parent_industry = parent_industry
    ) |>
    dplyr::relocate(industry_raw, indent_spaces, parent_industry, .after = industry)
}

qcew_remove_hierarchy_aliases <- function(data) {
  if (!all(c("naics", "ownership") %in% names(data)) || nrow(data) < 2L) {
    return(data)
  }

  key <- paste(data$naics, data$ownership, sep = "\r")
  duplicated_key <- duplicated(key) | duplicated(key, fromLast = TRUE)
  if (!any(duplicated_key)) return(data)

  measures <- intersect(
    c("units", "employment", "wages", "annual_average_wage",
      "quarterly_average_wage", "average_weekly_wage", "weeks_in_a_q"),
    names(data)
  )
  measure_key <- do.call(paste, c(lapply(data[measures], function(values) {
    ifelse(is.na(values), "<NA>", as.character(values))
  }), sep = "\r"))
  preference <- order(data$indent_spaces, seq_len(nrow(data)), na.last = TRUE)
  alias_key <- paste(key, measure_key, sep = "\r")
  keep <- preference[!duplicated(alias_key[preference])]
  data[sort(keep), , drop = FALSE]
}

qcew_read_sheet <- function(path, sheet, keep_raw_values = FALSE) {
  raw <- suppressMessages(read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    .name_repair = "minimal",
    trim_ws = FALSE
  ))

  raw_mat <- as.matrix(raw)
  storage.mode(raw_mat) <- "character"

  header_row <- qcew_find_header_row(raw_mat)
  if (is.na(header_row)) {
    stop("Could not find a QCEW header row in ", path, " / ", sheet, call. = FALSE)
  }

  header <- raw_mat[header_row, ]
  last_col <- max(which(!is.na(header) & nzchar(stringr::str_squish(header))))
  header <- header[seq_len(last_col)]

  data_mat <- if (header_row >= nrow(raw_mat)) {
    matrix(character(), nrow = 0, ncol = last_col)
  } else {
    raw_mat[
      seq.int(header_row + 1, nrow(raw_mat)),
      seq_len(last_col),
      drop = FALSE
    ]
  }
  data <- tibble::as_tibble(data_mat, .name_repair = "minimal")
  names(data) <- qcew_clean_names(header)

  data <- data |>
    mutate(across(dplyr::everything(), as.character)) |>
    filter(!dplyr::if_all(dplyr::everything(), ~ is.na(.x) | !nzchar(stringr::str_squish(.x))))

  if ("naics" %in% names(data)) {
    data <- data |>
      filter(stringr::str_to_lower(stringr::str_squish(.data$naics)) != "naics")
  }

  period <- qcew_parse_period(qcew_cell(raw_mat, 2, 1))
  downloaded <- stringr::str_remove(qcew_or(qcew_cell(raw_mat, 3, 1), NA_character_), "^Downloaded:\\s*")
  source <- stringr::str_remove(qcew_or(qcew_cell(raw_mat, 4, 1), NA_character_), "^Source:\\s*")

  data <- data |>
    mutate(
      workbook = basename(path),
      path = path,
      sheet = sheet,
      title = qcew_cell(raw_mat, 1, 1),
      downloaded = downloaded,
      source = source,
      geography = period$geography,
      year = period$year,
      quarter = period$quarter,
      period_type = period$period_type,
      period = period$period,
      .before = 1
    ) |>
    qcew_add_industry_hierarchy()

  metric_cols <- intersect(
    c(
      "units",
      "employment",
      "wages",
      "annual_average_wage",
      "quarterly_average_wage",
      "average_weekly_wage",
      "weeks_in_a_q"
    ),
    names(data)
  )

  for (metric_col in metric_cols) {
    raw_values <- data[[metric_col]]

    if (isTRUE(keep_raw_values)) {
      data[[paste0(metric_col, "_raw")]] <- raw_values
    }

    data[[paste0(metric_col, "_suppressed")]] <- str_detect(
      raw_values,
      stringr::regex("^\\s*\\(c\\)\\s*$", ignore_case = TRUE)
    )
    data[[metric_col]] <- qcew_parse_number(raw_values)
  }

  qcew_remove_hierarchy_aliases(data)
}

qcew_read_workbooks <- function(Paths, Sheets = NULL, keep_raw_values = FALSE) {
  workbook_results <- lapply(Paths, function(path) {
    if (!file.exists(path)) {
      stop("File not found: ", path, call. = FALSE)
    }

    if (!qcew_is_xlsx(path)) {
      stop(
        "File is not an xlsx workbook: ", path,
        ". QualityInfo may have returned an HTML/error page instead of Excel.",
        call. = FALSE
      )
    }

    workbook_sheets <- excel_sheets(path)
    qcew_sheets <- workbook_sheets[str_detect(workbook_sheets, stringr::regex("^QCEW", ignore_case = TRUE))]
    sheets <- qcew_or(Sheets, qcew_or(qcew_sheets, workbook_sheets[1]))

    sheet_results <- lapply(sheets, function(sheet) {
      qcew_read_sheet(path, sheet, keep_raw_values = keep_raw_values)
    })

    bind_rows(sheet_results)
  })

  bind_rows(workbook_results)
}

qcew_period_lookup <- tibble::tibble(
  period_input = c("Annual", "00", "Q1", "1", "01", "Q2", "2", "02", "Q3", "3", "03", "Q4", "4", "04"),
  qcew_period_code = c("00", "00", "01", "01", "01", "02", "02", "02", "03", "03", "03", "04", "04", "04"),
  qcew_period_label = c(
    "Annual", "Annual",
    "1st Quarter", "1st Quarter", "1st Quarter",
    "2nd Quarter", "2nd Quarter", "2nd Quarter",
    "3rd Quarter", "3rd Quarter", "3rd Quarter",
    "4th Quarter", "4th Quarter", "4th Quarter"
  )
)

qcew_ownership_lookup <- tibble::tibble(
  ownership_input = c("All Ownerships", "All", "00", "Private", "50", "All Government", "90", "Federal Government", "10", "State Government", "20", "Local Government", "30"),
  qcew_ownership = c("00", "00", "00", "50", "50", "90", "90", "10", "10", "20", "20", "30", "30"),
  qcew_ownership_label = c(
    "All Ownerships", "All Ownerships", "All Ownerships",
    "Private", "Private",
    "All Government", "All Government",
    "Federal Government", "Federal Government",
    "State Government", "State Government",
    "Local Government", "Local Government"
  )
)

qcew_report_type_lookup <- tibble::tibble(
  report_input = c("Summary", "0", "All Industries", "1", "Detailed Industry", "Detailed", "2"),
  qcew_report_type = c("0", "0", "1", "1", "2", "2", "2"),
  qcew_report_type_label = c("Summary", "Summary", "All Industries", "All Industries", "Detailed Industry", "Detailed Industry", "Detailed Industry")
)

qcew_industry_level_lookup <- tibble::tibble(
  level_input = c("Total, all industries", "Total", "0", "Supersector", "1", "Sector", "2", "Subsector", "3", "Industry", "5"),
  qcew_industry_level = c("0", "0", "0", "1", "1", "2", "2", "3", "3", "5", "5")
)
