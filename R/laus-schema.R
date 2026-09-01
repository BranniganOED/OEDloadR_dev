# LAUS sheet selection, schema normalization, reshaping, and workbook assembly.

laus_sheet_is_unadjusted <- function(sheet) {
  stringr::str_detect(
    stringr::str_to_lower(sheet),
    "not seas|(?:^|_)unadj(?:_|$)"
  )
}

laus_select_sheets <- function(path,
                               Sheets = NULL,
                               SeasonalAdjustment = NULL,
                               Frequency = NULL) {
  workbook_sheets <- readxl::excel_sheets(path)
  if (!is.null(Sheets)) {
    missing <- setdiff(Sheets, workbook_sheets)
    if (length(missing) > 0) {
      stop(
        "LAUS sheet(s) not found in ", path, ": ",
        paste(missing, collapse = ", "),
        call. = FALSE
      )
    }
    return(Sheets)
  }

  if (!is.null(SeasonalAdjustment) && !is.null(Frequency)) {
    adjustments <- laus_resolve_adjustments(SeasonalAdjustment)
    frequencies <- laus_resolve_frequencies(Frequency)
    monthly_sheets <- workbook_sheets[
      stringr::str_detect(workbook_sheets, stringr::regex("^Monthly", ignore_case = TRUE))
    ]
    annual_sheets <- workbook_sheets[
      stringr::str_detect(workbook_sheets, stringr::regex("^Annual", ignore_case = TRUE))
    ]
    if (length(monthly_sheets) == 0 && length(annual_sheets) == 0) {
      monthly_sheets <- workbook_sheets[
        !stringr::str_detect(
          workbook_sheets,
          stringr::regex("_(?:col_all|col)$", ignore_case = TRUE)
        )
      ]
      annual_sheets <- workbook_sheets[
        stringr::str_detect(
          workbook_sheets,
          stringr::regex("_(?:col_all|col)$", ignore_case = TRUE)
        )
      ]
    }
    selected <- character()
    if ("monthly" %in% frequencies) {
      unadjusted <- laus_sheet_is_unadjusted(monthly_sheets)
      selected <- c(
        selected,
        monthly_sheets[
          ("not seasonally adjusted" %in% adjustments & unadjusted) |
            ("seasonally adjusted" %in% adjustments & !unadjusted)
        ]
      )
    }
    if ("annual" %in% frequencies) selected <- c(selected, annual_sheets)
    if (length(selected) > 0) return(unique(selected))
  }

  preferred <- workbook_sheets[stringr::str_detect(
    workbook_sheets,
    stringr::regex("_col_all$", ignore_case = TRUE)
  )]
  if (length(preferred) == 0) {
    preferred <- workbook_sheets[stringr::str_detect(
      workbook_sheets,
      stringr::regex("_col$", ignore_case = TRUE)
    )]
  }
  if (length(preferred) == 0) workbook_sheets else preferred
}

laus_area_lookup_table <- function(AreaLookup) {
  if (is.null(AreaLookup) || nrow(AreaLookup) == 0) {
    return(tibble::tibble(area_key = character(), lookup_area_code = character()))
  }

  required <- c("name", "code")
  if (!all(required %in% names(AreaLookup))) {
    stop(
      "LAUS area metadata must contain name and code columns.",
      call. = FALSE
    )
  }

  AreaLookup |>
    dplyr::transmute(
      area_key = laus_live_key(.data$name),
      lookup_area_code = as.character(.data$code)
    ) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("area_key")), .keep_all = TRUE)
}

laus_attach_area_codes <- function(data, AreaLookup = NULL) {
  if (nrow(data) == 0 || is.null(AreaLookup)) {
    return(data)
  }

  lookup <- laus_area_lookup_table(AreaLookup)

  data |>
    dplyr::mutate(area_key = laus_live_key(.data$geography)) |>
    dplyr::left_join(lookup, by = "area_key") |>
    dplyr::mutate(
      area_code = dplyr::coalesce(
        as.character(.data$area_code),
        as.character(.data$lookup_area_code)
      )
    ) |>
    dplyr::select(-dplyr::all_of(c("area_key", "lookup_area_code")))
}

laus_first_numeric <- function(x) {
  values <- x[!is.na(x)]
  if (length(values) == 0) NA_real_ else values[1]
}

laus_mark_missing_sentinels <- function(data) {
  measures <- intersect(
    c("unemployment_rate", "labor_force", "employed", "unemployed"),
    names(data)
  )
  if (nrow(data) == 0L || length(measures) == 0L ||
      !all(c("date", "frequency") %in% names(data))) {
    return(data)
  }

  # QualityInfo's October 2025 LAUS gap is represented inconsistently: the
  # all-area files omit the month, while selected-area files use numeric zero
  # sentinels. Convert only those known sentinels; retain valid zeros elsewhere.
  known_gap <- data$frequency == "monthly" &
    data$date == as.Date("2025-10-01")
  known_gap[is.na(known_gap)] <- FALSE
  for (measure in measures) {
    sentinel <- known_gap & !is.na(data[[measure]]) & data[[measure]] == 0
    data[[measure]][sentinel] <- NA_real_
  }

  data
}

laus_complete_months <- function(data) {
  if (nrow(data) == 0L || !all(c(
    "geography", "area_code", "date", "frequency"
  ) %in% names(data))) {
    return(data)
  }

  monthly <- data[data$frequency == "monthly" & !is.na(data$date), , drop = FALSE]
  other <- data[data$frequency != "monthly" | is.na(data$date), , drop = FALSE]
  if (nrow(monthly) == 0L) return(data)

  monthly <- monthly |>
    dplyr::group_by(.data$geography, .data$area_code) |>
    tidyr::complete(date = seq.Date(min(.data$date), max(.data$date), by = "month")) |>
    dplyr::ungroup() |>
    dplyr::mutate(frequency = "monthly")

  dplyr::bind_rows(monthly, other)
}

laus_standardize_legacy <- function(data) {
  if (nrow(data) == 0) {
    return(data)
  }

  data |>
    dplyr::mutate(
      area_code = as.character(.data$area_code),
      frequency = dplyr::if_else(
        stringr::str_detect(.data$period, "^[0-9]{4}$"),
        "annual",
        "monthly"
      ),
      seasonal_adjustment = as.character(.data$seasonal_adjustment)
    ) |>
    dplyr::select(dplyr::all_of(c(
      "workbook", "sheet", "geography", "area_code", "date", "period",
      "frequency", "seasonal_adjustment", "unemployment_rate", "labor_force",
      "employed", "unemployed"
    )))
}

laus_pivot_measures <- function(data) {
  if (nrow(data) == 0 || !"measure" %in% names(data) ||
      all(is.na(data$measure))) {
    legacy <- laus_standardize_legacy(data)
    keys <- c("geography", "area_code", "date", "frequency", "seasonal_adjustment")
    duplicate_groups <- duplicated(legacy[keys]) | duplicated(legacy[keys], fromLast = TRUE)
    if (any(duplicate_groups)) {
      duplicated_data <- legacy[duplicate_groups, , drop = FALSE]
      groups <- split(duplicated_data, interaction(duplicated_data[keys], drop = TRUE))
      metrics <- c("unemployment_rate", "labor_force", "employed", "unemployed")
      conflict <- vapply(groups, function(group) {
        any(vapply(group[metrics], function(value) {
          length(unique(value[!is.na(value)])) > 1L
        }, logical(1)))
      }, logical(1))
      if (any(conflict)) {
        first <- groups[[which(conflict)[1L]]]
        oed_abort(
          "oed_laus_conflict",
          paste0(
            "Conflicting LAUS observations share the same geography, period, frequency, and adjustment: ",
            first$geography[[1L]], " / ", first$date[[1L]], "."
          ),
          conflict = first
        )
      }
      legacy <- legacy[!duplicated(legacy[keys]), , drop = FALSE]
    }
    return(laus_mark_missing_sentinels(legacy))
  }

  data <- data[!is.na(data$measure), , drop = FALSE]
  area_code_key <- ifelse(is.na(data$area_code), "<NA>", as.character(data$area_code))
  observation_key <- paste(
    data$geography,
    area_code_key,
    as.integer(data$date),
    data$frequency,
    data$seasonal_adjustment,
    sep = "\u001e"
  )
  measure_key <- paste(observation_key, data$measure, sep = "\u001d")
  duplicated_measure <- duplicated(measure_key) | duplicated(measure_key, fromLast = TRUE)
  if (any(duplicated_measure)) {
    duplicate_ids <- unique(measure_key[duplicated_measure])
    duplicate_values <- split(data$value[duplicated_measure], measure_key[duplicated_measure])
    conflict <- vapply(duplicate_values, function(value) {
      length(unique(value[!is.na(value)])) > 1L
    }, logical(1))
    if (any(conflict)) {
      conflict_key <- names(duplicate_values)[which(conflict)[1L]]
      first <- data[measure_key == conflict_key, , drop = FALSE]
      oed_abort(
        "oed_laus_conflict",
        paste0(
          "Conflicting LAUS observations share the same geography, period, adjustment, and measure: ",
          first$geography[[1L]], " / ", first$date[[1L]], " / ", first$measure[[1L]], "."
        ),
        conflict = first
      )
    }
    keep <- !duplicated(measure_key)
    data <- data[keep, , drop = FALSE]
    observation_key <- observation_key[keep]
    measure_key <- measure_key[keep]
  }

  unique_keys <- unique(observation_key)
  first_rows <- match(unique_keys, observation_key)
  output <- tibble::tibble(
    geography = data$geography[first_rows],
    area_code = as.character(data$area_code[first_rows]),
    date = as.Date(data$date[first_rows]),
    frequency = data$frequency[first_rows],
    seasonal_adjustment = data$seasonal_adjustment[first_rows]
  )
  observation_id <- match(observation_key, unique_keys)

  collapse_metadata <- function(values) {
    values <- as.character(values)
    result <- rep(NA_character_, length(unique_keys))
    choices <- sort(unique(values[!is.na(values) & nzchar(values)]))
    for (choice in choices) {
      ids <- unique(observation_id[values == choice])
      empty <- is.na(result[ids])
      result[ids[empty]] <- choice
      result[ids[!empty]] <- paste0(result[ids[!empty]], "; ", choice)
    }
    result
  }
  output$workbook <- collapse_metadata(data$workbook)
  output$sheet <- collapse_metadata(data$sheet)

  measures <- c("unemployment_rate", "labor_force", "employed", "unemployed")
  for (measure in measures) {
    selected <- data$measure == measure
    selected_keys <- observation_key[selected]
    selected_values <- data$value[selected]
    output[[measure]] <- selected_values[match(unique_keys, selected_keys)]
  }
  date_parts <- as.POSIXlt(output$date, tz = "UTC")
  year_text <- as.character(date_parts$year + 1900L)
  output$period <- ifelse(
    output$frequency == "annual",
    year_text,
    paste0(month.abb[date_parts$mon + 1L], "-", year_text)
  )
  output <- output[, c(
    "workbook", "sheet", "geography", "area_code", "date", "period",
    "frequency", "seasonal_adjustment", "unemployment_rate", "labor_force",
    "employed", "unemployed"
  ), drop = FALSE]
  output <- laus_mark_missing_sentinels(output)
  output[order(output$geography, output$date, output$frequency), , drop = FALSE]
}

laus_resolve_adjustments <- function(SeasonalAdjustment) {
  aliases <- c(
    sa = "seasonally adjusted",
    seasonally_adjusted = "seasonally adjusted",
    nsa = "not seasonally adjusted",
    not_seasonally_adjusted = "not seasonally adjusted"
  )
  values <- stringr::str_to_lower(stringr::str_squish(as.character(SeasonalAdjustment)))
  values <- unname(ifelse(values %in% names(aliases), aliases[values], values))
  if (any(values == "both")) {
    values <- c(values[values != "both"], "seasonally adjusted", "not seasonally adjusted")
  }
  allowed <- c("seasonally adjusted", "not seasonally adjusted")
  if (length(values) == 0 || any(!values %in% allowed)) {
    stop(
      "SeasonalAdjustment must be 'seasonally adjusted', 'not seasonally adjusted', or 'both'.",
      call. = FALSE
    )
  }
  unique(values)
}

laus_resolve_frequencies <- function(Frequency) {
  values <- stringr::str_to_lower(stringr::str_squish(as.character(Frequency)))
  if (any(values == "both")) {
    values <- c(values[values != "both"], "monthly", "annual")
  }
  allowed <- c("monthly", "annual")
  if (length(values) == 0 || any(!values %in% allowed)) {
    stop("Frequency must be 'monthly', 'annual', or 'both'.", call. = FALSE)
  }
  unique(values)
}

laus_resolve_measures <- function(Measures) {
  aliases <- c(
    ur = "unemployment_rate",
    unemp_rate = "unemployment_rate",
    lf = "labor_force",
    unemp = "unemployed",
    emp = "employed"
  )
  values <- stringr::str_to_lower(stringr::str_squish(as.character(Measures)))
  values <- unname(ifelse(values %in% names(aliases), aliases[values], values))
  allowed <- c("unemployment_rate", "labor_force", "unemployed", "employed")
  if (length(values) == 0 || any(!values %in% allowed)) {
    stop(
      "Measures must use unemployment_rate, labor_force, unemployed, or employed (or their short names).",
      call. = FALSE
    )
  }
  unique(values)
}

laus_resolve_year_range <- function(StartYear = NULL, EndYear = NULL) {
  if (xor(is.null(StartYear), is.null(EndYear))) {
    oed_abort(
      "oed_invalid_input",
      "Provide both StartYear and EndYear, or neither.",
      argument = "StartYear, EndYear"
    )
  }
  if (is.null(StartYear)) return(NULL)
  if (length(StartYear) != 1L || length(EndYear) != 1L) {
    oed_abort(
      "oed_invalid_input",
      "StartYear and EndYear must each contain one year.",
      argument = "StartYear, EndYear"
    )
  }

  start <- suppressWarnings(as.integer(StartYear))
  end <- suppressWarnings(as.integer(EndYear))
  if (is.na(start) || is.na(end) || start < 1900L || end < 1900L) {
    oed_abort(
      "oed_invalid_input",
      "StartYear and EndYear must be valid four-digit years.",
      argument = "StartYear, EndYear"
    )
  }
  if (start > end) {
    oed_abort(
      "oed_invalid_input",
      "StartYear must be less than or equal to EndYear.",
      argument = "StartYear, EndYear"
    )
  }
  list(start = start, end = end)
}

laus_filter_year_range <- function(data, range = NULL) {
  if (is.null(range) || nrow(data) == 0L) return(data)
  years <- suppressWarnings(as.integer(format(data$date, "%Y")))
  result <- data[years >= range$start & years <= range$end, , drop = FALSE]
  if (nrow(result) == 0L) {
    oed_abort(
      "oed_no_data",
      paste0(
        "No LAUS observations fall between ", range$start,
        " and ", range$end, "."
      ),
      start_year = range$start,
      end_year = range$end
    )
  }
  result
}

laus_series_prefix <- function(adjustment) {
  switch(
    adjustment,
    "seasonally adjusted" = "sa",
    "not seasonally adjusted" = "nsa",
    "annual average" = "annual",
    stop("Unknown LAUS adjustment: ", adjustment, call. = FALSE)
  )
}

laus_compact_table <- function(data,
                               SeasonalAdjustment = "seasonally adjusted",
                               Frequency = "monthly",
                               Measures = c(
                                 "unemployment_rate",
                                 "labor_force",
                                 "unemployed",
                                 "employed"
                               ),
                               Metadata = FALSE) {
  adjustments <- laus_resolve_adjustments(SeasonalAdjustment)
  frequencies <- laus_resolve_frequencies(Frequency)
  measures <- laus_resolve_measures(Measures)
  if (nrow(data) == 0) return(data)

  keep <- data$frequency %in% frequencies & (
    data$frequency == "annual" |
      data$seasonal_adjustment %in% adjustments
  )
  current_month <- as.Date(format(Sys.Date(), "%Y-%m-01"))
  keep <- keep & (
    data$frequency != "monthly" |
      is.na(data$date) |
      data$date <= current_month
  )
  data <- data[keep, , drop = FALSE]
  if (nrow(data) == 0) {
    stop(
      "No LAUS observations match the requested Frequency and SeasonalAdjustment.",
      call. = FALSE
    )
  }

  available_frequencies <- unique(data$frequency)
  missing_frequencies <- setdiff(frequencies, available_frequencies)
  monthly_adjustments <- unique(data$seasonal_adjustment[data$frequency == "monthly"])
  missing_adjustments <- if ("monthly" %in% frequencies) {
    setdiff(adjustments, monthly_adjustments)
  } else {
    character()
  }
  if (length(missing_frequencies) > 0L || length(missing_adjustments) > 0L) {
    details <- c(
      if (length(missing_frequencies)) {
        paste0("frequency: ", paste(missing_frequencies, collapse = ", "))
      },
      if (length(missing_adjustments)) {
        paste0("seasonal adjustment: ", paste(missing_adjustments, collapse = ", "))
      }
    )
    oed_abort(
      "oed_laus_missing_series",
      paste0(
        "LAUS inputs do not contain every requested series (",
        paste(details, collapse = "; "), ")."
      ),
      missing_frequencies = missing_frequencies,
      missing_adjustments = missing_adjustments
    )
  }

  keys <- c("geography", "area_code", "date", "frequency")
  output <- data |>
    dplyr::distinct(dplyr::across(dplyr::all_of(keys)))

  available_adjustments <- unique(data$seasonal_adjustment)
  for (adjustment in available_adjustments) {
    prefix <- laus_series_prefix(adjustment)
    part <- data[data$seasonal_adjustment == adjustment, , drop = FALSE]
    part <- part |>
      dplyr::select(
        dplyr::all_of(keys),
        dplyr::all_of(measures),
        dplyr::any_of(c("workbook", "sheet", "period"))
      ) |>
      dplyr::distinct(dplyr::across(dplyr::all_of(keys)), .keep_all = TRUE)

    names(part)[match(measures, names(part))] <- paste0(
      prefix,
      "_",
      c("ur", "lf", "unemployed", "employed")[match(measures, c(
        "unemployment_rate", "labor_force", "unemployed", "employed"
      ))]
    )
    if (isTRUE(Metadata)) {
      metadata_names <- intersect(c("workbook", "sheet", "period"), names(part))
      names(part)[match(metadata_names, names(part))] <- paste0(
        prefix, "_", metadata_names
      )
    } else {
      part <- part |>
        dplyr::select(-dplyr::any_of(c("workbook", "sheet", "period")))
    }
    output <- dplyr::full_join(output, part, by = keys)
  }

  output <- laus_complete_months(output)

  output <- output |>
    dplyr::mutate(
      year = as.integer(format(.data$date, "%Y")),
      month = ifelse(
        .data$frequency == "monthly",
        as.integer(format(.data$date, "%m")),
        NA_integer_
      )
    ) |>
    dplyr::arrange(.data$year, .data$month, .data$geography)

  suffixes <- c(
    unemployment_rate = "ur",
    labor_force = "lf",
    unemployed = "unemployed",
    employed = "employed"
  )
  expected <- unique(unlist(lapply(available_adjustments, function(adjustment) {
    paste0(laus_series_prefix(adjustment), "_", unname(suffixes[measures]))
  })))
  missing_measure_data <- expected[!vapply(expected, function(column) {
    column %in% names(output) && any(!is.na(output[[column]]))
  }, logical(1))]
  if (length(missing_measure_data) > 0L) {
    oed_abort(
      "oed_laus_missing_measure",
      paste0(
        "LAUS output is missing requested measure observations: ",
        paste(missing_measure_data, collapse = ", "), "."
      ),
      measures = missing_measure_data
    )
  }

  measure_columns <- as.vector(outer(
    unique(vapply(available_adjustments, laus_series_prefix, character(1))),
    c("ur", "lf", "unemployed", "employed"),
    paste,
    sep = "_"
  ))
  measure_columns <- intersect(measure_columns, names(output))
  base_columns <- c("year", "month", "area_code", "geography")
  if (isTRUE(Metadata)) {
    base_columns <- c(base_columns, "date", "frequency")
  } else {
    output <- output |>
      dplyr::select(-dplyr::any_of(c("date", "period", "frequency")))
  }
  output |>
    dplyr::select(
      dplyr::all_of(base_columns),
      dplyr::all_of(measure_columns),
      dplyr::everything()
    )
}

laus_filter_geographies <- function(data, Geographies = NULL) {
  if (is.null(Geographies) || length(Geographies) == 0 || nrow(data) == 0) {
    return(data)
  }

  keys <- laus_live_key(Geographies)
  keep <- laus_live_key(data$geography) %in% keys |
    laus_live_key(data$sheet) %in% keys |
    as.character(data$area_code) %in% as.character(Geographies)

  if (!any(keep)) {
    stop(
      "No matching LAUS geographies or sheets. Available sheets: ",
      paste(unique(data$sheet), collapse = ", "),
      call. = FALSE
    )
  }

  data[keep, , drop = FALSE]
}

laus_read_workbooks <- function(Paths,
                                Sheets = NULL,
                                Geographies = NULL,
                                AreaLookup = NULL,
                                SeasonalAdjustment = NULL,
                                Frequency = NULL) {
  workbook_results <- lapply(Paths, function(path) {
    if (!file.exists(path)) {
      stop("File not found: ", path, call. = FALSE)
    }
    if (!data_is_xlsx(path)) {
      stop("File is not an xlsx workbook: ", path, call. = FALSE)
    }

    sheets <- laus_select_sheets(
      path,
      Sheets = Sheets,
      SeasonalAdjustment = SeasonalAdjustment,
      Frequency = Frequency
    )
    sheet_results <- lapply(sheets, function(sheet) {
      tryCatch(
        laus_read_sheet(path, sheet),
        error = function(e) {
          if (!is.null(Sheets)) {
            stop(e)
          }
          NULL
        }
      )
    })
    sheet_results <- Filter(Negate(is.null), sheet_results)
    if (length(sheet_results) == 0) {
      stop("No parseable LAUS sheets found in: ", path, call. = FALSE)
    }
    dplyr::bind_rows(sheet_results)
  })

  parsed <- dplyr::bind_rows(workbook_results)
  parsed <- laus_attach_area_codes(parsed, AreaLookup = AreaLookup)
  parsed <- laus_pivot_measures(parsed)

  parsed |>
    laus_filter_geographies(Geographies = Geographies) |>
    dplyr::arrange(.data$geography, .data$date, .data$frequency)
}
