# Current Employment Statistics source contracts.

ces_type_lookup <- function() {
  tibble::tribble(
    ~type, ~sheet,
    "annual", "Annual",
    "seasonally adjusted", "Seasonally Adjusted",
    "not seasonally adjusted", "Not Seasonally Adjusted"
  )
}

ces_type_details <- function(type) {
  lookup <- ces_type_lookup()
  match <- lookup[lookup$type == type, , drop = FALSE]
  if (nrow(match) != 1L) {
    oed_abort(
      "oed_invalid_input",
      paste0(
        "type must be one of: ",
        paste(lookup$type, collapse = ", "),
        "."
      ),
      argument = "type",
      invalid_values = as.character(type)
    )
  }
  match
}

ces_geography_lookup <- function() {
  state <- tibble::tibble(
    geo_type = "State",
    area_type = "01",
    geography = "Oregon",
    geo_code = "000000"
  )
  counties <- tibble::tibble(
    geo_type = "County",
    area_type = "04",
    geography = c(
      "Baker", "Benton", "Clackamas", "Clatsop", "Columbia", "Coos",
      "Crook", "Curry", "Deschutes", "Douglas", "Gilliam", "Grant",
      "Harney", "Hood River", "Jackson", "Jefferson", "Josephine",
      "Klamath", "Lake", "Lane", "Lincoln", "Linn", "Malheur", "Marion",
      "Morrow", "Multnomah", "Polk", "Sherman", "Tillamook", "Umatilla",
      "Union", "Wallowa", "Wasco", "Washington", "Wheeler", "Yamhill"
    ),
    geo_code = sprintf("%06d", seq.int(1L, 71L, by = 2L))
  )
  metros <- tibble::tibble(
    geo_type = "MSA",
    area_type = "21",
    geography = c(
      "Albany MSA", "Bend MSA", "Corvallis MSA", "Eugene-Springfield MSA",
      "Grants Pass MSA", "Medford MSA", "Portland-Vancouver-Hillsboro MSA",
      "Salem MSA"
    ),
    geo_code = c(
      "010540", "013460", "018700", "021660", "024420", "032780",
      "038900", "041420"
    )
  )

  dplyr::bind_rows(state, counties, metros) |>
    dplyr::mutate(ces_area = paste0("41", .data$area_type, .data$geo_code))
}

ces_geography_key <- function(value) {
  value |>
    stringr::str_squish() |>
    stringr::str_to_lower() |>
    stringr::str_remove("\\s+county$")
}

ces_select_geographies <- function(geographies) {
  lookup <- ces_geography_lookup()
  if (is.null(geographies)) return(lookup)
  if (length(geographies) == 0L || anyNA(geographies)) {
    oed_abort(
      "oed_invalid_input",
      "geographies must contain names or CES area codes.",
      argument = "geographies"
    )
  }

  keys <- ces_geography_key(as.character(geographies))
  matches <- lapply(keys, function(key) {
    lookup[
      ces_geography_key(lookup$geography) == key |
        stringr::str_to_lower(lookup$ces_area) == key,
      ,
      drop = FALSE
    ]
  })
  missing <- vapply(matches, nrow, integer(1)) == 0L
  if (any(missing)) {
    invalid <- as.character(geographies)[missing]
    oed_abort(
      "oed_invalid_input",
      paste0(
        "No matching CES geography for: ", paste(invalid, collapse = ", "),
        ". Inspect oed_ces_options()$geographies for valid names and area codes."
      ),
      argument = "geographies",
      invalid_values = invalid
    )
  }

  dplyr::bind_rows(matches) |>
    dplyr::distinct(dplyr::across(dplyr::all_of("ces_area")), .keep_all = TRUE)
}

ces_portlet_fallback <- function() {
  list(
    id = "QiDatatoolCes_INSTANCE_QC9M3TzTAbOB",
    registry_version = "2026-09-02"
  )
}

ces_parse_number <- function(value) {
  value <- stringr::str_squish(as.character(value))
  value[value %in% c("", "-", "--")] <- NA_character_
  suppressWarnings(as.numeric(stringr::str_replace_all(value, ",", "")))
}

ces_header_row <- function(raw) {
  if (nrow(raw) == 0L || ncol(raw) == 0L) return(NA_integer_)
  hits <- which(stringr::str_to_lower(stringr::str_squish(raw[, 1L])) == "area")
  if (length(hits) == 0L) NA_integer_ else hits[[1L]]
}

ces_header_dates <- function(raw, header_row, type) {
  columns <- seq.int(2L, ncol(raw))
  if (type == "annual") {
    years <- suppressWarnings(as.integer(raw[header_row, columns]))
    dates <- as.Date(sprintf("%04d-01-01", years))
  } else {
    if (header_row >= nrow(raw)) return(rep(as.Date(NA), length(columns)))
    month_lookup <- stats::setNames(seq_len(12L), tolower(month.abb))
    months <- unname(month_lookup[
      substr(stringr::str_to_lower(stringr::str_squish(raw[header_row, columns])), 1L, 3L)
    ])
    years <- suppressWarnings(as.integer(raw[header_row + 1L, columns]))
    dates <- as.Date(sprintf("%04d-%02d-01", years, months))
  }
  dates
}

ces_workbook_geography <- function(raw, expected = NULL) {
  workbook_name <- if (nrow(raw) >= 2L) stringr::str_squish(raw[2L, 1L]) else NA_character_
  if (!is.null(expected)) {
    if (!is.na(workbook_name) && nzchar(workbook_name) &&
        ces_geography_key(workbook_name) != ces_geography_key(expected$geography[[1L]])) {
      oed_abort(
        "oed_source_schema_drift",
        paste0(
          "CES workbook geography is ", workbook_name,
          ", not ", expected$geography[[1L]], "."
        )
      )
    }
    return(expected)
  }

  lookup <- ces_geography_lookup()
  match <- lookup[ces_geography_key(lookup$geography) == ces_geography_key(workbook_name), , drop = FALSE]
  if (nrow(match) == 1L) return(match)
  tibble::tibble(
    geo_type = NA_character_,
    area_type = NA_character_,
    geography = workbook_name,
    geo_code = NA_character_,
    ces_area = NA_character_
  )
}

ces_read_workbook <- function(path, type, geography = NULL) {
  details <- ces_type_details(type)
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(error) character())
  if (!details$sheet[[1L]] %in% sheets) {
    oed_abort(
      "oed_source_schema_drift",
      paste0("CES workbook does not contain the ", details$sheet[[1L]], " sheet."),
      path = path
    )
  }

  raw <- suppressMessages(readxl::read_excel(
    path,
    sheet = details$sheet[[1L]],
    col_names = FALSE,
    .name_repair = "minimal"
  )) |>
    as.matrix()
  header_row <- ces_header_row(raw)
  if (is.na(header_row)) {
    oed_abort("oed_source_schema_drift", "CES workbook has no Area header row.", path = path)
  }
  dates <- ces_header_dates(raw, header_row, type)
  valid_columns <- which(!is.na(dates)) + 1L
  if (length(valid_columns) == 0L) {
    oed_abort("oed_source_schema_drift", "CES workbook has no valid date columns.", path = path)
  }

  series_rows <- seq.int(header_row + 1L, nrow(raw))
  series_names <- stringr::str_squish(raw[series_rows, 1L])
  valid_rows <- !is.na(series_names) & nzchar(series_names)
  series_rows <- series_rows[valid_rows]
  series_names <- series_names[valid_rows]
  if (length(series_rows) == 0L) {
    oed_abort("oed_source_schema_drift", "CES workbook has no series rows.", path = path)
  }

  geography_row <- ces_workbook_geography(raw, geography)
  values <- raw[series_rows, valid_columns, drop = FALSE]
  rows <- length(series_names) * length(valid_columns)
  tibble::tibble(
    geography = rep(geography_row$geography[[1L]], rows),
    geo_type = rep(geography_row$geo_type[[1L]], rows),
    area_type = rep(geography_row$area_type[[1L]], rows),
    geo_code = rep(geography_row$geo_code[[1L]], rows),
    ces_area = rep(geography_row$ces_area[[1L]], rows),
    table_type = rep(type, rows),
    sheet = rep(details$sheet[[1L]], rows),
    series = rep(series_names, each = length(valid_columns)),
    date = rep(dates[valid_columns - 1L], times = length(series_names)),
    employment = ces_parse_number(as.vector(t(values)))
  )
}
