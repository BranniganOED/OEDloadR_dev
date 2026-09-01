# Stable parsing for Industry Employment Projections workbooks.

data_projection_parse_matrix <- function(raw_mat, path, sheet, meta = NULL) {
  normalized <- apply(raw_mat, c(1L, 2L), function(value) {
    stringr::str_to_lower(stringr::str_squish(as.character(value)))
  })
  header_candidates <- which(vapply(seq_len(nrow(normalized)), function(index) {
    row <- normalized[index, ]
    sum(stringr::str_detect(row, "^(?:19|20)[0-9]{2}$"), na.rm = TRUE) >= 2L &&
      any(row == "change", na.rm = TRUE) &&
      any(stringr::str_detect(row, "^%\\s*change$"), na.rm = TRUE)
  }, logical(1)))
  if (length(header_candidates) == 0L) {
    oed_abort(
      "oed_schema_drift",
      "Industry projections workbook did not contain the expected year/change header.",
      path = path,
      sheet = sheet
    )
  }

  header_row <- header_candidates[[1L]]
  header <- stringr::str_squish(as.character(raw_mat[header_row, , drop = TRUE]))
  year_columns <- which(stringr::str_detect(header, "^(?:19|20)[0-9]{2}$"))
  if (length(year_columns) != 2L || min(year_columns) <= 1L) {
    oed_abort(
      "oed_schema_drift",
      "Industry projections workbook did not expose exactly two employment years.",
      path = path,
      sheet = sheet
    )
  }

  active <- which(!is.na(header) & nzchar(header))
  body <- raw_mat[
    seq.int(header_row + 1L, nrow(raw_mat)),
    seq_len(max(active)),
    drop = FALSE
  ]
  base_year <- as.integer(header[year_columns[[1L]]])
  projection_year <- as.integer(header[year_columns[[2L]]])
  change_column <- which(stringr::str_to_lower(header) == "change")[[1L]]
  percent_column <- which(stringr::str_detect(
    stringr::str_to_lower(header), "^%\\s*change$"
  ))[[1L]]

  industry_raw <- as.character(body[, 1L])
  indentation <- nchar(stringr::str_extract(industry_raw, "^\\s*"))
  data <- tibble::tibble(
    industry = stringr::str_squish(industry_raw),
    industry_level = as.integer(indentation %/% 4L),
    base_year = base_year,
    projection_year = projection_year,
    base_year_employment = data_parse_number(body[, year_columns[[1L]]]),
    projected_year_employment = data_parse_number(body[, year_columns[[2L]]]),
    employment_change = data_parse_number(body[, change_column]),
    percent_change = data_parse_number(body[, percent_column])
  ) |>
    dplyr::filter(
      !is.na(.data$industry),
      nzchar(.data$industry),
      !is.na(.data$base_year_employment) | !is.na(.data$projected_year_employment)
    )

  data_add_metadata(data, path, sheet, meta, header_row = header_row)
}
