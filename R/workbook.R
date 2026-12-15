# Shared spreadsheet mechanics. Source semantics stay in source parsers.

oed_or <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

oed_workbook_filename <- function(title) {
  oed_portable_filename(title, key = title, extension = ".xlsx")
}

oed_workbook_path <- function(title, destination) {
  file.path(destination, oed_workbook_filename(title))
}

oed_clean_names <- function(x) {
  names <- as.character(x) |>
    stringr::str_squish() |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", "_") |>
    stringr::str_replace_all("^_|_$", "")
  blank <- is.na(names) | !nzchar(names)
  names[blank] <- paste0("blank_", seq_len(sum(blank)))
  make.unique(names, sep = "_")
}

oed_validate_workbook_file <- function(path) {
  if (!file.exists(path)) {
    oed_abort("oed_invalid_workbook", paste0("File not found: ", path), path = path)
  }
  if (!oed_validate_xlsx(path)) {
    oed_abort(
      "oed_invalid_workbook",
      paste0(
        "File is not an xlsx workbook: ", path,
        ". QualityInfo may have returned an HTML/error page instead of Excel."
      ),
      path = path
    )
  }
  readxl::excel_sheets(path)
}

oed_validate_requested_sheets <- function(workbook_sheets, sheets, path) {
  missing_sheets <- setdiff(sheets, workbook_sheets)
  if (length(missing_sheets) > 0L) {
    oed_abort(
      "oed_invalid_input",
      paste0("Workbook sheets not found: ", paste(missing_sheets, collapse = ", ")),
      path = path,
      invalid_values = missing_sheets
    )
  }
  sheets
}

oed_map_workbooks <- function(paths, reader) {
  lapply(paths, function(path) {
    reader(path, oed_validate_workbook_file(path))
  })
}

oed_map_workbook_sheets <- function(sheets, reader) {
  lapply(sheets, reader)
}
