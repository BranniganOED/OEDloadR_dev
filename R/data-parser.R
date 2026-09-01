# Generic QualityInfo workbook parsing and metadata normalization.

data_find_header_row <- function(raw_mat) {
  if (nrow(raw_mat) == 0 || ncol(raw_mat) == 0) {
    return(1L)
  }

  non_empty <- apply(raw_mat, 1, function(row) {
    sum(!is.na(row) & nzchar(stringr::str_squish(row)))
  })
  candidates <- which(non_empty >= 2)

  if (length(candidates) == 0) {
    return(1L)
  }

  lookahead <- vapply(candidates, function(row_id) {
    if (row_id < length(non_empty)) {
      min(non_empty[row_id], non_empty[row_id + 1])
    } else {
      0
    }
  }, numeric(1))
  score <- non_empty[candidates] + lookahead - (candidates * 0.01)

  candidates[which.max(score)]
}

data_parse_number <- function(x) {
  x_chr <- stringr::str_squish(as.character(x))
  x_chr[x_chr %in% c("", "-", "--", "-s-", "-S-", "NA", "N/A", "(c)", "(C)")] <- NA_character_
  x_chr <- stringr::str_remove(
    x_chr,
    stringr::regex("^(over|more than|under|less than)\\s*", ignore_case = TRUE)
  )

  is_negative <- str_detect(x_chr, "^\\(.*\\)$")
  is_negative[is.na(is_negative)] <- FALSE
  cleaned <- x_chr |>
    str_replace_all("[,$%]", "") |>
    stringr::str_replace("^\\((.*)\\)$", "\\1")

  out <- suppressWarnings(as.numeric(cleaned))
  out[is_negative & !is.na(out)] <- -abs(out[is_negative & !is.na(out)])
  out
}

data_number_qualifier <- function(x) {
  value <- stringr::str_squish(as.character(x))
  dplyr::case_when(
    stringr::str_detect(
      value,
      stringr::regex("^(over|more than)\\b", ignore_case = TRUE)
    ) ~ "lower_bound",
    stringr::str_detect(
      value,
      stringr::regex("^(under|less than)\\b", ignore_case = TRUE)
    ) ~ "upper_bound",
    TRUE ~ NA_character_
  )
}

data_maybe_parse_number <- function(x, col_name, threshold = 0.9) {
  if (str_detect(col_name, stringr::regex("soc|naics|code|id|title|occupation|industry|name|area|region|geography|county", ignore_case = TRUE))) {
    return(x)
  }

  values <- stringr::str_squish(as.character(x))
  values <- values[!is.na(values) & nzchar(values)]
  missing_token <- toupper(values) %in% c("-", "--", "-S-", "NA", "N/A", "(C)")
  values <- values[!missing_token]

  if (length(values) == 0) {
    return(x)
  }

  parsed <- data_parse_number(values)

  if (mean(!is.na(parsed)) >= threshold) {
    return(data_parse_number(x))
  }

  x
}

data_meta_value <- function(meta, col) {
  if (is.null(meta) || nrow(meta) == 0 || !col %in% names(meta)) {
    return(NA_character_)
  }

  as.character(meta[[col]][1])
}

data_add_metadata <- function(data, path, sheet, meta, header_row = NA_integer_) {
  data |>
    mutate(
      source_workbook = basename(path),
      source_path = normalizePath(path, winslash = "/", mustWork = FALSE),
      source_sheet = sheet,
      source_category_key = data_meta_value(meta, "category_key"),
      source_category = data_meta_value(meta, "category"),
      source_geography = data_meta_value(meta, "geography"),
      source_title = data_meta_value(meta, "file_title"),
      source_url = data_meta_value(meta, "download_url"),
      source_header_row = as.integer(header_row),
      .before = 1
    )
}

data_classify_path <- function(path) {
  file_title <- tools::file_path_sans_ext(basename(path))
  key <- data_title_key(file_title)
  catalog <- oed_data_catalog()
  hit <- catalog |>
    filter(vapply(.data$file_title_key, function(file_key) {
      file_key == key ||
        str_detect(key, stringr::fixed(file_key)) ||
        str_detect(file_key, stringr::fixed(key))
    }, logical(1)))

  if (nrow(hit) == 0) {
    return(tibble::tibble(
      category_key = NA_character_,
      category = NA_character_,
      geography = NA_character_,
      file_title = file_title,
      download_url = NA_character_
    ))
  }

  hit |>
    dplyr::slice_head(n = 1) |>
    mutate(download_url = NA_character_)
}

data_metadata_for_path <- function(path, file_catalog = NULL) {
  path_norm <- normalizePath(path, winslash = "/", mustWork = FALSE)

  if (!is.null(file_catalog)) {
    for (path_col in intersect(c("path", "destination_path"), names(file_catalog))) {
      catalog_paths <- normalizePath(file_catalog[[path_col]], winslash = "/", mustWork = FALSE)
      hit <- which(catalog_paths == path_norm)

      if (length(hit) > 0) {
        return(file_catalog[hit[1], ])
      }
    }
  }

  data_classify_path(path)
}

data_read_sheet <- function(path, sheet, Clean = TRUE, meta = NULL) {
  raw <- suppressMessages(read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    .name_repair = "minimal",
    trim_ws = FALSE
  ))

  raw_mat <- as.matrix(raw)
  storage.mode(raw_mat) <- "character"

  if (!isTRUE(Clean)) {
    data <- tibble::as_tibble(raw_mat, .name_repair = "minimal")
    names(data) <- paste0("col_", seq_len(ncol(data)))
    return(data_add_metadata(data, path, sheet, meta))
  }

  if (identical(data_meta_value(meta, "category_key"), "industry_projections")) {
    return(data_projection_parse_matrix(raw_mat, path, sheet, meta = meta))
  }
  if (identical(data_meta_value(meta, "category_key"), "occupational_wage_information")) {
    return(data_wage_parse_matrix(raw_mat, path, sheet, meta = meta))
  }

  header_row <- data_find_header_row(raw_mat)
  active_cols <- which(apply(raw_mat, 2, function(col) {
    any(!is.na(col) & nzchar(stringr::str_squish(col)))
  }))

  if (length(active_cols) == 0) {
    data <- tibble::tibble()
    return(data_add_metadata(data, path, sheet, meta, header_row = header_row))
  }

  last_col <- max(active_cols)
  header <- raw_mat[header_row, seq_len(last_col)]

  data_mat <- if (header_row >= nrow(raw_mat)) {
    matrix(character(), nrow = 0, ncol = last_col)
  } else {
    raw_mat[seq.int(header_row + 1, nrow(raw_mat)), seq_len(last_col), drop = FALSE]
  }

  data <- tibble::as_tibble(data_mat, .name_repair = "minimal")
  names(data) <- data_clean_names(header)

  data <- data |>
    mutate(across(dplyr::everything(), as.character)) |>
    filter(!dplyr::if_all(dplyr::everything(), ~ is.na(.x) | !nzchar(stringr::str_squish(.x))))

  if (identical(data_meta_value(meta, "category_key"), "occupations_in_demand") &&
      "occupation_code" %in% names(data)) {
    data <- data |>
      filter(stringr::str_detect(.data$occupation_code, "^[0-9]{2}-[0-9]{4}$"))
  }

  for (col in names(data)) {
    original <- data[[col]]
    parsed <- data_maybe_parse_number(original, col)
    data[[col]] <- parsed
    suppressed <- !is.na(original) & stringr::str_detect(
      stringr::str_squish(as.character(original)),
      stringr::regex("^-s-$", ignore_case = TRUE)
    )
    if (is.numeric(parsed) && any(suppressed)) {
      data[[paste0(col, "_suppressed")]] <- suppressed
    }
    qualifier <- data_number_qualifier(original)
    if (is.numeric(parsed) && any(!is.na(qualifier))) {
      data[[paste0(col, "_qualifier")]] <- qualifier
    }
  }

  data_add_metadata(data, path, sheet, meta, header_row = header_row)
}

data_read_workbooks <- function(Paths, Sheets = NULL, Clean = TRUE, file_catalog = NULL) {
  workbook_results <- lapply(Paths, function(path) {
    if (!file.exists(path)) {
      stop("File not found: ", path, call. = FALSE)
    }

    if (!data_is_xlsx(path)) {
      stop(
        "File is not an xlsx workbook: ", path,
        ". QualityInfo may have returned an HTML/error page instead of Excel.",
        call. = FALSE
      )
    }

    workbook_sheets <- excel_sheets(path)
    sheets <- data_or(Sheets, workbook_sheets)
    meta <- data_metadata_for_path(path, file_catalog)

    sheet_results <- lapply(sheets, function(sheet) {
      data_read_sheet(path, sheet, Clean = Clean, meta = meta)
    })

    bind_rows(sheet_results)
  })

  bind_rows(workbook_results)
}
