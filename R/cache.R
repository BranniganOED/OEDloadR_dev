# Cache locations, freshness decisions, and auditable sidecars.

oed_dataset_names <- c(
  "QCEW", "LAUS", "CES", "Data", "Industry Profiles", "Businesses"
)

oed_data_root <- function() {
  configured <- getOption("OEDloadR.data_dir", NULL)
  if (is.null(configured) || !nzchar(trimws(as.character(configured)[[1L]]))) {
    configured <- Sys.getenv("OEDLOADR_DATA_DIR", unset = "")
  }
  if (is.null(configured) || !nzchar(trimws(as.character(configured)[[1L]]))) {
    configured <- file.path(getwd(), "OEDloadR data")
  }
  normalizePath(as.character(configured)[[1L]], mustWork = FALSE)
}

oed_cache_dir <- function(dataset, destination = NULL) {
  if (!is.null(destination) && length(destination) > 0L &&
      nzchar(trimws(as.character(destination)[[1L]]))) {
    return(as.character(destination)[[1L]])
  }
  dataset <- match.arg(dataset, oed_dataset_names)
  file.path(oed_data_root(), dataset)
}

oed_validate_download_limit <- function(value, name = "max_downloads") {
  if (length(value) != 1L || !is.numeric(value) || is.na(value) || value < 0 ||
      (!is.infinite(value) && value != floor(value))) {
    oed_abort(
      "oed_invalid_input",
      paste0(name, " must be one non-negative whole number of files or Inf."),
      argument = name
    )
  }
  as.numeric(value)
}

oed_cache_sidecar_path <- function(path) paste0(path, ".metadata.json")

oed_cache_age_days <- function(path, now = Sys.time()) {
  if (!file.exists(path)) return(NA_real_)
  as.numeric(difftime(now, file.info(path)$mtime, units = "days"))
}

oed_cache_decision <- function(path,
                               refresh = c("auto", "always", "never"),
                               max_age,
                               validator = oed_validate_xlsx,
                               now = Sys.time()) {
  refresh <- match.arg(refresh)
  if (length(max_age) != 1L || !is.numeric(max_age) || is.na(max_age) || max_age < 0) {
    oed_abort("oed_invalid_input", "max_age must be one non-negative number.", argument = "max_age")
  }
  exists <- file.exists(path)
  valid <- exists && isTRUE(tryCatch(validator(path), error = function(error) FALSE))
  age <- oed_cache_age_days(path, now)
  status <- "planned"
  reason <- "missing_workbook"
  if (exists && !valid) {
    status <- "stale"
    reason <- "invalid_workbook"
  } else if (valid && refresh == "always") {
    status <- "stale"
    reason <- "refresh_always"
  } else if (valid && refresh == "never") {
    status <- "cached"
    reason <- "refresh_never"
  } else if (valid && is.finite(age) && age > max_age) {
    status <- "stale"
    reason <- "max_age_exceeded"
  } else if (valid) {
    status <- "cached"
    reason <- "within_max_age"
  }
  list(
    status = status,
    reason = reason,
    cache_age_days = age,
    cache_max_age_days = as.numeric(max_age),
    cache_existing_valid = valid,
    refresh_policy = refresh
  )
}

oed_cache_parameters <- function(plan_row) {
  fields <- intersect(
    c("request_id", "source", "item", "download_url", "destination_path", "parameters"),
    names(plan_row)
  )
  values <- as.list(plan_row[1L, fields, drop = FALSE])
  lapply(values, function(value) {
    if (is.list(value)) unlist(value, recursive = TRUE, use.names = TRUE) else as.character(value)
  })
}

oed_write_cache_metadata <- function(path, plan_row, source) {
  info <- file.info(path)
  metadata <- list(
    source = source,
    dataset = if ("dataset" %in% names(plan_row)) as.character(plan_row$dataset[[1L]]) else NULL,
    source_url = as.character(plan_row$download_url[[1L]]),
    request_parameters = oed_cache_parameters(plan_row),
    destination_path = normalizePath(path, mustWork = FALSE),
    downloaded_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    package_version = tryCatch(as.character(utils::packageVersion("OEDloadR")), error = function(error) NA_character_),
    file_size = unname(info$size),
    hash = unname(as.character(tools::md5sum(path)[[1L]]))
  )
  metadata_path <- oed_cache_sidecar_path(path)
  oed_atomic_replace(
    metadata_path,
    writer = function(candidate) jsonlite::write_json(
      metadata, candidate, auto_unbox = TRUE, pretty = TRUE, na = "null"
    ),
    validator = function(candidate) file.exists(candidate) && file.info(candidate)$size > 0L
  )
  invisible(metadata)
}
