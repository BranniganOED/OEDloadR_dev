# Shared cache location, freshness policy, and metadata helpers.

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

oed_dataset_download_dir <- function(dataset, DownloadDir = NULL) {
  if (!is.null(DownloadDir) && length(DownloadDir) > 0L &&
      nzchar(trimws(as.character(DownloadDir)[[1L]]))) {
    return(as.character(DownloadDir)[[1L]])
  }
  dataset <- match.arg(dataset, c(
    "QCEW", "LAUS", "Data", "Industry Profiles", "Businesses"
  ))
  file.path(oed_data_root(), dataset)
}

oed_refresh_policy <- function(Refresh = c("auto", "always", "never"),
                               Overwrite = FALSE) {
  if (isTRUE(Overwrite)) return("always")
  match.arg(Refresh)
}

oed_validate_download_limit <- function(value, name) {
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

oed_cache_max_age <- function(dataset, MaxAge = NULL, current_request = TRUE) {
  if (!is.null(MaxAge)) {
    if (length(MaxAge) != 1L || !is.numeric(MaxAge) || is.na(MaxAge) || MaxAge < 0) {
      oed_abort("oed_invalid_input", "MaxAge must be NULL or one non-negative number of days.", argument = "MaxAge")
    }
    return(as.numeric(MaxAge))
  }
  dataset <- match.arg(dataset, c(
    "QCEW", "LAUS", "Data", "Industry Profiles", "Businesses"
  ))
  if (dataset == "QCEW" && !isTRUE(current_request)) return(90)
  if (dataset == "QCEW") return(7)
  if (dataset == "LAUS") return(1)
  30
}

oed_cache_sidecar_path <- function(path) paste0(path, ".metadata.json")

oed_cache_age_days <- function(path, now = Sys.time()) {
  if (!file.exists(path)) return(NA_real_)
  as.numeric(difftime(now, file.info(path)$mtime, units = "days"))
}

oed_cache_read_metadata <- function(path) {
  metadata_path <- oed_cache_sidecar_path(path)
  if (!file.exists(metadata_path)) return(NULL)
  tryCatch(jsonlite::fromJSON(metadata_path, simplifyVector = FALSE), error = function(error) NULL)
}

oed_cache_normalize_parameters <- function(parameters) {
  if (is.null(parameters)) return(list())
  if (is.data.frame(parameters)) {
    if (nrow(parameters) == 0L) return(list())
    parameters <- as.list(parameters[1L, , drop = FALSE])
  }
  if (!is.list(parameters)) return(list(value = as.character(parameters)))
  lapply(parameters, function(value) as.character(value))
}

oed_cache_decision <- function(path,
                               dataset,
                               Refresh = c("auto", "always", "never"),
                               Overwrite = FALSE,
                               MaxAge = NULL,
                               current_request = TRUE,
                               validator = oed_xlsx_is_valid,
                               now = Sys.time()) {
  policy <- oed_refresh_policy(Refresh, Overwrite)
  exists <- file.exists(path)
  valid <- exists && isTRUE(tryCatch(validator(path), error = function(error) FALSE))
  age <- oed_cache_age_days(path, now)
  max_age <- oed_cache_max_age(dataset, MaxAge, current_request)

  status <- "planned"
  reason <- "missing_workbook"
  if (exists && !valid) {
    status <- "stale"
    reason <- "invalid_workbook"
  } else if (valid && policy == "always") {
    status <- "stale"
    reason <- if (isTRUE(Overwrite)) "overwrite" else "refresh_always"
  } else if (valid && policy == "never") {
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
    cache_max_age_days = max_age,
    metadata_path = oed_cache_sidecar_path(path),
    cache_existing_valid = valid,
    refresh_policy = policy
  )
}

oed_apply_cache_policy <- function(plan,
                                   dataset,
                                   Refresh = c("auto", "always", "never"),
                                   Overwrite = FALSE,
                                   MaxAge = NULL,
                                   current_request = TRUE,
                                   validator = oed_xlsx_is_valid) {
  if (nrow(plan) == 0L) return(plan)
  current_request <- rep_len(current_request, nrow(plan))
  decisions <- lapply(seq_len(nrow(plan)), function(index) {
    oed_cache_decision(
      plan$destination_path[[index]], dataset, Refresh, Overwrite, MaxAge,
      current_request[[index]], validator
    )
  })
  plan$download_status <- vapply(decisions, `[[`, character(1), "status")
  plan$refresh_reason <- vapply(decisions, `[[`, character(1), "reason")
  plan$cache_age_days <- vapply(decisions, `[[`, numeric(1), "cache_age_days")
  plan$cache_max_age_days <- vapply(decisions, `[[`, numeric(1), "cache_max_age_days")
  plan$metadata_path <- vapply(decisions, `[[`, character(1), "metadata_path")
  plan$cache_existing_valid <- vapply(decisions, `[[`, logical(1), "cache_existing_valid")
  plan$refresh_policy <- vapply(decisions, `[[`, character(1), "refresh_policy")
  plan$dataset <- dataset
  plan
}

oed_cache_package_version <- function() {
  tryCatch(as.character(utils::packageVersion("OEDloadR")), error = function(error) NA_character_)
}

oed_write_cache_metadata <- function(path, plan_row, command) {
  info <- file.info(path)
  metadata <- list(
    command = command,
    dataset = if ("dataset" %in% names(plan_row)) as.character(plan_row$dataset[[1L]]) else NULL,
    source_url = if ("download_url" %in% names(plan_row)) as.character(plan_row$download_url[[1L]]) else NULL,
    request_parameters = oed_cache_normalize_parameters(plan_row),
    destination_path = normalizePath(path, mustWork = FALSE),
    downloaded_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    package_version = oed_cache_package_version(),
    file_size = unname(info$size),
    hash = unname(as.character(tools::md5sum(path)[[1L]]))
  )
  metadata_path <- oed_cache_sidecar_path(path)
  oed_atomic_replace(
    metadata_path,
    writer = function(temp_path) {
      jsonlite::write_json(metadata, temp_path, auto_unbox = TRUE, pretty = TRUE, na = "null")
      temp_path
    },
    validator = function(candidate) file.exists(candidate) && file.info(candidate)$size > 0
  )
  invisible(metadata)
}
