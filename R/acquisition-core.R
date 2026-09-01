# Shared acquisition primitives used by every QualityInfo adapter.

oed_empty_failures <- function() {
  tibble::tibble(
    request_id = character(),
    source = character(),
    stage = character(),
    url = character(),
    path = character(),
    message = character(),
    condition_class = character()
  )
}

oed_condition <- function(class, message, ..., call = NULL) {
  fields <- list(...)
  structure(
    c(list(message = as.character(message), call = call), fields),
    class = unique(c(class, "oed_condition", "condition"))
  )
}

oed_abort <- function(class, message, ..., call = NULL) {
  condition <- oed_condition(
    class = c(class, "oed_error", "error"),
    message = message,
    ...,
    call = call
  )
  stop(condition)
}

oed_user_agent <- function() {
  version <- tryCatch(
    as.character(utils::packageVersion("OEDloadR")),
    error = function(error) "development"
  )
  paste0("OEDloadR/", version, " (+https://www.qualityinfo.org/)")
}

oed_warn <- function(class, message, ..., call = NULL) {
  condition <- oed_condition(
    class = c(class, "oed_warning", "warning"),
    message = message,
    ...,
    call = call
  )
  warning(condition)
  invisible(condition)
}

oed_normalize_failures <- function(failures = NULL) {
  template <- oed_empty_failures()
  if (is.null(failures) || nrow(failures) == 0L) {
    return(template)
  }

  failures <- tibble::as_tibble(failures)
  for (name in setdiff(names(template), names(failures))) {
    failures[[name]] <- NA_character_
  }
  failures <- failures[, names(template), drop = FALSE]
  failures[] <- lapply(failures, as.character)
  failures
}

#' Extract structured request failures
#'
#' @param x An object returned by an OEDloadR loader.
#' @return A tibble with one row per failed request. It has zero rows when the
#'   operation completed without request failures.
#' @export
OED_Failures <- function(x) {
  oed_normalize_failures(attr(x, "oed_failures", exact = TRUE))
}

oed_hash <- function(x, length = 16L) {
  hash <- digest::digest(
    paste(enc2utf8(as.character(x)), collapse = "\u001f"),
    algo = "sha256",
    serialize = FALSE
  )
  substr(hash, 1L, as.integer(length))
}

oed_portable_filename <- function(label,
                                  key = label,
                                  extension = ".xlsx",
                                  max_bytes = 120L) {
  if (length(label) != 1L || is.na(label)) {
    oed_abort("oed_invalid_filename", "A filename label must be one non-missing value.")
  }
  if (length(key) == 0L || anyNA(key)) {
    oed_abort("oed_invalid_filename", "A filename key must be complete and non-missing.")
  }

  extension <- as.character(extension)[1L]
  if (nzchar(extension) && !startsWith(extension, ".")) {
    extension <- paste0(".", extension)
  }
  extension <- tolower(extension)

  normalized <- stringi::stri_trans_nfkc(as.character(label))
  normalized <- sub(paste0("\\Q", extension, "\\E$"), "", normalized, ignore.case = TRUE)
  readable <- stringi::stri_trans_general(normalized, "Any-Latin; Latin-ASCII")
  readable <- gsub("[[:cntrl:]<>:\"/\\\\|?*]+", "-", readable)
  readable <- gsub("[[:space:]-]+", "-", readable)
  readable <- gsub("^[. -]+|[. -]+$", "", readable)
  if (!nzchar(readable)) readable <- "qualityinfo-workbook"

  reserved <- grepl(
    "^(con|prn|aux|nul|com[1-9]|lpt[1-9])(?:[.]|$)",
    readable,
    ignore.case = TRUE
  )
  if (reserved) readable <- paste0("file-", readable)

  suffix <- paste0("--", oed_hash(key), extension)
  max_bytes <- as.integer(max_bytes)
  if (is.na(max_bytes) || max_bytes < nchar(suffix, type = "bytes") + 8L) {
    oed_abort("oed_invalid_filename", "max_bytes is too small for a portable hashed filename.")
  }
  available <- max_bytes - nchar(suffix, type = "bytes")
  readable <- substr(readable, 1L, available)
  readable <- gsub("[. -]+$", "", readable)
  paste0(readable, suffix)
}

oed_xlsx_is_valid <- function(path) {
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size < 4L) {
    return(FALSE)
  }
  if (!identical(readBin(path, what = "raw", n = 2L), charToRaw("PK"))) {
    return(FALSE)
  }
  sheets <- tryCatch(readxl::excel_sheets(path), error = function(error) character())
  length(sheets) > 0L
}

oed_with_path_lock <- function(path,
                               code,
                               timeout_seconds = 30,
                               stale_seconds = 600,
                               poll_seconds = 0.05) {
  lock_path <- paste0(path, ".lock")
  started <- Sys.time()
  acquired <- FALSE

  repeat {
    acquired <- dir.create(lock_path, showWarnings = FALSE)
    if (acquired) break

    lock_info <- file.info(lock_path)
    lock_age <- as.numeric(difftime(Sys.time(), lock_info$mtime, units = "secs"))
    if (is.finite(lock_age) && lock_age > stale_seconds) {
      unlink(lock_path, recursive = TRUE, force = TRUE)
      next
    }

    elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    if (!is.finite(elapsed) || elapsed >= timeout_seconds) {
      oed_abort(
        "oed_cache_lock_timeout",
        paste0("Timed out waiting for the cache lock: ", lock_path),
        path = path,
        lock_path = lock_path
      )
    }
    Sys.sleep(min(poll_seconds, max(0, timeout_seconds - elapsed)))
  }

  if (acquired) on.exit(unlink(lock_path, recursive = TRUE, force = TRUE), add = TRUE)
  force(code)
}

oed_atomic_replace_unlocked <- function(destination_path, writer, validator) {
  dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
  temporary_path <- tempfile(
    pattern = paste0(".", basename(destination_path), "-"),
    tmpdir = dirname(destination_path),
    fileext = ".part"
  )
  backup_path <- paste0(temporary_path, ".previous")
  on.exit(unlink(c(temporary_path, backup_path), force = TRUE), add = TRUE)

  writer(temporary_path)
  valid <- isTRUE(tryCatch(validator(temporary_path), error = function(error) FALSE))
  if (!valid) {
    oed_abort(
      "oed_invalid_download",
      paste0("Downloaded content failed validation for: ", destination_path),
      path = destination_path
    )
  }

  had_destination <- file.exists(destination_path)
  if (had_destination && !file.rename(destination_path, backup_path)) {
    oed_abort(
      "oed_cache_write_error",
      paste0("Could not stage the existing cached file for replacement: ", destination_path),
      path = destination_path
    )
  }

  installed <- file.rename(temporary_path, destination_path)
  if (!installed) {
    if (had_destination && file.exists(backup_path)) {
      file.rename(backup_path, destination_path)
    }
    oed_abort(
      "oed_cache_write_error",
      paste0("Could not install the validated download at: ", destination_path),
      path = destination_path
    )
  }

  if (file.exists(backup_path)) unlink(backup_path, force = TRUE)
  destination_path
}

oed_atomic_replace <- function(destination_path, writer, validator = function(path) TRUE) {
  dir.create(dirname(destination_path), recursive = TRUE, showWarnings = FALSE)
  oed_with_path_lock(
    destination_path,
    oed_atomic_replace_unlocked(destination_path, writer, validator)
  )
}

oed_cache_status <- function(path,
                             overwrite = FALSE,
                             rolling = FALSE,
                             max_age_days = 1,
                             validator = oed_xlsx_is_valid) {
  if (!file.exists(path)) return("planned")
  if (!isTRUE(tryCatch(validator(path), error = function(error) FALSE))) return("stale")
  if (isTRUE(overwrite)) return("stale")
  if (!isTRUE(rolling)) return("cached")

  age_days <- as.numeric(difftime(Sys.time(), file.info(path)$mtime, units = "days"))
  if (is.finite(age_days) && age_days <= max_age_days) "cached" else "stale"
}

oed_network_required <- function(status) {
  as.character(status) %in% c("planned", "stale")
}

oed_prepare_plan <- function(plan, command) {
  plan <- tibble::as_tibble(plan)
  if (!"destination_path" %in% names(plan)) {
    oed_abort("oed_invalid_plan", "A request plan must contain destination_path.")
  }
  if (!"download_status" %in% names(plan)) {
    plan$download_status <- "planned"
  }
  if (!"download_url" %in% names(plan)) plan$download_url <- NA_character_
  plan$command <- command
  plan$request_id <- vapply(
    seq_len(nrow(plan)),
    function(index) oed_hash(c(
      command,
      plan$download_url[[index]],
      plan$destination_path[[index]]
    )),
    character(1)
  )
  plan$planned_at <- Sys.time()
  plan$completed_at <- as.POSIXct(NA, tz = "UTC")
  plan$cache_reason <- ifelse(
    plan$download_status == "cached",
    "accepted existing validated workbook",
    NA_character_
  )
  plan
}

oed_local_path_plan <- function(paths, command) {
  paths <- as.character(paths)
  if (length(paths) == 0L || anyNA(paths) || any(!nzchar(trimws(paths)))) {
    oed_abort(
      "oed_invalid_input",
      "Paths must contain at least one non-missing file path.",
      argument = "Paths",
      invalid_values = paths
    )
  }

  exists <- file.exists(paths)
  valid_workbook <- logical(length(paths))
  valid_workbook[exists] <- vapply(
    paths[exists],
    function(path) isTRUE(tryCatch(
      oed_xlsx_is_valid(path),
      error = function(error) FALSE
    )),
    logical(1)
  )
  status <- ifelse(
    !exists,
    "missing",
    ifelse(valid_workbook, "cached", "invalid")
  )

  plan <- oed_prepare_plan(
    tibble::tibble(
      destination_path = paths,
      download_url = NA_character_,
      download_status = status,
      exists = exists,
      valid_workbook = valid_workbook
    ),
    command
  )
  plan$path <- paths
  dplyr::relocate(
    plan,
    "command", "path", "exists", "valid_workbook"
  )
}

oed_run_download_plan <- function(plan,
                                  command,
                                  download_one,
                                  offline = FALSE,
                                  allow_partial = FALSE,
                                  progress = FALSE) {
  plan <- oed_prepare_plan(plan, command)
  if (isTRUE(offline)) plan <- oed_assert_offline_plan(plan, command)

  paths <- as.character(plan$destination_path)
  failures <- oed_empty_failures()
  pending <- which(oed_network_required(plan$download_status))

  if (length(pending) > 0L && isTRUE(offline)) {
    oed_abort("oed_offline_network_forbidden", paste0(command, " attempted network work in offline mode."))
  }

  for (index in pending) {
    if (isTRUE(progress)) {
      message("Downloading ", index, "/", nrow(plan), ": ", basename(plan$destination_path[[index]]))
    }
    value <- tryCatch(
      download_one(index),
      error = function(error) error
    )
    if (inherits(value, "error")) {
      stale_available <- "cache_existing_valid" %in% names(plan) &&
        isTRUE(plan$cache_existing_valid[[index]]) &&
        file.exists(plan$destination_path[[index]]) &&
        isTRUE(tryCatch(oed_xlsx_is_valid(plan$destination_path[[index]]), error = function(error) FALSE))
      if (stale_available) {
        plan$download_status[[index]] <- "stale_cache_used"
        plan$cache_reason[[index]] <- "refresh_failed"
        paths[[index]] <- plan$destination_path[[index]]
        oed_warn(
          "oed_stale_cache_used",
          paste0(
            command, " could not refresh ", basename(plan$destination_path[[index]]),
            "; the prior validated workbook was retained. ", conditionMessage(value)
          ),
          path = plan$destination_path[[index]],
          request_id = plan$request_id[[index]]
        )
        next
      }
      plan$download_status[[index]] <- "failed"
      failure <- tibble::tibble(
        request_id = plan$request_id[[index]],
        source = command,
        stage = "download",
        url = as.character(plan$download_url[[index]]),
        path = as.character(plan$destination_path[[index]]),
        message = conditionMessage(value),
        condition_class = class(value)[[1L]]
      )
      failures <- dplyr::bind_rows(failures, failure)
      if (!isTRUE(allow_partial)) {
        oed_abort(
          "oed_request_failed",
          paste0(
            command, " failed while downloading request ", index, " of ",
            nrow(plan), ": ", conditionMessage(value)
          ),
          failures = failures,
          request_id = plan$request_id[[index]]
        )
      }
      next
    }
    paths[[index]] <- value
    plan$download_status[[index]] <- "downloaded"
    plan$completed_at[[index]] <- Sys.time()
    plan$cache_reason[[index]] <- NA_character_
    if (file.exists(value)) {
      tryCatch(
        oed_write_cache_metadata(value, plan[index, , drop = FALSE], command),
        error = function(error) {
          oed_warn(
            "oed_cache_metadata_write_failed",
            paste0("Downloaded workbook is valid, but its cache metadata could not be written: ", conditionMessage(error)),
            path = value
          )
        }
      )
    }
  }

  if (nrow(failures) > 0L) {
    oed_warn(
      "oed_partial_result",
      paste0(
        command, " returned an explicitly allowed partial result; ",
        nrow(failures), " request(s) failed. Inspect OED_Failures(result)."
      ),
      failures = failures
    )
  }

  list(plan = plan, paths = paths, failures = failures)
}

oed_manifest_path <- function(download_dir, command) {
  file.path(
    download_dir,
    paste0(".", oed_portable_filename(command, key = command, extension = ".rds", max_bytes = 80L))
  )
}

oed_write_manifest <- function(plan, download_dir, command) {
  path <- oed_manifest_path(download_dir, command)
  oed_atomic_replace(
    path,
    writer = function(temporary_path) saveRDS(plan, temporary_path, version = 3),
    validator = function(temporary_path) {
      value <- tryCatch(readRDS(temporary_path), error = function(error) NULL)
      is.data.frame(value) && all(c("destination_path", "download_status") %in% names(value))
    }
  )
  invisible(path)
}

oed_read_manifest <- function(download_dir, command) {
  path <- oed_manifest_path(download_dir, command)
  if (!file.exists(path)) {
    oed_abort(
      "oed_offline_cache_miss",
      paste0(
        "Offline mode has no saved request manifest for ", command,
        " in ", normalizePath(download_dir, winslash = "/", mustWork = FALSE), "."
      ),
      path = path
    )
  }
  value <- tryCatch(readRDS(path), error = function(error) NULL)
  if (!is.data.frame(value)) {
    oed_abort("oed_cache_corrupt", paste0("The saved request manifest is unreadable: ", path), path = path)
  }
  value
}

oed_assert_offline_plan <- function(plan, command) {
  missing <- !file.exists(plan$destination_path)
  invalid <- !missing & !vapply(plan$destination_path, oed_xlsx_is_valid, logical(1))
  if (any(missing | invalid)) {
    bad <- plan$destination_path[missing | invalid]
    oed_abort(
      "oed_offline_cache_miss",
      paste0(
        command, " cannot complete offline because ", length(bad),
        " required cached workbook(s) are missing or invalid. First path: ", bad[[1L]]
      ),
      paths = bad
    )
  }
  plan$download_status <- "cached"
  plan$cache_reason <- "accepted valid workbook in explicit offline mode"
  plan
}
