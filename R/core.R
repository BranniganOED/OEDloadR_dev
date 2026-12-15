# Conditions, identifiers, portable paths, and atomic file operations.

oed_empty_failures <- function() {
  tibble::tibble(
    request_id = character(), source = character(), stage = character(),
    url = character(), path = character(), message = character(),
    condition_class = character()
  )
}

oed_condition <- function(class, message, ..., call = NULL) {
  structure(
    c(list(message = as.character(message), call = call), list(...)),
    class = unique(c(class, "oed_condition", "condition"))
  )
}

oed_abort <- function(class, message, ..., call = NULL) {
  stop(oed_condition(c(class, "oed_error", "error"), message, ..., call = call))
}

oed_warn <- function(class, message, ..., call = NULL) {
  condition <- oed_condition(c(class, "oed_warning", "warning"), message, ..., call = call)
  warning(condition)
  invisible(condition)
}

oed_user_agent <- function() {
  version <- tryCatch(as.character(utils::packageVersion("OEDloadR")), error = function(error) "development")
  paste0("OEDloadR/", version, " (+https://www.qualityinfo.org/)")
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
  extension <- as.character(extension)[[1L]]
  if (nzchar(extension) && !startsWith(extension, ".")) extension <- paste0(".", extension)
  extension <- tolower(extension)
  normalized <- stringi::stri_trans_nfkc(as.character(label))
  normalized <- sub(paste0("\\Q", extension, "\\E$"), "", normalized, ignore.case = TRUE)
  readable <- stringi::stri_trans_general(normalized, "Any-Latin; Latin-ASCII")
  readable <- gsub("[[:cntrl:]<>:\"/\\\\|?*]+", "-", readable)
  readable <- gsub("[[:space:]-]+", "-", readable)
  readable <- gsub("^[. -]+|[. -]+$", "", readable)
  if (!nzchar(readable)) readable <- "qualityinfo-workbook"
  if (grepl("^(con|prn|aux|nul|com[1-9]|lpt[1-9])(?:[.]|$)", readable, ignore.case = TRUE)) {
    readable <- paste0("file-", readable)
  }
  suffix <- paste0("--", oed_hash(key), extension)
  max_bytes <- as.integer(max_bytes)
  if (is.na(max_bytes) || max_bytes < nchar(suffix, type = "bytes") + 8L) {
    oed_abort("oed_invalid_filename", "max_bytes is too small for a portable hashed filename.")
  }
  readable <- substr(readable, 1L, max_bytes - nchar(suffix, type = "bytes"))
  readable <- gsub("[. -]+$", "", readable)
  paste0(readable, suffix)
}

oed_validate_xlsx <- function(path) {
  if (!file.exists(path) || is.na(file.info(path)$size) || file.info(path)$size < 4L) return(FALSE)
  if (!identical(readBin(path, what = "raw", n = 2L), charToRaw("PK"))) return(FALSE)
  length(tryCatch(readxl::excel_sheets(path), error = function(error) character())) > 0L
}

oed_with_path_lock <- function(path,
                               code,
                               timeout_seconds = 30,
                               stale_seconds = 600,
                               poll_seconds = 0.05) {
  lock_path <- paste0(path, ".lock")
  started <- Sys.time()
  repeat {
    acquired <- dir.create(lock_path, showWarnings = FALSE)
    if (acquired) break
    age <- as.numeric(difftime(Sys.time(), file.info(lock_path)$mtime, units = "secs"))
    if (is.finite(age) && age > stale_seconds) {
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
  on.exit(unlink(lock_path, recursive = TRUE, force = TRUE), add = TRUE)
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
  if (!isTRUE(tryCatch(validator(temporary_path), error = function(error) FALSE))) {
    oed_abort("oed_invalid_download", paste0("Downloaded content failed validation for: ", destination_path), path = destination_path)
  }
  had_destination <- file.exists(destination_path)
  if (had_destination && !file.rename(destination_path, backup_path)) {
    oed_abort("oed_cache_write_error", paste0("Could not stage the existing file: ", destination_path), path = destination_path)
  }
  if (!file.rename(temporary_path, destination_path)) {
    if (had_destination && file.exists(backup_path)) file.rename(backup_path, destination_path)
    oed_abort("oed_cache_write_error", paste0("Could not install the validated file: ", destination_path), path = destination_path)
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
