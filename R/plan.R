# Canonical acquisition plans and lifecycle transitions.

oed_plan_states <- c(
  "planned", "cached", "stale", "downloading", "downloaded",
  "stale_cache_used", "download_failed", "parsing", "parsed", "parse_failed"
)

oed_plan_transitions <- list(
  planned = c("downloading"),
  stale = c("downloading"),
  cached = c("parsing"),
  downloading = c("downloaded", "stale_cache_used", "download_failed"),
  downloaded = c("parsing"),
  stale_cache_used = c("parsing"),
  parsing = c("parsed", "parse_failed"),
  download_failed = character(),
  parsed = character(),
  parse_failed = character()
)

new_oed_plan <- function(records, source) {
  plan <- tibble::as_tibble(records)
  required <- c("download_url", "destination_path")
  missing <- setdiff(required, names(plan))
  if (length(missing) > 0L) {
    oed_abort("oed_invalid_plan", paste0("Plan is missing: ", paste(missing, collapse = ", "), "."))
  }
  n <- nrow(plan)
  if (!"item" %in% names(plan)) plan$item <- basename(as.character(plan$destination_path))
  if (!"parameters" %in% names(plan)) plan$parameters <- rep(list(list()), n)
  if (!is.list(plan$parameters) || length(plan$parameters) != n) {
    oed_abort("oed_invalid_plan", "parameters must be a list column with one value per plan row.")
  }
  if (!"status" %in% names(plan)) plan$status <- "planned"
  if (!"status_reason" %in% names(plan)) plan$status_reason <- NA_character_
  if (!"cache_valid" %in% names(plan)) plan$cache_valid <- FALSE
  if (!"download_performed" %in% names(plan)) plan$download_performed <- FALSE
  if (!"cache_age_days" %in% names(plan)) plan$cache_age_days <- NA_real_
  if (!"created_at" %in% names(plan)) plan$created_at <- rep(Sys.time(), n)
  if (!"started_at" %in% names(plan)) plan$started_at <- as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC")
  if (!"completed_at" %in% names(plan)) plan$completed_at <- as.POSIXct(rep(NA_real_, n), origin = "1970-01-01", tz = "UTC")
  if (!"error" %in% names(plan)) plan$error <- rep(list(NULL), n)
  plan$source <- source
  if (!"request_id" %in% names(plan)) {
    plan$request_id <- vapply(seq_len(n), function(i) {
      oed_hash(c(source, plan$download_url[[i]], plan$destination_path[[i]], plan$item[[i]]))
    }, character(1))
  }
  plan <- dplyr::relocate(
    plan,
    dplyr::all_of(c(
      "request_id", "source", "item", "download_url", "destination_path",
      "parameters", "status", "status_reason", "cache_valid", "download_performed", "cache_age_days",
      "created_at", "started_at", "completed_at", "error"
    ))
  )
  oed_validate_plan(plan)
}

oed_validate_plan <- function(plan) {
  required <- c(
    "request_id", "source", "item", "download_url", "destination_path",
    "parameters", "status", "status_reason", "cache_valid", "download_performed", "cache_age_days",
    "created_at", "started_at", "completed_at", "error"
  )
  missing <- setdiff(required, names(plan))
  if (!is.data.frame(plan) || length(missing) > 0L) {
    oed_abort("oed_invalid_plan", paste0("Invalid plan; missing fields: ", paste(missing, collapse = ", "), "."))
  }
  invalid <- !as.character(plan$status) %in% oed_plan_states
  if (any(invalid)) {
    oed_abort("oed_invalid_plan", paste0("Unknown plan state: ", plan$status[which(invalid)[[1L]]], "."))
  }
  if (anyNA(plan$request_id) || anyDuplicated(plan$request_id)) {
    oed_abort("oed_invalid_plan", "Plan request_id values must be non-missing and unique.")
  }
  if (!is.list(plan$parameters) || !is.list(plan$error)) {
    oed_abort("oed_invalid_plan", "Plan parameters and error fields must be list columns.")
  }
  plan
}

oed_transition <- function(plan, rows, to, reason = NULL, error = NULL, now = Sys.time()) {
  plan <- oed_validate_plan(plan)
  if (length(to) != 1L || !to %in% oed_plan_states) {
    oed_abort("oed_invalid_transition", paste0("Unknown target plan state: ", to, "."))
  }
  rows <- as.integer(rows)
  if (length(rows) == 0L || anyNA(rows) || any(rows < 1L | rows > nrow(plan))) {
    oed_abort("oed_invalid_transition", "rows must identify existing plan rows.")
  }
  for (i in rows) {
    from <- as.character(plan$status[[i]])
    if (!to %in% oed_plan_transitions[[from]]) {
      oed_abort("oed_invalid_transition", paste0("Illegal plan transition: ", from, " -> ", to, "."))
    }
    plan$status[[i]] <- to
    plan$status_reason[[i]] <- if (is.null(reason)) NA_character_ else as.character(reason)[[1L]]
    if (to %in% c("downloading", "parsing")) plan$started_at[[i]] <- now
    if (to %in% c("downloaded", "stale_cache_used", "download_failed", "parsed", "parse_failed")) {
      plan$completed_at[[i]] <- now
    }
    if (to == "downloaded") plan$download_performed[[i]] <- TRUE
    plan$error[i] <- list(error)
  }
  plan
}

oed_local_plan <- function(paths, source, validator = oed_validate_xlsx) {
  paths <- as.character(paths)
  if (length(paths) == 0L || anyNA(paths) || any(!nzchar(trimws(paths)))) {
    oed_abort("oed_invalid_input", "paths must contain non-empty file paths.", argument = "paths")
  }
  exists <- file.exists(paths)
  valid <- logical(length(paths))
  valid[exists] <- vapply(paths[exists], function(path) {
    isTRUE(tryCatch(validator(path), error = function(error) FALSE))
  }, logical(1))
  plan <- new_oed_plan(
    tibble::tibble(
      item = basename(paths),
      download_url = NA_character_,
      destination_path = paths,
      parameters = rep(list(list(local = TRUE)), length(paths)),
      status = ifelse(valid, "cached", "download_failed"),
      status_reason = ifelse(!exists, "missing_local_file", ifelse(valid, "valid_local_file", "invalid_local_file")),
      cache_valid = valid,
      cache_age_days = vapply(paths, oed_cache_age_days, numeric(1))
    ),
    source = source
  )
  plan
}

oed_pending_rows <- function(plan) which(plan$status %in% c("planned", "stale"))

oed_parseable_rows <- function(plan) {
  which(plan$status %in% c("cached", "downloaded", "stale_cache_used"))
}

oed_plan_failures <- function(plan) {
  failed <- which(plan$status %in% c("download_failed", "parse_failed"))
  if (length(failed) == 0L) return(oed_empty_failures())
  dplyr::bind_rows(lapply(failed, function(i) {
    error <- plan$error[[i]]
    tibble::tibble(
      request_id = plan$request_id[[i]],
      source = plan$source[[i]],
      stage = if (plan$status[[i]] == "parse_failed") "parse" else "download",
      url = as.character(plan$download_url[[i]]),
      path = as.character(plan$destination_path[[i]]),
      message = if (inherits(error, "condition")) conditionMessage(error) else as.character(plan$status_reason[[i]]),
      condition_class = if (inherits(error, "condition")) class(error)[[1L]] else "oed_failure"
    )
  }))
}

oed_plan_manifest_path <- function(destination, source) {
  file.path(
    destination,
    paste0(".", oed_portable_filename(source, key = source, extension = ".rds", max_bytes = 80L))
  )
}

oed_save_plan <- function(plan, destination, source) {
  plan <- oed_validate_plan(plan)
  path <- oed_plan_manifest_path(destination, source)
  oed_atomic_replace(
    path,
    writer = function(temporary_path) saveRDS(plan, temporary_path, version = 3),
    validator = function(temporary_path) {
      value <- tryCatch(readRDS(temporary_path), error = function(error) NULL)
      is.data.frame(value) && isTRUE(tryCatch({
        oed_validate_plan(value)
        TRUE
      }, error = function(error) FALSE))
    }
  )
  invisible(path)
}

oed_restore_plan <- function(destination, source) {
  path <- oed_plan_manifest_path(destination, source)
  if (!file.exists(path)) {
    oed_abort(
      "oed_offline_cache_miss",
      paste0("No saved ", source, " plan exists in ", destination, "."),
      path = path
    )
  }
  value <- tryCatch(readRDS(path), error = function(error) NULL)
  if (is.null(value)) {
    oed_abort("oed_cache_corrupt", paste0("The saved plan is unreadable: ", path), path = path)
  }
  oed_validate_plan(value)
}
