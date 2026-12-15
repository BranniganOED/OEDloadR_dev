# Shared discovery, cache, download, parse, and finalization lifecycle.

oed_resolve_cache <- function(plan, source, request) {
  plan <- oed_validate_plan(plan)
  plan$dataset <- source$dataset
  for (i in seq_len(nrow(plan))) {
    max_age <- if (!is.null(request$max_age)) {
      request$max_age
    } else if ("cache_max_age" %in% names(plan) && is.finite(plan$cache_max_age[[i]])) {
      plan$cache_max_age[[i]]
    } else {
      source$default_max_age
    }
    decision <- oed_cache_decision(
      plan$destination_path[[i]],
      refresh = request$refresh,
      max_age = max_age,
      validator = source$validate_file
    )
    plan$status[[i]] <- decision$status
    plan$status_reason[[i]] <- decision$reason
    plan$cache_valid[[i]] <- decision$cache_existing_valid
    plan$cache_age_days[[i]] <- decision$cache_age_days
  }
  oed_validate_plan(plan)
}

oed_check_download_limit <- function(plan, max_downloads) {
  count <- length(oed_pending_rows(plan))
  if (is.finite(max_downloads) && count > max_downloads) {
    oed_abort(
      "oed_download_limit",
      paste0("The request requires ", count, " downloads; max_downloads is ", max_downloads, "."),
      downloads = count,
      max_downloads = max_downloads
    )
  }
  invisible(count)
}

oed_execute_plan <- function(plan, source, request) {
  plan <- oed_validate_plan(plan)
  pending <- oed_pending_rows(plan)
  if (isTRUE(request$offline) && length(pending) > 0L) {
    oed_abort("oed_offline_cache_miss", "The offline request requires uncached network work.")
  }
  oed_check_download_limit(plan, request$max_downloads)
  session <- if (length(pending) > 0L && is.function(source$open_session)) source$open_session(request) else NULL
  on.exit(oed_close_session(session), add = TRUE)

  for (i in pending) {
    if (isTRUE(request$progress)) message("Downloading ", i, "/", nrow(plan), ": ", plan$item[[i]])
    had_valid_cache <- isTRUE(plan$cache_valid[[i]]) && file.exists(plan$destination_path[[i]])
    plan <- oed_transition(plan, i, "downloading")
    value <- tryCatch(source$fetch(plan[i, , drop = FALSE], session, request), error = identity)
    if (inherits(value, "error")) {
      if (had_valid_cache && isTRUE(tryCatch(source$validate_file(plan$destination_path[[i]]), error = function(error) FALSE))) {
        plan <- oed_transition(plan, i, "stale_cache_used", reason = "refresh_failed", error = value)
        oed_warn("oed_stale_cache_used", paste0("Refresh failed; using valid stale cache: ", conditionMessage(value)))
      } else {
        plan <- oed_transition(plan, i, "download_failed", reason = conditionMessage(value), error = value)
        if (!isTRUE(request$allow_partial)) {
          oed_abort("oed_request_failed", conditionMessage(value), failures = oed_plan_failures(plan))
        }
      }
    } else {
      plan$destination_path[[i]] <- as.character(value)
      plan$cache_valid[[i]] <- TRUE
      plan <- oed_transition(plan, i, "downloaded")
      tryCatch(
        oed_write_cache_metadata(value, plan[i, , drop = FALSE], request$source),
        error = function(error) oed_warn("oed_cache_metadata_write_failed", conditionMessage(error))
      )
    }
  }
  plan
}

oed_parse_plan <- function(plan, source, request) {
  plan <- oed_validate_plan(plan)
  rows <- oed_parseable_rows(plan)
  results <- vector("list", length(rows))
  for (j in seq_along(rows)) {
    i <- rows[[j]]
    if (isTRUE(request$progress)) message("Parsing ", i, "/", nrow(plan), ": ", plan$item[[i]])
    plan <- oed_transition(plan, i, "parsing")
    value <- tryCatch(
      source$parse(
        path = plan$destination_path[[i]],
        parameters = plan$parameters[[i]],
        request = request,
        plan_row = plan[i, , drop = FALSE]
      ),
      error = identity
    )
    if (inherits(value, "error")) {
      plan <- oed_transition(plan, i, "parse_failed", reason = conditionMessage(value), error = value)
      if (!isTRUE(request$allow_partial)) {
        oed_abort("oed_request_failed", conditionMessage(value), failures = oed_plan_failures(plan))
      }
    } else {
      results[[j]] <- value
      plan <- oed_transition(plan, i, "parsed")
    }
  }
  list(data = results[!vapply(results, is.null, logical(1))], plan = plan)
}

oed_finalize_default <- function(parsed, request, source) {
  data <- dplyr::bind_rows(parsed$data)
  new_oed_result(data, request, parsed$plan)
}

oed_load <- function(source, request) {
  oed_validate_source(source, request)
  signature <- oed_request_signature(request)
  local <- !is.null(request$paths)
  if (local) {
    plan <- oed_local_plan(request$paths, source$id, source$validate_file)
    plan$request_signature <- signature
  } else if (isTRUE(request$offline)) {
    plan <- oed_restore_plan(request$destination, source$id)
    if (!"request_signature" %in% names(plan) ||
        nrow(plan) == 0L || any(plan$request_signature != signature)) {
      oed_abort("oed_offline_cache_miss", "The saved plan does not match the offline request.")
    }
  } else {
    plan <- source$discover(request)
    plan <- new_oed_plan(plan, source$id)
    plan$request_signature <- signature
    plan <- oed_resolve_cache(plan, source, request)
  }
  if (isTRUE(request$preview)) return(plan)
  if (any(plan$status == "download_failed")) {
    oed_abort("oed_local_file_invalid", "One or more local workbook paths are missing or invalid.", failures = oed_plan_failures(plan))
  }
  if (!local && !isTRUE(request$offline)) oed_save_plan(plan, request$destination, source$id)
  plan <- oed_execute_plan(plan, source, request)
  if (!local && !isTRUE(request$offline)) oed_save_plan(plan, request$destination, source$id)
  parsed <- oed_parse_plan(plan, source, request)
  failures <- oed_plan_failures(parsed$plan)
  if (length(parsed$data) == 0L && nrow(parsed$plan) > 0L) {
    oed_abort("oed_no_data", "No workbooks were parsed successfully.", failures = failures)
  }
  if (isTRUE(request$allow_partial) && nrow(failures) > 0L) {
    oed_warn(
      "oed_partial_result",
      paste0("The request returned a partial result; ", nrow(failures), " item(s) failed."),
      failures = failures
    )
  }
  source$finalize(parsed, request, source)
}
