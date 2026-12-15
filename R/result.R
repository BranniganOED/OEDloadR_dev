# One result metadata contract for every source.

new_oed_result <- function(data, request, plan, source_metadata = list()) {
  plan <- oed_validate_plan(plan)
  failures <- oed_plan_failures(plan)
  status <- as.character(plan$status)
  diagnostics <- structure(list(
    source = request$source,
    files_requested = nrow(plan),
    files_downloaded = sum(plan$download_performed),
    files_reused = sum(!plan$download_performed & status %in% c("cached", "stale_cache_used", "parsed") & plan$cache_valid),
    files_failed = nrow(failures),
    generated_at = Sys.time()
  ), class = c("oed_diagnostics", "list"))
  attr(data, "oed") <- list(
    request = request,
    plan = plan,
    failures = failures,
    diagnostics = diagnostics,
    source = source_metadata
  )
  class(data) <- unique(c(paste0("oed_", request$source), "oed_result", class(data)))
  data
}

#' Extract an OEDloadR acquisition plan
#' @param x An object returned by an `oed_*()` loader.
#' @export
oed_plan <- function(x) attr(x, "oed")$plan

#' Extract OEDloadR diagnostics
#' @param x An object returned by an `oed_*()` loader.
#' @export
oed_diagnostics <- function(x) attr(x, "oed")$diagnostics

#' Extract OEDloadR failures
#' @param x An object returned by an `oed_*()` loader.
#' @export
oed_failures <- function(x) {
  value <- attr(x, "oed")$failures
  if (is.null(value)) oed_empty_failures() else value
}

#' Extract source-specific metadata
#' @param x An object returned by an `oed_*()` loader.
#' @export
oed_source_metadata <- function(x) attr(x, "oed")$source
