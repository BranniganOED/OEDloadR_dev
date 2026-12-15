# Canonical requests and source specifications.

new_oed_request <- function(source,
                            filters = list(),
                            paths = NULL,
                            destination = NULL,
                            refresh = c("auto", "always", "never"),
                            max_age = NULL,
                            max_downloads = 10L,
                            preview = FALSE,
                            offline = FALSE,
                            allow_partial = FALSE,
                            progress = FALSE,
                            timeout = 60) {
  refresh <- match.arg(refresh)
  if (length(source) != 1L || is.na(source) || !nzchar(trimws(source))) {
    oed_abort("oed_invalid_input", "source must be one non-empty string.", argument = "source")
  }
  if (!is.list(filters)) {
    oed_abort("oed_invalid_input", "filters must be a list.", argument = "filters")
  }
  if (!is.null(paths) && (length(paths) == 0L || anyNA(paths) || any(!nzchar(trimws(paths))))) {
    oed_abort("oed_invalid_input", "paths must contain non-empty file paths.", argument = "paths")
  }
  max_downloads <- oed_validate_download_limit(max_downloads, "max_downloads")
  if (!is.null(max_age) &&
      (length(max_age) != 1L || !is.numeric(max_age) || is.na(max_age) || max_age < 0)) {
    oed_abort("oed_invalid_input", "max_age must be NULL or one non-negative number.", argument = "max_age")
  }
  if (length(timeout) != 1L || !is.numeric(timeout) || !is.finite(timeout) || timeout <= 0) {
    oed_abort("oed_invalid_input", "timeout must be one positive number.", argument = "timeout")
  }
  flags <- list(
    preview = preview,
    offline = offline,
    allow_partial = allow_partial,
    progress = progress
  )
  invalid_flags <- names(flags)[!vapply(flags, function(value) {
    is.logical(value) && length(value) == 1L && !is.na(value)
  }, logical(1))]
  if (length(invalid_flags) > 0L) {
    oed_abort(
      "oed_invalid_input",
      paste0(paste(invalid_flags, collapse = ", "), " must be TRUE or FALSE."),
      argument = invalid_flags[[1L]]
    )
  }
  if (isTRUE(offline) && refresh == "always") {
    oed_abort("oed_invalid_input", "offline and refresh = \"always\" cannot be combined.")
  }

  structure(list(
    source = as.character(source),
    filters = filters,
    paths = if (is.null(paths)) NULL else as.character(paths),
    destination = destination,
    refresh = refresh,
    max_age = max_age,
    max_downloads = max_downloads,
    preview = preview,
    offline = offline,
    allow_partial = allow_partial,
    progress = progress,
    timeout = as.numeric(timeout)
  ), class = "oed_request")
}

new_oed_source <- function(id,
                           dataset,
                           discover,
                           fetch,
                           parse,
                           finalize = oed_finalize_default,
                           open_session = NULL,
                           validate_file = oed_validate_xlsx,
                           default_max_age = 30) {
  operations <- list(discover = discover, fetch = fetch, parse = parse, finalize = finalize)
  invalid <- names(operations)[!vapply(operations, is.function, logical(1))]
  if (length(invalid) > 0L) {
    oed_abort("oed_invalid_source", paste0("Source operation is not a function: ", invalid[[1L]], "."))
  }
  if (!is.null(open_session) && !is.function(open_session)) {
    oed_abort("oed_invalid_source", "open_session must be NULL or a function.")
  }
  if (!is.function(validate_file)) {
    oed_abort("oed_invalid_source", "validate_file must be a function.")
  }
  structure(list(
    id = id,
    dataset = dataset,
    discover = discover,
    open_session = open_session,
    fetch = fetch,
    parse = parse,
    finalize = finalize,
    validate_file = validate_file,
    default_max_age = default_max_age
  ), class = "oed_source")
}

oed_validate_source <- function(source, request = NULL) {
  if (!inherits(source, "oed_source")) {
    oed_abort("oed_invalid_source", "source must be an oed_source specification.")
  }
  if (!is.null(request) && !identical(source$id, request$source)) {
    oed_abort("oed_invalid_source", "The source specification does not match the request source.")
  }
  invisible(source)
}

oed_request_signature <- function(request) {
  substr(digest::digest(list(
    source = request$source,
    filters = request$filters
  ), algo = "sha256", serialize = TRUE), 1L, 24L)
}
