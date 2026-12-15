# Shared HTTP transports.

oed_request_perform <- function(req,
                                path = NULL,
                                max_tries = 3L,
                                timeout_seconds = 60) {
  req <- req |>
    httr2::req_timeout(seconds = timeout_seconds) |>
    httr2::req_retry(
      max_tries = max_tries,
      retry_on_failure = TRUE,
      backoff = function(tries) min(2^(tries - 1), 8)
    )
  if (is.null(path)) httr2::req_perform(req) else httr2::req_perform(req, path = path)
}

oed_html_decode <- function(x) {
  x |>
    stringr::str_replace_all("&amp;", "&") |>
    stringr::str_replace_all("&nbsp;", " ") |>
    stringr::str_replace_all("&#39;", "'") |>
    stringr::str_replace_all("&quot;", "\"") |>
    stringr::str_replace_all("\\s+", " ") |>
    stringr::str_squish()
}

oed_discover_portlet_id <- function(response = NULL,
                                    pattern,
                                    fallback_id,
                                    fallback_registry_version) {
  html <- tryCatch(
    if (is.null(response)) "" else httr2::resp_body_string(response),
    error = function(error) ""
  )
  matches <- stringr::str_extract_all(html, pattern)[[1L]]
  matches <- unique(matches[!is.na(matches) & nzchar(matches)])
  value <- if (length(matches) == 1L) matches[[1L]] else fallback_id
  attr(value, "discovery") <- if (length(matches) == 1L) "live-page" else "versioned-fallback"
  attr(value, "fallback_registry_version") <- fallback_registry_version
  value
}

oed_qualityinfo_hidden_input_value <- function(html, id) {
  patterns <- c(
    paste0(
      "<input\\b[^>]*\\bid=[\\\"']", id,
      "[\\\"'][^>]*\\bvalue=[\\\"']([^\\\"']+)[\\\"']"
    ),
    paste0(
      "<input\\b[^>]*\\bvalue=[\\\"']([^\\\"']+)[\\\"'][^>]*\\bid=[\\\"']",
      id, "[\\\"']"
    )
  )

  for (pattern in patterns) {
    match <- stringr::str_match(
      html,
      stringr::regex(pattern, ignore_case = TRUE, dotall = TRUE)
    )
    if (nrow(match) > 0L && !is.na(match[1L, 2L])) {
      return(oed_html_decode(match[1L, 2L]))
    }
  }

  oed_abort(
    "oed_page_drift",
    paste0(
      "QualityInfo did not expose the expected ", id,
      " input. The page layout or report endpoint may have changed."
    ),
    input_id = id
  )
}

oed_qualityinfo_service_json <- function(url, timeout_seconds = 60) {
  response <- tryCatch(
    httr2::request(url) |>
      httr2::req_user_agent(oed_user_agent()) |>
      oed_request_perform(timeout_seconds = timeout_seconds),
    error = function(error) {
      oed_abort(
        "oed_service_request_failed",
        paste0("Could not load the QualityInfo service: ", conditionMessage(error)),
        url = url
      )
    }
  )

  tryCatch(
    jsonlite::fromJSON(
      httr2::resp_body_string(response),
      simplifyVector = TRUE
    ),
    error = function(error) {
      oed_abort(
        "oed_service_schema_drift",
        paste0("QualityInfo returned unreadable service JSON: ", conditionMessage(error)),
        url = url
      )
    }
  )
}

oed_absolute_url <- function(href, base_url) {
  href <- oed_html_decode(as.character(href))
  if (length(href) != 1L || is.na(href) || !nzchar(href)) return(NA_character_)

  if (stringr::str_detect(href, "^https?://")) {
    url <- href
  } else if (stringr::str_starts(href, "//")) {
    url <- paste0("https:", href)
  } else {
    origin <- stringr::str_match(base_url, "^(https?://[^/]+)")[, 2]
    if (stringr::str_starts(href, "/")) {
      url <- paste0(origin, href)
    } else {
      url <- paste0(stringr::str_replace(base_url, "/[^/]*$", "/"), href)
    }
  }

  unname(gsub(" ", "%20", url, fixed = TRUE))
}

oed_fetch_static <- function(row, session = NULL, request) {
  parameters <- row$parameters[[1L]]
  referer <- parameters$referer
  req <- httr2::request(row$download_url[[1L]]) |>
    httr2::req_headers(
      Referer = referer,
      Accept = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet,*/*"
    ) |>
    httr2::req_user_agent(oed_user_agent())
  oed_atomic_replace(
    row$destination_path[[1L]],
    writer = function(path) oed_request_perform(req, path = path, timeout_seconds = request$timeout),
    validator = oed_validate_xlsx
  )
  row$destination_path[[1L]]
}

oed_open_page_session <- function(page_url, timeout) {
  cookie_file <- tempfile(fileext = ".cookies")
  req <- httr2::request(page_url) |>
    httr2::req_user_agent(oed_user_agent()) |>
    httr2::req_options(cookiejar = cookie_file, cookiefile = cookie_file)
  response <- oed_request_perform(req, timeout_seconds = timeout)
  structure(list(page_url = page_url, cookie_file = cookie_file, response = response), class = "oed_session")
}

oed_close_session <- function(session) {
  if (!is.null(session) && !is.null(session$cookie_file)) unlink(session$cookie_file, force = TRUE)
  invisible(NULL)
}

oed_fetch_session <- function(row, session, request) {
  if (is.null(session) || is.null(session$cookie_file)) {
    oed_abort("oed_invalid_session", "A page session is required for this download.")
  }
  req <- httr2::request(row$download_url[[1L]]) |>
    httr2::req_headers(
      Referer = session$page_url,
      Accept = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet,*/*"
    ) |>
    httr2::req_user_agent(oed_user_agent()) |>
    httr2::req_options(cookiejar = session$cookie_file, cookiefile = session$cookie_file)
  oed_atomic_replace(
    row$destination_path[[1L]],
    writer = function(path) oed_request_perform(req, path = path, timeout_seconds = request$timeout),
    validator = oed_validate_xlsx
  )
  row$destination_path[[1L]]
}
