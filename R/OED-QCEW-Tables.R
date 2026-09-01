# Quarterly Census of Employment and Wages (QCEW) download and parsing.
#
# The loader combines QualityInfo's geography/year services with the QCEW
# report portlet, then preserves suppression markers and period metadata while
# standardizing the returned workbook rows.

#' Acquire and standardize Quarterly Census of Employment and Wages data
#'
#' @param Year,Period Compatibility aliases for `Years` and `Periods`.
#' @param Years Numeric release years, `"all"`, or `NULL` for the latest.
#' @param Periods Annual/quarter selectors.
#' @param Geographies Geography names or QCEW area codes.
#' @param NAICS Optional one-to-six-digit NAICS codes.
#' @param NAICSMatch Exact or prefix matching.
#' @param Ownership,ReportType,IndustryLevel QualityInfo report selectors.
#' @param IndustrySuperSector,IndustrySector,Industry QualityInfo industry codes.
#' @param DownloadDir Persistent cache directory.
#' @param Overwrite Force refresh of existing workbooks; retained as an alias
#'   for `Refresh = "always"`.
#' @param Refresh Cache policy: `"auto"`, `"always"`, or `"never"`.
#' @param MaxAge Maximum cache age in days for `Refresh = "auto"`. `NULL` uses
#'   7 days for current/latest QCEW and 90 days for historical QCEW.
#' @param MaxRequests Maximum actual workbook requests.
#' @param PreviewOnly Return a mutation-free request plan.
#' @param ReportNAICSAvailability Report requested-code availability.
#' @param KeepDownloadMetadata Retain workbook path/download metadata columns.
#' @param Paths Existing QCEW workbook paths.
#' @param Sheets Optional workbook sheets.
#' @param keep_raw_values Retain published raw metric strings beside parsed values.
#' @param Offline Require a matching valid saved request plan and forbid network access.
#' @param allow_partial Permit explicitly warned partial results.
#' @param progress Emit concise progress messages.
#' @param TimeoutSeconds Per-request timeout.
#' @return An `oed_qcew` tibble or request-plan tibble.
#' @export
OED_QCEW_Table <- function(Year = NULL,
                           Period = "Annual",
                           Years = Year,
                           Periods = Period,
                           Geographies = "Oregon",
                           NAICS = NULL,
                           NAICSMatch = c("exact", "prefix"),
                           Ownership = "All Ownerships",
                           ReportType = "All Industries",
                           IndustryLevel = "Total, all industries",
                           IndustrySuperSector = "0000",
                           IndustrySector = "00",
                           Industry = "0000",
                           DownloadDir = NULL,
                           Overwrite = FALSE,
                           Refresh = c("auto", "always", "never"),
                           MaxAge = NULL,
                           MaxRequests = 100,
                           PreviewOnly = FALSE,
                           ReportNAICSAvailability = !is.null(NAICS),
                           KeepDownloadMetadata = FALSE,
                           Paths = NULL,
                           Sheets = NULL,
                           keep_raw_values = FALSE,
                           Offline = FALSE,
                           allow_partial = FALSE,
                           progress = FALSE,
                           TimeoutSeconds = 60) {
  NAICSMatch <- match.arg(NAICSMatch)
  Refresh <- oed_refresh_policy(Refresh, Overwrite)
  DownloadDir <- oed_dataset_download_dir("QCEW", DownloadDir)
  MaxRequests <- oed_validate_download_limit(MaxRequests, "MaxRequests")

  if (!is.null(NAICS)) {
    invalid_naics <- is.na(NAICS) | !grepl("^[0-9]{1,6}$", as.character(NAICS))
    if (any(invalid_naics)) {
      oed_abort(
        "oed_invalid_input",
        paste0("NAICS values must contain one to six digits. Invalid: ", paste(as.character(NAICS)[invalid_naics], collapse = ", ")),
        argument = "NAICS",
        invalid_values = as.character(NAICS)[invalid_naics]
      )
    }
  }

  if (!is.null(Paths)) {
    plan <- oed_local_path_plan(Paths, "OED_QCEW_Table")
    if (isTRUE(PreviewOnly)) return(plan)
    raw_data <- qcew_read_workbooks(Paths, Sheets = Sheets, keep_raw_values = keep_raw_values)
    data <- qcew_filter_naics(raw_data, NAICS = NAICS, NAICSMatch = NAICSMatch)
    final_df <- qcew_finalize(
      data,
      plan = plan,
      KeepDownloadMetadata = KeepDownloadMetadata
    )
    availability_source <- qcew_finalize(
      raw_data,
      plan = plan,
      KeepDownloadMetadata = KeepDownloadMetadata
    )
    availability_plan <- availability_source |>
      dplyr::distinct(dplyr::across(dplyr::all_of(c(
        "geography", "qcew_area", "year", "qcew_period_label"
      ))))
    naics_availability <- qcew_naics_availability(
      data = final_df,
      request_plan = availability_plan,
      NAICS = NAICS,
      NAICSMatch = NAICSMatch
    )
    attr(final_df, "naics_availability") <- naics_availability
    if (isTRUE(ReportNAICSAvailability)) {
      qcew_message_naics_availability(naics_availability)
    }
    return(final_df)
  }

  IndustrySuperSector <- qcew_validate_code(IndustrySuperSector, "IndustrySuperSector", "^[0-9]{4}$", "0000")
  IndustrySector <- qcew_validate_code(IndustrySector, "IndustrySector", "^[0-9]{2}$", "00")
  Industry <- qcew_validate_code(Industry, "Industry", "^[0-9]{4}$", "0000")
  signature <- qcew_request_signature(
    Years, Periods, Geographies, Ownership, ReportType, IndustryLevel,
    IndustrySuperSector, IndustrySector, Industry
  )
  saved_plan <- NULL
  manifest_path <- oed_manifest_path(DownloadDir, "OED_QCEW_Table")
  if ((Refresh != "always" || isTRUE(Offline)) && file.exists(manifest_path)) {
    candidate <- tryCatch(readRDS(manifest_path), error = function(error) NULL)
    if (is.data.frame(candidate) && "request_signature" %in% names(candidate) &&
        nrow(candidate) > 0L && all(candidate$request_signature == signature)) {
      candidate <- oed_apply_cache_policy(
        candidate,
        dataset = "QCEW",
        Refresh = if (isTRUE(Offline)) "never" else Refresh,
        MaxAge = MaxAge,
        current_request = candidate$year >= as.integer(format(Sys.Date(), "%Y")) - 1L
      )
      if (all(candidate$download_status == "cached")) saved_plan <- candidate
    }
  }
  if (isTRUE(Offline) && is.null(saved_plan)) {
    oed_abort(
      "oed_offline_cache_miss",
      "Offline QCEW mode requires a matching saved request plan with valid cached workbooks.",
      path = manifest_path,
      request_signature = signature
    )
  }

  if (is.null(saved_plan)) {
    years <- qcew_resolve_years(Years, Periods = Periods)
    periods <- qcew_resolve_periods(Periods)
    ownership <- qcew_match_lookup(Ownership, qcew_ownership_lookup, "ownership_input", "qcew_ownership", "qcew_ownership_label", "Ownership")
    report_type <- qcew_match_lookup(ReportType, qcew_report_type_lookup, "report_input", "qcew_report_type", "qcew_report_type_label", "ReportType")
    industry_level <- qcew_match_lookup(IndustryLevel, qcew_industry_level_lookup, "level_input", "qcew_industry_level", arg_name = "IndustryLevel")

    if (industry_level$value == "0") {
      IndustrySuperSector <- "0000"
      IndustrySector <- "00"
      Industry <- "0000"
    }

    geo_selected <- qcew_select_geographies(Geographies)
    request_plan <- qcew_build_request_plan(geo_selected, years, periods)
    request_plan$geo_type <- geo_selected$geo_type[request_plan$geo_id]
    request_plan$area_type <- geo_selected$area_type[request_plan$geo_id]
    request_plan$geo_code <- geo_selected$geo_code[request_plan$geo_id]
    request_plan$qcew_ownership <- ownership$value
    request_plan$qcew_ownership_label <- ownership$label
    request_plan$qcew_report_type <- report_type$value
    request_plan$qcew_report_type_label <- report_type$label
    request_plan$qcew_industry_level <- industry_level$value
    request_plan$request_signature <- signature
    request_plan$destination_path <- vapply(
      seq_len(nrow(request_plan)),
      function(i) {
        qcew_destination_path(
          geography_row = request_plan[i, ],
          year = request_plan$year[i],
          period = list(
            value = request_plan$qcew_period_code[i],
            label = request_plan$qcew_period_label[i]
          ),
          ownership = ownership,
          report_type = report_type,
          industry_level = industry_level,
          industry_supersector = IndustrySuperSector,
          industry_sector = IndustrySector,
          industry = Industry,
          DownloadDir = DownloadDir
        )
      },
      character(1)
    )
    request_plan <- oed_apply_cache_policy(
      request_plan,
      dataset = "QCEW",
      Refresh = Refresh,
      MaxAge = MaxAge,
      current_request = request_plan$year >= as.integer(format(Sys.Date(), "%Y")) - 1L
    )
  } else {
    request_plan <- saved_plan
    ownership <- list(
      value = request_plan$qcew_ownership[[1L]],
      label = request_plan$qcew_ownership_label[[1L]]
    )
    report_type <- list(
      value = request_plan$qcew_report_type[[1L]],
      label = request_plan$qcew_report_type_label[[1L]]
    )
    industry_level <- list(value = request_plan$qcew_industry_level[[1L]])
  }

  if (!is.null(NAICS) && ownership$value == "00") {
    if (isTRUE(progress)) message(
      "Note: Ownership = \"All Ownerships\" can return multiple ownership rows for a requested NAICS. ",
      "Use Ownership = \"Private\" for private-industry NAICS series."
    )
  }

  request_plan <- oed_prepare_plan(request_plan, "OED_QCEW_Table")
  if (isTRUE(PreviewOnly)) {
    return(request_plan |>
      mutate(
        naics_filter = if (is.null(NAICS)) NA_character_ else paste(NAICS, collapse = ", "),
        naics_match = NAICSMatch
      ))
  }
  if (!isTRUE(Offline)) oed_write_manifest(request_plan, DownloadDir, "OED_QCEW_Table")

  network_count <- sum(oed_network_required(request_plan$download_status))
  if (is.finite(MaxRequests) && network_count > MaxRequests) {
    stop(
      "This call would make ", network_count, " QualityInfo Excel requests. ",
      "Narrow Years, Periods, Geographies, or set PreviewOnly = TRUE to inspect the request plan. ",
      "If the plan is intentional, raise MaxRequests.",
      call. = FALSE
    )
  }

  cookie_file <- tempfile(fileext = ".txt")
  on.exit(unlink(cookie_file, force = TRUE), add = TRUE)
  portlet_id <- qcew_portlet_fallback()$id
  if (network_count > 0L) {
    landing_response <- request("https://www.qualityinfo.org/ewind") |>
      req_user_agent(oed_user_agent()) |>
      req_options(cookiejar = cookie_file, cookiefile = cookie_file) |>
      oed_request_perform(timeout_seconds = TimeoutSeconds)
    portlet_id <- qcew_discover_portlet_id(landing_response)
  }

  execution <- oed_run_download_plan(
    request_plan,
    command = "OED_QCEW_Table",
    offline = Offline,
    allow_partial = allow_partial,
    progress = progress,
    download_one = function(i) {
      plan_row <- request_plan[i, ]
      qcew_download_one(
        geography_row = plan_row,
        year = plan_row$year,
        period = list(value = plan_row$qcew_period_code, label = plan_row$qcew_period_label),
        ownership = ownership,
        report_type = report_type,
        industry_level = industry_level,
        industry_supersector = IndustrySuperSector,
        industry_sector = IndustrySector,
        industry = Industry,
        cookie_file = cookie_file,
        destination_path = plan_row$destination_path,
        PortletId = portlet_id,
        Overwrite = isTRUE(Overwrite) || plan_row$download_status == "stale",
        TimeoutSeconds = TimeoutSeconds
      )
    }
  )
  request_plan <- execution$plan
  request_plan$path <- execution$paths
  if (!isTRUE(Offline)) oed_write_manifest(request_plan, DownloadDir, "OED_QCEW_Table")

  all_data <- list()
  parse_failures <- oed_empty_failures()

  for (i in seq_len(nrow(request_plan))) {
    if (request_plan$download_status[i] == "failed") next
    plan_row <- request_plan[i, ]
    if (isTRUE(progress)) message("Parsing: ", plan_row$geography, " | ", plan_row$year, " ", plan_row$qcew_period_label)
    result <- tryCatch(
      qcew_read_workbooks(plan_row$path, Sheets = Sheets, keep_raw_values = keep_raw_values) |>
        qcew_filter_naics(NAICS = NAICS, NAICSMatch = NAICSMatch) |>
        mutate(
          geo_type = plan_row$geo_type,
          area_type = plan_row$area_type,
          geo_code = plan_row$geo_code,
          qcew_area = plan_row$qcew_area,
          qcew_ownership = plan_row$qcew_ownership,
          qcew_ownership_label = plan_row$qcew_ownership_label,
          qcew_report_type = plan_row$qcew_report_type,
          qcew_report_type_label = plan_row$qcew_report_type_label,
          qcew_period_code = plan_row$qcew_period_code,
          qcew_period_label = plan_row$qcew_period_label,
          .after = "geography"
        ),
      error = function(e) {
        parse_failures <<- bind_rows(
          parse_failures,
          tibble::tibble(
            request_id = plan_row$request_id,
            source = "OED_QCEW_Table",
            stage = "parse",
            url = plan_row$download_url,
            path = plan_row$path,
            message = conditionMessage(e),
            condition_class = class(e)[[1L]]
          )
        )
        NULL
      }
    )

    if (!is.null(result) && nrow(result) > 0) {
      all_data[[length(all_data) + 1]] <- result
    } else if (!is.null(result) && nrow(result) == 0) {
      parse_failures <- bind_rows(
        parse_failures,
        tibble::tibble(
          request_id = plan_row$request_id,
          source = "OED_QCEW_Table",
          stage = "parse",
          url = plan_row$download_url,
          path = plan_row$path,
          message = if (is.null(NAICS)) "No rows parsed" else "No rows matched NAICS filter",
          condition_class = "oed_no_data"
        )
      )
    }
  }

  failures <- dplyr::bind_rows(execution$failures, parse_failures)
  if (nrow(parse_failures) > 0L && !isTRUE(allow_partial)) {
    oed_abort(
      "oed_request_failed",
      paste0("QCEW parsing failed for ", nrow(parse_failures), " request(s): ", parse_failures$message[[1L]]),
      failures = failures
    )
  }
  if (nrow(parse_failures) > 0L && isTRUE(allow_partial)) {
    oed_warn(
      "oed_partial_result",
      paste0("OED_QCEW_Table returned an allowed partial result; inspect OED_Failures(result)."),
      failures = failures
    )
  }

  final_df <- bind_rows(all_data)

  if (nrow(final_df) == 0) {
    oed_abort(
      "oed_no_data",
      if (nrow(failures) > 0L) paste0("No QCEW rows were returned: ", failures$message[[1L]]) else "No QCEW rows were returned.",
      failures = failures
    )
  }

  final_df <- qcew_finalize(
    final_df,
    plan = request_plan,
    failures = failures,
    KeepDownloadMetadata = KeepDownloadMetadata
  )

  naics_availability <- qcew_naics_availability(
    data = final_df,
    request_plan = request_plan,
    NAICS = NAICS,
    NAICSMatch = NAICSMatch
  )
  attr(final_df, "naics_availability") <- naics_availability

  if (isTRUE(ReportNAICSAvailability)) {
    qcew_message_naics_availability(naics_availability)
  }

  final_df
}
