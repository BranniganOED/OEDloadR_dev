#' OEDloadR: trustworthy access to Oregon QualityInfo data
#'
#' OEDloadR discovers, plans, downloads, caches, validates, and standardizes
#' public Oregon Employment Department QualityInfo workbooks. Acquisition and
#' parsing stay separate from visualization so the returned data can be used in
#' any analysis or reporting system.
#'
#' @keywords internal
#' @importFrom dplyr across arrange bind_rows filter if_else mutate
#' @importFrom httr2 req_headers req_options req_perform req_url_query req_user_agent request
#' @importFrom readxl excel_sheets read_excel
#' @importFrom rlang .data .env
#' @importFrom stringr str_detect str_replace_all str_trim
"_PACKAGE"

