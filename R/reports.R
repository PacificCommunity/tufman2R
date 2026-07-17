#' Build the standard set of Tufman2 API headers
#' @keywords internal
tuf_headers <- function(token, country_code, user_name) {
  list(
    "accept"        = "application/json, text/plain, */*",
    "authorization" = paste("Bearer", token),
    "content-type"  = "application/json",
    "tufinstance"   = country_code,
    "tufmodule"     = "Reports",
    "tufuser"       = user_name
  )
}

#' List reports available to the current user in Tufman2
#'
#' @param country_code Two-letter country/instance code. Defaults to
#'   the `TUF_COUNTRY` environment variable.
#' @param report_ids Optional vector of `UserReportId` values to filter to.
#'   Defaults to `NULL`, which returns all reports the user can access.
#'
#' @return A data frame of available reports (no SQL/attribute metadata —
#'   see [tuf_get_report_attributes()] for that).
#' @export
#' @examples
#' \dontrun{
#' reports <- tuf_list_reports()
#' head(reports)
#'
#' # Only reports 101, 102, 105
#' tuf_list_reports(report_ids = c(101, 102, 105))
#' }
tuf_list_reports <- function(country_code = Sys.getenv("TUF_COUNTRY"),
                              report_ids = NULL) {
  country_code <- toupper(country_code)
  creds <- tuf_creds()
  token <- tuf_token(country_code)

  resp <- httr2::request("https://www.spc.int/ofp/tufman2api/api/ReportDefinition/AllSimple") |>
    httr2::req_headers(!!!tuf_headers(token, country_code, creds$user)) |>
    httr2::req_perform()

  all_reports <- httr2::resp_body_json(resp, simplifyVector = TRUE) |>
    dplyr::select(Guid, 1:9, OptionLabels, LastModifiedDateTime)

  if (!is.null(report_ids)) {
    all_reports <- dplyr::filter(all_reports, UserReportId %in% report_ids)
  }

  all_reports |>
    janitor::clean_names() |>
    dplyr::mutate(option_labels = sapply(option_labels, paste, collapse = ", ")) |>
    as.data.frame()
}

#' Fetch attribute/SQL metadata for a set of reports
#'
#' A separate step from [tuf_list_reports()] because it's slow — one API
#' call per report — so you only pay that cost for the reports you
#' actually want, rather than every report the user can see.
#'
#' @param user_report_ids A vector of `UserReportId` values (as seen in
#'   the `user_report_id` column from [tuf_list_reports()]). GUIDs are
#'   resolved internally — you never need to look them up yourself.
#' @param country_code Two-letter country/instance code. Defaults to
#'   the `TUF_COUNTRY` environment variable.
#'
#' @return A data frame — the matching rows from [tuf_list_reports()],
#'   with `report_attrs`, `sql_query`, and `report_group_by` columns added.
#' @export
#' @examples
#' \dontrun{
#' # GUIDs are resolved internally - you only ever need the IDs
#' with_attrs <- tuf_get_report_attributes(c(101, 102, 105))
#' with_attrs$report_attrs
#' }
tuf_get_report_attributes <- function(user_report_ids, country_code = Sys.getenv("TUF_COUNTRY")) {
  country_code <- toupper(country_code)
  creds <- tuf_creds()
  token <- tuf_token(country_code)

  reports <- tuf_list_reports(country_code = country_code, report_ids = user_report_ids)

  if (nrow(reports) == 0) {
    cli::cli_abort("No reports found matching the given {.field user_report_id} value(s).")
  }

  missing_ids <- setdiff(user_report_ids, reports$user_report_id)
  if (length(missing_ids) > 0) {
    cli::cli_warn("Couldn't find a report for {.field user_report_id}: {.val {missing_ids}}")
  }

  pb_id <- cli::cli_progress_bar("Fetching report attributes", total = nrow(reports))
  attrs <- purrr::map_dfr(reports$guid, function(g) {
    on.exit(cli::cli_progress_update(id = pb_id), add = TRUE)
    tuf_report_attributes(g, token, country_code, creds$user)
  })

  reports |>
    dplyr::left_join(attrs, by = "guid") |>
    dplyr::select(1:2, report_attrs, dplyr::everything()) |>
    as.data.frame()
}

#' Fetch attribute/SQL metadata for a single report
#'
#' @param guid Report GUID (from [tuf_list_reports()]).
#' @param token Bearer token, from [tuf_token()].
#' @param country_code Two-letter country/instance code.
#' @param user_name Tufman2 username (email).
#' @return A one-row data frame.
#' @keywords internal
tuf_report_attributes <- function(guid, token, country_code, user_name) {
  resp <- httr2::request("https://www.spc.int/ofp/tufman2api/api/ReportDefinition/ByGuid") |>
    httr2::req_url_query(guid = guid) |>
    httr2::req_headers(!!!tuf_headers(token, country_code, user_name)) |>
    # Cap outgoing requests to this endpoint at 5/sec, shared across every
    # call in the loop (the "realm" is what makes them share one bucket —
    # without it each guid's distinct URL would get its own limiter and
    # this would do nothing).
    httr2::req_throttle(rate = 5 / 1, realm = "tufman2_report_by_guid") |>
    # Safety net for any 429/5xx that still slips through: wait and retry
    # with exponential backoff instead of failing the whole loop.
    httr2::req_retry(
      max_tries = 6,
      is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
      backoff = \(i) 2^i
    ) |>
    httr2::req_perform()

  report <- httr2::resp_body_json(resp, simplifyVector = TRUE, flatten = TRUE)

  attrs_all <- report$Options[[1]] |>
    as.data.frame() |>
    dplyr::filter(StatusId > 0) |>
    dplyr::pull(Name) |>
    paste0(collapse = ", ")

  group_by_df <- as.data.frame(report$Options$GroupBys)

  data.frame(
    guid = guid,
    report_attrs = attrs_all,
    sql_query = report$Sql[[1]],
    report_group_by = if (nrow(group_by_df) > 0) group_by_df$Key[1] else NA
  )
}
