#' Download the raw result set for a single report
#'
#' @param guid Report GUID.
#' @param run_params Named list of parameters to send as `runParams`.
#' @param token Bearer token, from [tuf_token()].
#' @param country_code Two-letter country/instance code.
#' @param user_name Tufman2 username (email).
#' @param lang Language code for the report output.
#' @return A data frame, or `NULL` if the request failed or returned no data.
#' @keywords internal
tuf_download_report <- function(guid, run_params, token, country_code, user_name,
                                lang = "en") {
  run_params_json <- if (length(run_params) == 0) {
    "{}"
  } else {
    jsonlite::toJSON(run_params, auto_unbox = TRUE)
  }
  
  resp <- httr2::request("https://www.spc.int/ofp/tufman2api/api/ReportDefinition/DownloadResults") |>
    httr2::req_url_query(guid = guid, lang = lang, runParams = run_params_json) |>
    httr2::req_headers(!!!tuf_headers(token, country_code, user_name)) |>
    httr2::req_throttle(rate = 5 / 1, realm = "tufman2_report_run") |>
    httr2::req_retry(
      max_tries = 6,
      is_transient = \(resp) httr2::resp_status(resp) %in% c(429, 502, 503, 504),
      backoff = \(i) 2^i
    ) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  
  if (httr2::resp_is_error(resp)) {
    cli::cli_warn("Request failed for report guid {.val {guid}}: HTTP {httr2::resp_status(resp)}.")
    return(NULL)
  }
  
  # A 200 with a genuinely empty body means "no data for these params" -
  # not an error, but resp_body_string() itself throws on an empty body,
  # so this has to be checked before ever calling it.
  if (!httr2::resp_has_body(resp)) {
    return(NULL)
  }
  
  body_raw <- httr2::resp_body_string(resp)
  
  if (identical(trimws(body_raw), "")) {
    return(NULL)
  }
  
  if (grepl("^[{\\[]", trimws(body_raw))) {
    parsed <- jsonlite::fromJSON(body_raw, flatten = TRUE)
    as.data.frame(parsed$Rows)
  } else {
    utils::read.csv(text = body_raw, stringsAsFactors = FALSE)
  }
}

#' Download data for one or more reports
#'
#' Generic on purpose: every report is fetched using only the attributes
#' relevant to it. Any report-specific quirks are a caller-side
#' concern — build a different `attrs` list for that report rather than
#' special-casing it here.
#'
#' @param reports Data frame from [tuf_get_report_attributes()] — must
#'   contain `guid`, `report_attrs`, `report_group_by`, `user_report_id`,
#'   and `title` columns.
#' @param attrs A named list of attribute values to filter by (e.g.
#'   `list(flag_code = "FJ", year = 2023)`). If a report's declared
#'   `report_attrs` is non-empty, only the matching names are sent. If
#'   `report_attrs` is blank, `attrs` is sent as-is — an empty
#'   declaration isn't reliable evidence a report takes no parameters
#'   at all, so nothing supplied is silently dropped.
#' @param country_code Two-letter country/instance code. Defaults to the
#'   `TUF_COUNTRY` environment variable.
#' @param lang Language code for the report output. Default `"en"`.
#' @param save_folder If not `NULL`, each report's data is written as a
#'   CSV into this folder.
#' @param record_current_date If `TRUE`, includes today's date in the
#'   saved filename. Default `FALSE`.
#' @param overwrite If `FALSE` (default) and a matching file already
#'   exists in `save_folder`, that file is read from disk instead of
#'   being re-downloaded.
#'
#' @return A named list of data frames, one per `user_report_id`.
#'   Reports with no data available (or a failed request) are `NULL`,
#'   with a warning.
#' @export
#' @examples
#' \dontrun{
#' selected <- tuf_get_report_attributes(c(101, 102))
#' attrs <- list(flag_code = "FJ", year = 2024, quarter = 4)
#'
#' data <- tuf_get_report_data(selected, attrs, save_folder = "data/")
#' data[["101"]]
#' }
tuf_get_report_data <- function(reports,
                                attrs,
                                country_code = Sys.getenv("TUF_COUNTRY"),
                                lang = "en",
                                save_folder = NULL,
                                record_current_date = FALSE,
                                overwrite = FALSE) {
  required_cols <- c("guid", "report_attrs", "report_group_by", "user_report_id", "title")
  missing_cols <- setdiff(required_cols, names(reports))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "`reports` is missing required column(s): {.field {missing_cols}}.",
      "i" = "Did this come from {.fn tuf_get_report_attributes}?"
    ))
  }
  
  country_code <- toupper(country_code)
  creds <- tuf_creds()
  token <- tuf_token(country_code)
  
  if (!is.null(save_folder) && !dir.exists(save_folder)) {
    dir.create(save_folder, recursive = TRUE)
  }
  
  pb_id <- cli::cli_progress_bar("Downloading report data", total = nrow(reports))
  
  results <- purrr::map(seq_len(nrow(reports)), function(i) {
    on.exit(cli::cli_progress_update(id = pb_id), add = TRUE)
    
    report <- reports[i, ]
    file_path <- NULL
    
    if (!is.null(save_folder)) {
      suffix <- if (record_current_date) paste0("_", Sys.Date()) else ""
      file_path <- file.path(
        save_folder,
        paste0(tolower(country_code), "_", report$user_report_id, suffix, ".csv")
      )
      
      if (file.exists(file_path) && !overwrite) {
        cli::cli_alert_info("{.val {report$title}} already exists at {.file {file_path}} — reading from disk.")
        return(utils::read.csv(file_path, stringsAsFactors = FALSE))
      }
    }
    
    report_attr_names <- report$report_attrs |>
      strsplit(",") |>
      unlist() |>
      trimws()
    report_attr_names <- report_attr_names[nzchar(report_attr_names)]
    
    run_params <- if (length(report_attr_names) > 0) {
      attrs[names(attrs) %in% report_attr_names]
    } else {
      attrs
    }
    
    if (length(report_attr_names) > 0 && length(run_params) == 0) {
      cli::cli_alert_warning(c(
        "{.val {report$title}} accepts attribute(s) {.val {report_attr_names}}, ",
        "but none were supplied — the request may fail or return unexpected results."
      ))
    }
    
    group_by <- report$report_group_by
    if (!is.null(group_by) && !is.na(group_by) && nzchar(group_by)) {
      run_params$group_by <- group_by
    }
    
    df <- tuf_download_report(
      guid = report$guid,
      run_params = run_params,
      token = token,
      country_code = country_code,
      user_name = creds$user,
      lang = lang
    )
    
    if (is.null(df) || nrow(df) == 0) {
      cli::cli_warn(c(
        "No data returned for {.val {report$title}}.",
        "i" = "Attributes sent: {.val {as.character(jsonlite::toJSON(run_params, auto_unbox = TRUE))}}"
      ))
      return(NULL)
    }
    
    df <- df |>
      dplyr::mutate(
        guid = report$guid,
        report_id = report$user_report_id,
        attrs_query = as.character(jsonlite::toJSON(run_params, auto_unbox = TRUE))
      ) |>
      dplyr::select(guid, report_id, attrs_query, dplyr::everything())
    
    if (!is.null(file_path)) {
      utils::write.csv(df, file = file_path, row.names = FALSE)
      cli::cli_alert_success("Saved {.val {report$title}} to {.file {file_path}}.")
    }
    
    df
  })
  
  names(results) <- reports$user_report_id
  results
}