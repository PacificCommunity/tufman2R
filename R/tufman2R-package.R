#' tufman2R: A client for the Tufman2 reporting API
#'
#' `tufman2R` authenticates with, lists, and downloads report data from
#' the Tufman2 API used by SPC's Oceanic Fisheries Programme.
#'
#' @section Getting started:
#' See `vignette("getting-started", package = "tufman2R")` for
#' authentication setup and a first end-to-end pull, and
#' `vignette("report-bundles", package = "tufman2R")` for the
#' YAML-based bundle workflow used to fetch everything a recurring
#' report needs in one call.
#'
#' @section Typical workflow:
#' \enumerate{
#'   \item [tuf_setup_help()] — one-time credential setup
#'   \item [tuf_list_reports()] — see what's available
#'   \item [tuf_get_report_attributes()] — fetch filter metadata for the
#'     reports you actually want
#'   \item [tuf_get_report_data()] (or [tuf_read_bundle()] +
#'     [tuf_get_report_bundle()] for a recurring set of reports) — pull
#'     the data
#' }
#'
#' @keywords internal
"_PACKAGE"
