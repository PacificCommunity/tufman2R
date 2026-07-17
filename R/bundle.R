#' Read a report bundle definition from a YAML file
#'
#' A bundle describes exactly which reports to pull and which attribute
#' values to use for each one. This is config, not code — it's meant to
#' live in your reporting project (e.g. one YAML file per report you
#' produce), not inside this package. See `example_bundle.yaml` in the
#' package download for the expected shape.
#'
#' The file can contain `{{report_year}}` and `{{country_code}}`
#' placeholders (double curly braces, to avoid clashing with YAML's own
#' use of single braces), which get substituted before parsing. Because
#' `country_code` defaults to *your own* `TUF_COUNTRY` environment
#' variable, a bundle file that uses `{{country_code}}` stays correct
#' no matter who runs it — the file itself never hardcodes a country.
#'
#' @param path Path to a YAML file.
#' @param report_year Value to substitute for `{{report_year}}`.
#'   Defaults to the current year.
#' @param country_code Value to substitute for `{{country_code}}`.
#'   Defaults to the `TUF_COUNTRY` environment variable.
#' @return A list with optional `country_code` / `save_folder`, and a
#'   required `reports` entry: a list of `user_report_id` / `attrs` pairs.
#' @export
#' @examples
#' \dontrun{
#' bundle <- tuf_read_bundle(
#'   "scidata_bundle.yaml",
#'   report_year = 2025,
#'   country_code = "FJ"
#' )
#' }
tuf_read_bundle <- function(path,
                             report_year = format(Sys.Date(), "%Y"),
                             country_code = Sys.getenv("TUF_COUNTRY")) {
  vars <- list(report_year = report_year, country_code = toupper(country_code))

  raw <- paste(readLines(path, warn = FALSE), collapse = "\n")
  rendered <- glue::glue(raw, .envir = list2env(vars), .open = "{{", .close = "}}")
  bundle <- yaml::yaml.load(as.character(rendered))

  if (is.null(bundle$reports) || length(bundle$reports) == 0) {
    cli::cli_abort("Bundle file {.file {path}} has no {.field reports} entries.")
  }

  missing_ids <- purrr::map_lgl(bundle$reports, ~ is.null(.x$user_report_id))
  if (any(missing_ids)) {
    cli::cli_abort("Every entry under {.field reports} in {.file {path}} needs a {.field user_report_id}.")
  }

  bundle
}

#' Warn if a bundle's attrs don't match a report's known attribute names
#'
#' Catches config typos early (e.g. `flag_cde` instead of `flag_code`)
#' rather than letting them silently vanish inside [tuf_get_report_data()].
#'
#' @param report_row One row from [tuf_get_report_attributes()].
#' @param attrs The attrs list provided for that report in the bundle.
#' @keywords internal
tuf_check_bundle_attrs <- function(report_row, attrs) {
  if (is.null(attrs) || length(attrs) == 0) {
    return(invisible(NULL))
  }

  valid_names <- report_row$report_attrs |> strsplit(",") |> unlist() |> trimws()
  valid_names <- valid_names[nzchar(valid_names)]

  # An empty declared-attrs field isn't reliable evidence a report
  # takes no parameters at all - so there's nothing to validate against.
  if (length(valid_names) == 0) {
    return(invisible(NULL))
  }

  unknown <- setdiff(names(attrs), valid_names)

  if (length(unknown) > 0) {
    cli::cli_warn(c(
      "Report {.val {report_row$title}} doesn't recognise attribute(s): {.val {unknown}}.",
      "i" = "Known attributes for this report: {.val {valid_names}}."
    ))
  }

  invisible(NULL)
}

#' Download all data for a predefined report bundle
#'
#' Generic runner for a bundle produced by [tuf_read_bundle()] (or a
#' plain list with the same shape, built by hand). Each report gets
#' exactly the attrs specified for it in the bundle — nothing shared
#' across reports, nothing inferred, nothing special-cased by guid.
#' Any report-specific behaviour lives in what you put in the bundle,
#' not in this function.
#'
#' @param bundle A list with `reports` (a list of `user_report_id` /
#'   `attrs` pairs), and optionally `country_code` and `save_folder`.
#' @param country_code Overrides `bundle$country_code` if supplied.
#'   Falls back to `bundle$country_code` (which, if the bundle came
#'   from [tuf_read_bundle()], already reflects the reader's own
#'   `TUF_COUNTRY`), then the `TUF_COUNTRY` environment variable
#'   directly.
#' @param save_folder Overrides `bundle$save_folder` if supplied.
#' @param ... Passed on to [tuf_get_report_data()] (e.g. `overwrite`,
#'   `record_current_date`, `lang`).
#'
#' @return A named list of data frames, one per `user_report_id`.
#' @export
#' @examples
#' \dontrun{
#' bundle <- tuf_read_bundle("scidata_bundle.yaml", report_year = 2025)
#' all_data <- tuf_get_report_bundle(bundle)
#' all_data <- tuf_get_report_bundle(bundle, overwrite = TRUE)  # force refresh
#' }
tuf_get_report_bundle <- function(bundle,
                                   country_code = NULL,
                                   save_folder = NULL,
                                   ...) {
  country_code <- country_code %||% bundle$country_code %||% Sys.getenv("TUF_COUNTRY")
  save_folder  <- save_folder  %||% bundle$save_folder

  ids <- purrr::map_chr(bundle$reports, ~ as.character(.x$user_report_id))
  reports_meta <- tuf_get_report_attributes(ids, country_code = country_code)

  results <- purrr::map(bundle$reports, function(spec) {
    id <- as.character(spec$user_report_id)
    report_row <- reports_meta[as.character(reports_meta$user_report_id) == id, ]

    if (nrow(report_row) == 0) {
      cli::cli_warn("Skipping {.field user_report_id} {.val {id}}: not found or inaccessible.")
      return(NULL)
    }

    tuf_check_bundle_attrs(report_row, spec$attrs)

    tuf_get_report_data(
      reports = report_row,
      attrs = spec$attrs %||% list(),
      country_code = country_code,
      save_folder = save_folder,
      ...
    )[[id]]
  })

  names(results) <- ids
  results
}
