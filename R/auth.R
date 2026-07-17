#' Read Tufman2 credentials from environment variables
#'
#' Credentials are expected in the user's `.Renviron` file
#' (see [tuf_setup_help()]), never hardcoded or committed to a repo.
#'
#' @return A list with `user`, `password`, `country`.
#' @keywords internal
tuf_creds <- function() {
  user <- Sys.getenv("TUF_USER")
  password <- Sys.getenv("TUF_PASSWORD")
  country <- Sys.getenv("TUF_COUNTRY")

  if (identical(user, "") || identical(password, "")) {
    cli::cli_abort(c(
      "Tufman2 credentials not found.",
      "i" = "Set {.envvar TUF_USER} and {.envvar TUF_PASSWORD} in your {.file .Renviron} file.",
      "i" = "Run {.code usethis::edit_r_environ()} to open it, add the lines, save, then restart R."
    ))
  }

  list(user = user, password = password, country = country)
}

#' Print setup instructions for first-time users
#'
#' @export
#' @examples
#' tuf_setup_help()
tuf_setup_help <- function() {
  cli::cli_h1("Tufman2 setup")
  cli::cli_ul(c(
    "Run {.code usethis::edit_r_environ()}",
    "Add these three lines (no quotes needed):",
    "  TUF_USER=your.email@spc.int",
    "  TUF_PASSWORD=your_password",
    "  TUF_COUNTRY=your_default_country_code",
    "Save the file and restart R (Session > Restart R)",
    "Then run {.code tufman2R::tuf_authenticate()} to confirm it works"
  ))
  invisible(NULL)
}

#' Path to the cached token file
#' @keywords internal
tuf_cache_path <- function() {
  dir <- rappdirs::user_cache_dir("tufman2R")
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  file.path(dir, "token.rds")
}

#' Authenticate against Tufman2 and cache the resulting token
#'
#' Most users won't need to call this directly — [tuf_token()] calls it
#' automatically whenever there's no valid cached token.
#'
#' @param country_code Two-letter country/instance code. Defaults to
#'   the `TUF_COUNTRY` environment variable.
#' @return Invisibly, the token data (also cached to disk).
#' @export
#' @examples
#' \dontrun{
#' # Requires TUF_USER/TUF_PASSWORD/TUF_COUNTRY to already be set,
#' # e.g. via usethis::edit_r_environ() - see tuf_setup_help().
#' tuf_authenticate()
#' tuf_authenticate(country_code = "FJ")
#' }
tuf_authenticate <- function(country_code = Sys.getenv("TUF_COUNTRY")) {
  if (identical(country_code, "")) {
    cli::cli_abort("No country code supplied and {.envvar TUF_COUNTRY} is not set.")
  }

  creds <- tuf_creds()
  country_code <- toupper(country_code)

  resp <- httr2::request("https://www.spc.int/ofp/tufman2api/api/ApiAccess/GetToken") |>
    httr2::req_headers(
      "Content-Type" = "application/json",
      "TufInstance"  = country_code,
      "TufUser"      = creds$user
    ) |>
    httr2::req_body_json(list(userEmail = creds$user, password = creds$password)) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()

  if (httr2::resp_is_error(resp)) {
    cli::cli_abort(c(
      "Authentication failed: HTTP {httr2::resp_status(resp)} ({httr2::resp_status_desc(resp)}).",
      "i" = "Double check {.envvar TUF_USER}, {.envvar TUF_PASSWORD} and the country code {.val {country_code}}."
    ))
  }

  body <- httr2::resp_body_json(resp)

  if (is.null(body$access_token)) {
    cli::cli_abort(c(
      "No access token was returned.",
      "i" = "You may not have permission to generate a token for {.val {country_code}}.",
      "i" = "Contact the DM SPC team: {.email ofpdmpro@spc.int}"
    ))
  }

  token_data <- list(
    access     = body$access_token,
    refresh    = body$refresh_token,
    country    = country_code,
    user       = creds$user,
    created_at = Sys.time()
  )

  saveRDS(token_data, tuf_cache_path())
  cli::cli_alert_success("New Tufman2 token saved for {.val {country_code}}.")

  invisible(token_data)
}

#' Get a valid Tufman2 access token, reusing the cache when possible
#'
#' @param country_code Two-letter country/instance code. Defaults to
#'   the `TUF_COUNTRY` environment variable.
#' @param force Force re-authentication even if a cached token looks valid.
#' @return A character string, the bearer token.
#' @export
#' @examples
#' \dontrun{
#' token <- tuf_token()
#' token <- tuf_token(force = TRUE)  # skip the cache, re-authenticate
#' }
tuf_token <- function(country_code = Sys.getenv("TUF_COUNTRY"), force = FALSE) {
  path <- tuf_cache_path()
  country_code <- toupper(country_code)

  if (!force && file.exists(path)) {
    token_data <- readRDS(path)
    age_secs <- as.numeric(difftime(Sys.time(), token_data$created_at, units = "secs"))

    if (age_secs < 3600 && identical(token_data$country, country_code)) {
      return(token_data$access)
    }
  }

  token_data <- tuf_authenticate(country_code)
  token_data$access
}
