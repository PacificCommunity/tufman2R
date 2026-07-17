# tufman2R (development version)

## New features

* Authentication and token caching (`tuf_authenticate()`, `tuf_token()`),
  reusing a cached token for up to an hour.
* `tuf_list_reports()` and `tuf_get_report_attributes()` for discovering
  available reports and their filter attributes.
* `tuf_get_report_data()` for downloading report data, with per-report
  attribute filtering and on-disk caching (`overwrite = FALSE` by
  default).
* `tuf_read_bundle()` / `tuf_get_report_bundle()`: YAML-based bundles
  for recurring, multi-report pulls, with `{{report_year}}` /
  `{{country_code}}` templating.

## Bug fixes

* Fixed `dir.create()`/`file.path()` case mismatch in
  `tuf_get_report_data()` and `tuf_get_report_bundle()`, where
  `save_folder` was silently lowercased in one place but not another,
  causing "file not found" failures whenever a save path contained
  uppercase characters.
* `tuf_download_report()` no longer errors on a genuinely empty
  response body (a valid "no data for these attrs" result, not an
  HTTP error).
