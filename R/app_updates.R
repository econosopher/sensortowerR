# The provider keys version history by "YYYY-MM-DD 00:00:00 UTC" and sends the
# update timeline as [timestamp, {field: change}] pairs. Every field is present on
# every timeline entry: it is empty, or has equal before and after, when unchanged.
.st_changed <- function(x) {
  length(x) > 0L && !(all(c("before", "after") %in% names(x)) && identical(x$before, x$after))
}
.st_timeline_changes <- function(timeline) {
  purrr::map(timeline, function(entry) {
    if (length(entry) != 2L || !is.character(entry[[1]]) || !is.list(entry[[2]])) .st_abort("Unexpected update timeline entry.", "st_schema_error")
    fields <- Filter(.st_changed, entry[[2]][names(entry[[2]]) != "version"])
    tibble::tibble(date = rep(.st_response_date(entry[[1]]), length(fields)), field = as.character(names(fields)), change = unname(fields))
  }) |> purrr::list_rbind(ptype = tibble::tibble(date = as.Date(character()), field = character(), change = list()))
}
.st_update_rows <- function(history, timeline, id, dates) {
  for (raw in list(history, timeline)) {
    if (!"update_data" %in% names(raw)) .st_abort("Response lacks `update_data`.", "st_schema_error")
    found <- raw$app_info$app_id
    if (!is.null(found) && .st_ids(found) != id) .st_abort("Specialist response contains an unrequested ID.", "st_schema_error")
  }
  versions <- history$update_data
  if (!length(versions)) {
    return(NULL)
  }
  released <- .st_response_date(names(versions) %||% .st_abort("Version history entries lack dates.", "st_schema_error"))
  versions <- versions[order(released)]
  released <- sort(released)
  changes <- .st_timeline_changes(timeline$update_data)
  changes <- changes[order(changes$date), ]
  text <- function(entry, name) {
    x <- entry[[name]]
    if (is.null(x) || identical(x, "N/A")) NA_character_ else as.character(x)
  }
  keep <- which(released >= dates$start_date & released <= dates$end_date)
  purrr::map(keep, function(i) {
    # A version is current from its own date until the next entry's date.
    until <- if (i < length(released)) released[i + 1L] else dates$end_date + 1L
    own <- changes[changes$date >= released[i] & changes$date < until & changes$date <= dates$end_date, ]
    tibble::tibble(
      date = released[i], version = text(versions[[i]], "after"), previous_version = text(versions[[i]], "before"),
      release_notes = text(versions[[i]], "version_summary"),
      changed_fields = if (nrow(own)) paste(sort(unique(own$field)), collapse = ",") else NA_character_,
      changes = list(own)
    )
  }) |> purrr::list_rbind()
}
#' Fetch app version and store page update history
#' @inheritParams st_metrics
#' @param data Store IDs, as a data frame with `app_id` and `os` columns or a
#'   character vector with `os`. Unified IDs are rejected; expand them with
#'   st_app(target_os = 'ios' or 'android').
#' @param date_from,date_to Release dates to keep, inclusive.
#' @param countries Store country codes (default US). The provider has no
#'   worldwide store, so WW is rejected. Each app and country is requested
#'   separately.
#' @return A tibble with one row per version history entry, oldest first within
#'   each app and country:
#'   * app_id, os, country, date (the day the entry appeared).
#'   * version and previous_version (NA before the first release). The two are
#'     equal when the store changed the release notes without a new version.
#'   * release_notes as the store published them; Google Play text can contain
#'     HTML tags and entities.
#'   * changed_fields: comma-separated store page fields that changed while the
#'     entry was current (such as screenshot, description, icon, events or
#'     feature_graphic), or NA.
#'   * changes: a list-column of tibbles (date, field, change) with the
#'     provider's raw before/after values for those changes.
#' @details Combines `{os}/apps/version_history` with
#'   `{os}/app_update/get_app_update_history`. A store page change belongs to the
#'   latest version entry on or before its date, up to `date_to`; changes made
#'   before the first returned entry are not included. The provider does not
#'   hold every field for the whole history, so an empty `changes` does not
#'   prove the store page was unchanged. Its store page history for an app may
#'   start years after its version history.
#' @examples
#' # Empty input returns a typed tibble without authentication or network calls.
#' apps <- tibble::tibble(app_id = character(), os = character())
#' st_app_updates(apps, date_from = "2026-01-01", date_to = "2026-03-31")
#' @export
st_app_updates <- function(data, date_from, date_to, os = NULL, countries = "US",
                           errors = c("abort", "partial"), auth_token = NULL) {
  input <- .st_inputs(data, os)
  dates <- .st_dates(date_from, date_to)
  countries <- .st_countries(countries)
  errors <- match.arg(errors)
  if (any(input$os == "unified")) .st_abort("App updates require store IDs. Use st_app(target_os = ...).")
  if ("WW" %in% countries) .st_abort("App updates need store countries; WW is not available.")
  proto <- tibble::tibble(
    app_id = character(), os = character(), country = character(), date = as.Date(character()), version = character(),
    previous_version = character(), release_notes = character(), changed_fields = character(), changes = list()
  )
  # The timeline takes a look-back in days from today, not a date range.
  days <- max(1L, as.integer(Sys.Date() - dates$start_date) + 2L)
  .st_special(input, function(id, platform) {
    purrr::map(countries, function(country) {
      .st_attempt(function() {
        params <- list(app_id = id, country = country)
        history <- .st_get(paste0(platform, "/apps/version_history"), params, auth_token)
        timeline <- .st_get(paste0(platform, "/app_update/get_app_update_history"), c(params, list(date_limit = days)), auth_token)
        x <- .st_update_rows(history, timeline, id, dates) %||% proto[0, -(1:3)]
        x$app_id <- rep(id, nrow(x))
        x$country <- rep(country, nrow(x))
        x
      }, function() {
        x <- vctrs::vec_init(proto, 1L)
        x$app_id <- id
        x$country <- country
        x
      }, errors, paste0("app_updates [", id, ", ", country, "]"))
    }) |> purrr::list_rbind()
  }, proto, errors, "app_updates")
}
