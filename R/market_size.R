#' Query Sensor Tower Market Size
#'
#' Fetch Facets estimates for one breakdown over time. Use [st_market_size()]
#' for store estimates and [st_market_usage()] for time spent. The two bundles
#' use different platform filters.
#'
#' @inheritParams st_metrics
#' @param breakdown One of `"app_game_category"`, `"app_primary_category"`,
#'   `"unified_app_game_category"`, `"unified_app_primary_category"`,
#'   `"game_genre"`, `"game_sub_genre"`, `"game_art_style"`, or `"region"`.
#'   Store estimates also accept `"device"`. Date is always included.
#' @param categories Character vector of primary store category IDs, e.g.
#'   `c("6014", "game")` for Games. `NULL` leaves this filter unset.
#' @param game_categories Character vector of game category IDs, e.g.
#'   `c("7012", "game_puzzle")` for Puzzle. See [st_categories()].
#' @param countries Uppercase country codes or `"WW"` for worldwide.
#'   With `breakdown = "region"`, `"WW"` requests all individual regions.
#' @param devices Store devices to include, drawn from `"iphone"`, `"ipad"`
#'   and `"android"`. Multiple devices form a combined scope unless grouping
#'   by device. Request a single device to restrict another breakdown.
#' @param os Store platform for usage, either `"ios"` or `"android"`.
#' @param metrics Store measures from `"revenue"`, `"downloads"` and `"rpd"`
#'   (provider revenue per download). Usage measures are `"time_spent"` and
#'   `"total_time_spent"`, kept in the provider's native units.
#' @param revenue_unit `"dollars"` or `"cents"` for revenue and RPD.
#' @param granularity `"daily"`, `"weekly"`, `"monthly"`, or `"quarterly"`.
#'   Dates label period starts. Only starts in the inclusive range are kept.
#' @details
#' Market Size uses a different series from [st_market_metrics()] and
#' [st_store_metrics()]. Re-fetch comparison periods using the same breakdown,
#' devices and filters. Do not splice series or sum ratios across rows.
#' For Sunday to Saturday weeks request daily data and aggregate explicitly.
#'
#' A filter restricts the population independently of the breakdown. Separate
#' country queries prevent the API from combining countries into one result.
#' No OS is inferred from a category ID. Unclassified groups are kept as
#' `NA`. Missing observations are never filled with zero. Check expected keys
#' before calculating totals. Usage fields are not converted to minutes or
#' treated as counts of active users.
#' @return An ungrouped tibble with a character column named for the breakdown
#'   (`region` is returned as `country`), `country`, `date`, `source` and either
#'   `devices` (comma-separated selection) or `os`. Long results include
#'   `metric`, `value`, `unit` and `period`. Wide results include a value, unit
#'   and period column for each metric.
#' @examples
#' \dontrun{
#' st_market_size("2026-01-01", "2026-01-31",
#'   game_categories = c("7012", "game_puzzle"), granularity = "daily"
#' )
#' st_market_size("2026-01-01", "2026-03-31",
#'   breakdown = "app_primary_category", categories = c("6014", "game"),
#'   countries = c("US", "GB"), shape = "wide"
#' )
#' st_market_usage("2026-01-01", "2026-01-31",
#'   os = "ios",
#'   breakdown = "game_genre", countries = "US"
#' )
#' }
#' @seealso [st_facets()] for the original response fields.
#' @export
st_market_size <- function(date_from, date_to, breakdown = "app_game_category",
                           categories = NULL, game_categories = NULL,
                           countries = "WW", devices = c("iphone", "ipad", "android"),
                           granularity = "monthly", metrics = c("revenue", "downloads"),
                           revenue_unit = c("dollars", "cents"),
                           shape = c("long", "wide"), auth_token = NULL) {
  devices <- unname(.st_names(devices, c("iphone", "ipad", "android"), "devices"))
  metrics <- .st_names(metrics, c("revenue", "downloads", "rpd"), "metrics")
  dollars <- match.arg(revenue_unit) == "dollars"
  currency <- if (dollars) "USD" else "USD_cents"
  units <- c(
    revenue = currency, downloads = "downloads",
    rpd = paste0(currency, "_per_download")
  )
  .st_market_series(
    date_from, date_to, breakdown, categories, game_categories, countries,
    granularity, units[metrics], match.arg(shape), auth_token,
    scope = list(bundle = "mobile_store_estimates", devices = devices),
    dollars = dollars
  )
}

#' @rdname st_market_size
#' @export
st_market_usage <- function(date_from, date_to, os, breakdown = "app_game_category",
                            categories = NULL, game_categories = NULL,
                            countries = "WW", granularity = "monthly",
                            metrics = c("time_spent", "total_time_spent"),
                            shape = c("long", "wide"), auth_token = NULL) {
  os <- .st_choice(os, c("ios", "android"), "os")
  metrics <- .st_names(metrics, c("time_spent", "total_time_spent"), "metrics")
  units <- c(time_spent = "provider_native", total_time_spent = "provider_native")
  .st_market_series(
    date_from, date_to, breakdown, categories, game_categories, countries,
    granularity, units[metrics], match.arg(shape), auth_token,
    scope = list(bundle = "mobile_usage_estimates", os = os)
  )
}

.st_market_ids <- function(x, name) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.character(x) || !length(x) || anyNA(x) ||
    any(!nzchar(x) | grepl("[,[:space:]]", x))) {
    .st_abort(paste0("`", name, "` must be a vector of non-empty category IDs."))
  }
  unique(x)
}

.st_market_series <- function(date_from, date_to, breakdown, categories,
                              game_categories, countries, granularity, units,
                              shape, auth_token, scope, dollars = FALSE) {
  dimensions <- c(
    "app_game_category", "app_primary_category",
    "unified_app_game_category", "unified_app_primary_category",
    "game_genre", "game_sub_genre", "game_art_style", "region",
    if (!is.null(scope$devices)) "device"
  )
  breakdown <- .st_choice(breakdown, dimensions, "breakdown")
  categories <- .st_market_ids(categories, "categories")
  game_categories <- .st_market_ids(game_categories, "game_categories")
  countries <- unname(.st_countries(countries))
  dates <- .st_dates(date_from, date_to)
  period <- switch(.st_granularity(granularity),
    daily = "day",
    weekly = "week",
    monthly = "month",
    quarterly = "quarter"
  )
  query <- c(scope, dates, list(
    breakdown = c(breakdown, "date"), date_granularity = period,
    app_primary_categories = categories, app_game_categories = game_categories
  ))
  allowed <- switch(breakdown,
    app_game_category = game_categories,
    app_primary_category = categories,
    device = scope$devices,
    region = if (!identical(countries, "WW")) countries
  )

  # Market Size returns a time series, not an offset-paginated ranking.
  regions <- if (breakdown == "region") list(countries) else as.list(countries)
  parts <- vector("list", length(regions))
  for (i in seq_along(regions)) {
    country <- regions[[i]]
    query$regions <- if (!identical(country, "WW")) country
    raw <- st_facets(query, auth_token)
    parts[[i]] <- .st_market_rows(raw, breakdown, allowed, country, scope, units, period, dollars)
  }
  data <- purrr::list_rbind(parts) |>
    dplyr::filter(.data$date >= dates$start_date, .data$date <= dates$end_date)
  keys <- c("country", if (breakdown != "region") breakdown, "date")
  data <- .st_unique(data, c(keys, "metric")) |>
    dplyr::arrange(!!!rlang::syms(keys))
  .st_shape_metrics(data, names(units), shape)
}

.st_market_rows <- function(raw, breakdown, allowed, country, scope, units, period, dollars) {
  fields <- c(breakdown, "date", paste0("est_mobile_", names(units)))
  for (field in fields) {
    column <- .st_column(raw, field, required = TRUE)
    if (is.list(column) || (is.logical(column) && any(!is.na(column)))) {
      .st_abort(paste0("Invalid scalar field in Market Size response: ", field, "."), "st_schema_error")
    }
  }
  group <- .st_ids(.st_column(raw, breakdown))
  group[!is.na(group) & !nzchar(trimws(group))] <- NA_character_
  if (!is.null(allowed) && any(!is.na(group) & !group %in% allowed)) {
    .st_abort("Market Size returned an unrequested group.", "st_schema_error")
  }
  date <- .st_response_date(.st_column(raw, "date"))
  if (anyNA(date)) {
    .st_abort("Market Size returned a missing date.", "st_schema_error")
  }
  keys <- tibble::tibble(date = date)
  if (breakdown == "region") {
    keys$country <- group
  } else {
    keys[[breakdown]] <- group
    keys$country <- country
  }
  if (is.null(scope$devices)) {
    keys$os <- scope$os
  } else {
    keys$devices <- paste(scope$devices, collapse = ",")
  }
  keys$source <- "market_size"

  purrr::imap(units, function(unit, metric) {
    field <- paste0("est_mobile_", metric)
    value <- .st_numeric(.st_column(raw, field))
    if (dollars && metric %in% c("revenue", "rpd")) {
      value <- value / 100
    }
    tibble::add_column(keys, metric = metric, value = value, unit = unit, period = period)
  }) |>
    purrr::list_rbind()
}
