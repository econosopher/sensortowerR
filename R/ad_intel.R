.st_ad_types <- c(
  "image", "image-banner", "image-interstitial", "image-other", "banner", "full_screen", "video", "video-rewarded",
  "video-interstitial", "video-other", "playable", "interactive-playable", "interactive-playable-rewarded", "interactive-playable-other"
)
.st_creative_ptype <- function() {
  tibble::tibble(
    app_id = character(), os = character(), countries = character(), ad_unit_id = character(), network = character(),
    ad_type = character(), ad_formats = character(), first_seen = as.Date(character()), last_seen = as.Date(character()),
    share = double(), phashion_group = character(), creative_id = character(), creative_url = character(),
    preview_url = character(), thumb_url = character(), video_duration = double(), width = double(), height = double(),
    title = character(), message = character(), button_text = character()
  )
}
.st_chr <- function(x) if (is.null(x) || !length(x) || is.list(x)) NA_character_ else as.character(x[[1]])
.st_num <- function(x) if (is.null(x) || !length(x) || is.list(x)) NA_real_ else .st_numeric(x[[1]])
.st_id1 <- function(x) if (is.null(x) || !length(x) || is.list(x)) NA_character_ else .st_ids(x[[1]])
.st_strings <- function(x, name, allowed = NULL) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.character(x) || !length(x) || anyNA(x) || any(!nzchar(trimws(x)))) .st_abort(paste0("`", name, "` must be a non-empty character vector."))
  if (!is.null(allowed)) .st_names(x, allowed, name)
  unique(x)
}
.st_ad_countries <- function(countries, what) {
  countries <- .st_countries(countries)
  if ("WW" %in% countries) .st_abort(paste0(what, " has no worldwide scope; WW is not supported. Request country codes."))
  countries
}
.st_ad_period <- function(granularity, allowed) {
  .st_choice(granularity, allowed, "granularity")
  c(daily = "day", weekly = "week", monthly = "month", quarterly = "quarter")[[granularity]]
}
.st_ad_networks <- function(networks, name = "networks") {
  if (is.null(networks)) .st_abort(paste0("`", name, "` is required. Valid names depend on os and endpoint; an invalid name returns the provider's list."))
  .st_strings(networks, name)
}
# [[a, b], ...] pairs (breakdown dates and dimensions, top publishers) as a typed two-column tibble.
.st_pairs <- function(x, names, first = .st_chr) {
  rows <- if (is.list(x)) x else list()
  out <- tibble::tibble(
    a = vapply(rows, function(r) if (length(r) >= 2L) first(r[[1]]) else NA_character_, character(1)),
    b = vapply(rows, function(r) if (length(r) >= 2L) .st_num(r[[2]]) else NA_real_, double(1))
  )
  names(out) <- names
  out
}
# The share series: [[[period_start, period_end], share], ...]. Older responses
# and fixtures carry a single date in place of the pair, which leaves date_to NA.
.st_share_series <- function(x) {
  rows <- if (is.list(x)) x else list()
  bound <- function(r, i) {
    if (length(r) < 2L) {
      return(NA_character_)
    }
    period <- unlist(r[[1]])
    if (length(period) >= i) .st_chr(period[[i]]) else NA_character_
  }
  tibble::tibble(
    date = .st_response_date(vapply(rows, bound, character(1), i = 1L)),
    date_to = .st_response_date(vapply(rows, bound, character(1), i = 2L)),
    share = vapply(rows, function(r) if (length(r) >= 2L) .st_num(r[[2]]) else NA_real_, double(1))
  )
}
.st_ad_units <- function(units, details = FALSE) {
  proto <- .st_creative_ptype()
  if (details) {
    proto$share_breakdown <- list()
    proto$dimensions <- list()
    proto$top_publishers <- list()
  }
  if (is.null(units) || !length(units)) {
    return(proto)
  }
  if (!is.list(units) || !is.null(names(units))) .st_abort("Expected a list of ad units.", "st_schema_error")
  purrr::map(units, function(u) {
    if (!is.list(u) || is.null(names(u))) .st_abort("Expected named ad unit records.", "st_schema_error")
    creatives <- if (is.list(u$creatives)) u$creatives else list()
    if (!length(creatives)) creatives <- list(list())
    x <- purrr::map(creatives, function(cr) {
      tibble::tibble(
        creative_id = .st_id1(cr$id), creative_url = .st_chr(cr$creative_url), preview_url = .st_chr(cr$preview_url),
        thumb_url = .st_chr(cr$thumb_url), video_duration = .st_num(cr$video_duration), width = .st_num(cr$width),
        height = .st_num(cr$height), title = .st_chr(cr$title), message = .st_chr(cr$message), button_text = .st_chr(cr$button_text)
      )
    }) |> purrr::list_rbind()
    formats <- unlist(u$ad_formats)
    x$app_id <- .st_id1(u$app_id)
    x$ad_unit_id <- .st_id1(u$id)
    x$network <- .st_chr(u$network)
    x$ad_type <- .st_chr(u$ad_type)
    x$ad_formats <- if (length(formats)) paste(formats, collapse = ",") else NA_character_
    x$first_seen <- .st_response_date(.st_chr(u$first_seen_at))
    x$last_seen <- .st_response_date(.st_chr(u$last_seen_at))
    x$share <- .st_num(u$share)
    x$phashion_group <- .st_chr(u$phashion_group)
    if (details) {
      x$share_breakdown <- list(.st_share_series(u$breakdown$date))
      x$dimensions <- list(.st_pairs(u$breakdown$dimensions, c("dimension", "share")))
      x$top_publishers <- list(.st_pairs(u$top_publishers$data, c("publisher_app_id", "share"), .st_id1))
    }
    x$app_name <- .st_chr(u$app_info$name)
    x$publisher_name <- .st_chr(u$app_info$publisher_name)
    x
  }) |>
    purrr::list_rbind() |>
    .st_schema(proto)
}
# Page-numbered ad intelligence endpoints: `count` totals ad units, `pages` totals pages.
.st_ad_pages <- function(path, params, auth_token, limit, sizes, envelope) {
  size <- sizes[sizes >= min(limit, max(sizes))][1]
  out <- list()
  seen <- character()
  page <- 1L
  repeat {
    raw <- .st_get(path, c(params, list(limit = size, page = page)), auth_token)
    if (!is.list(raw) || is.null(names(raw)) || !envelope %in% names(raw)) .st_abort(paste0("Response lacks `", envelope, "`."), "st_schema_error")
    batch <- raw[[envelope]]
    if (is.null(batch)) batch <- list()
    if (!is.list(batch) || (length(batch) && !is.null(names(batch)))) .st_abort(paste0("Expected a list in `", envelope, "`."), "st_schema_error")
    fingerprint <- .st_hash(batch)
    if (length(batch) && fingerprint %in% seen) .st_abort("API pagination repeated a page.", "st_schema_error")
    seen <- c(seen, fingerprint)
    out <- c(out, batch)
    count <- suppressWarnings(as.numeric(raw$count %||% NA)[1])
    pages <- suppressWarnings(as.numeric(raw$pages %||% NA)[1])
    if (length(batch) < size || length(out) >= limit || (!is.na(count) && page * size >= count) || (!is.na(pages) && page >= pages)) break
    page <- page + 1L
  }
  out[seq_len(min(length(out), limit))]
}
.st_ad_filters <- function(placements, video_durations, aspect_ratios, banner_dimensions, new_creative) {
  .st_flag(new_creative, "new_creative")
  list(
    placements = .st_strings(placements, "placements", c("ad_on_reel", "feed", "marketplace", "player", "reel", "search", "story", "other")),
    video_durations = .st_strings(video_durations, "video_durations"),
    aspect_ratios = .st_strings(aspect_ratios, "aspect_ratios", c("9:16", "4:5", "1:1", "1.91:1", "16:9", "2:3", "other")),
    banner_dimensions = .st_strings(banner_dimensions, "banner_dimensions", c("970x250", "728x90", "350x110", "320x50", "other")),
    new_creative = if (new_creative) TRUE
  )
}

#' Fetch ad creatives for apps
#'
#' Retrieves the Creative Gallery for each app: the ad units seen over a date
#' range on the requested networks, with each unit's share of voice and its
#' creative assets.
#' @inheritParams st_metrics
#' @param data App IDs, as a data frame with `app_id` and `os` columns or a
#'   character vector with `os`. iOS, Android and unified IDs are accepted.
#'   Extra columns are kept.
#' @param date_from,date_to Date range in which creatives were seen.
#' @param countries Country codes, sent together as one scope; `share` is over
#'   that combined scope. WW is rejected: the provider answers it with no
#'   creatives.
#' @param networks Required ad networks, such as `c("Admob", "Applovin",
#'   "TikTok", "Youtube")`. Valid names depend on `os`: iOS rejects
#'   `"Facebook"`, which unified accepts. An invalid name aborts with the
#'   provider's list of valid networks.
#' @param ad_types Ad types to include, such as video, image, playable, banner
#'   or their subtypes (for example video-rewarded).
#' @param placements,video_durations,aspect_ratios,banner_dimensions Optional
#'   provider filters. `video_durations` takes second ranges such as `"10:30"`,
#'   `":3"` or `"60:"`.
#' @param new_creative If TRUE, only creatives first seen within the date range.
#' @param limit Maximum ad units per app. Every page is retrieved up to this limit.
#' @param details If TRUE, adds list-columns `share_breakdown` (date, date_to,
#'   share: one row per period the provider reports, usually a week, with the
#'   period's first and last day), `dimensions` (dimension, share) and
#'   `top_publishers` (publisher_app_id, share) for each ad unit.
#' @return One row per creative asset, with its ad unit's fields repeated:
#'   app_id, os, countries (the comma-separated scope), ad_unit_id, network,
#'   ad_type, ad_formats (comma-separated), first_seen, last_seen, share
#'   (fraction of the app's impressions in scope), phashion_group, creative_id,
#'   creative_url, preview_url, thumb_url, video_duration (seconds), width,
#'   height, title, message and button_text. An ad unit without creatives keeps
#'   one row with missing creative fields. Asset URLs need no token; see
#'   [st_creative_download()].
#' @examples
#' # Empty input returns a typed tibble without authentication or network calls.
#' apps <- tibble::tibble(app_id = character(), os = character())
#' st_creatives(apps, "2026-05-01", "2026-10-31", networks = c("Admob", "Youtube"))
#' @export
st_creatives <- function(data, date_from, date_to, os = NULL, countries = "US", networks = NULL,
                         ad_types = c("video", "image", "playable"), placements = NULL, video_durations = NULL,
                         aspect_ratios = NULL, banner_dimensions = NULL, new_creative = FALSE, limit = 100,
                         details = FALSE, errors = c("abort", "partial"), auth_token = NULL) {
  input <- .st_inputs(data, os)
  dates <- .st_dates(date_from, date_to)
  countries <- .st_ad_countries(countries, "Creative intelligence (WW returns no creatives)")
  networks <- .st_ad_networks(networks)
  ad_types <- .st_strings(ad_types, "ad_types", .st_ad_types)
  filters <- .st_ad_filters(placements, video_durations, aspect_ratios, banner_dimensions, new_creative)
  limit <- .st_int(limit, "limit")
  .st_flag(details, "details")
  errors <- match.arg(errors)
  proto <- .st_ad_units(NULL, details)
  scope <- paste(countries, collapse = ",")
  out <- .st_special(input, function(id, platform) {
    params <- c(list(app_ids = id, countries = countries, networks = networks, ad_types = ad_types, display_breakdown = details), dates, filters)
    x <- .st_ad_units(.st_ad_pages(paste0(platform, "/ad_intel/creatives"), params, auth_token, limit, c(10L, 50L, 100L), "ad_units"), details)
    x$app_id[is.na(x$app_id)] <- id
    x$countries <- rep(scope, nrow(x))
    x$app_name <- NULL
    x$publisher_name <- NULL
    x
  }, proto, errors, "ad_intel/creatives")
  out$countries[is.na(out$countries)] <- scope
  out
}

#' Fetch top creatives for a category
#'
#' Ranks ad units by share of voice for one network, category and period.
#' @inheritParams st_creatives
#' @param os ios, android or unified (default).
#' @param date Start of the period, as a Date or YYYY-MM-DD string.
#' @param category Category ID. iOS IDs (such as 6014 for Games) also serve
#'   unified; Android uses its own IDs (such as game).
#' @param countries Country codes, requested one at a time. WW is rejected.
#' @param network One network, such as Youtube. An invalid name aborts with the
#'   provider's list of valid networks for `os`.
#' @param granularity Period length: weekly, monthly (default) or quarterly.
#' @param limit Maximum ad units per country.
#' @return The [st_creatives()] columns plus rank (the provider's order),
#'   app_name, publisher_name, category, date and period. countries holds the
#'   single country of each ranking.
#' @export
st_top_creatives <- function(date, category, network, os = "unified", countries = "US", ad_types = c("video", "image", "playable"),
                             granularity = "monthly", placements = NULL, video_durations = NULL, aspect_ratios = NULL,
                             banner_dimensions = NULL, new_creative = FALSE, limit = 100, auth_token = NULL) {
  date <- .st_date(date, "date")
  category <- .st_string(as.character(category), "category")
  network <- .st_string(network, "network")
  os <- .st_os(os)
  countries <- .st_ad_countries(countries, "Creative intelligence")
  ad_types <- .st_strings(ad_types, "ad_types", .st_ad_types)
  period <- .st_ad_period(granularity, c("weekly", "monthly", "quarterly"))
  filters <- .st_ad_filters(placements, video_durations, aspect_ratios, banner_dimensions, new_creative)
  limit <- .st_int(limit, "limit")
  proto <- .st_ad_units(NULL)
  proto <- tibble::add_column(proto, rank = integer(), .before = 1L)
  proto[c("app_name", "publisher_name", "category", "date", "period")] <- list(character(), character(), character(), as.Date(character()), character())
  out <- purrr::map(countries, function(country) {
    params <- c(list(date = date, period = period, category = category, country = country, network = network, ad_types = ad_types), filters)
    x <- .st_ad_units(.st_ad_pages(paste0(os, "/ad_intel/creatives/top"), params, auth_token, limit, c(25L, 100L, 250L), "ad_units"))
    units <- unique(x$ad_unit_id)
    x$rank <- match(x$ad_unit_id, units)
    x$os <- rep(os, nrow(x))
    x$countries <- rep(country, nrow(x))
    x$category <- rep(category, nrow(x))
    x$date <- rep(date, nrow(x))
    x$period <- rep(period, nrow(x))
    x
  }) |> purrr::list_rbind()
  .st_schema(out, proto)
}

#' Fetch advertising share of voice
#'
#' Retrieves each app's share of ad impressions by network, country and period
#' from Network Analysis.
#' @inheritParams st_creatives
#' @param countries Optional country codes. NULL (default) returns every
#'   country the provider reports. WW is rejected.
#' @param networks Optional networks. NULL returns every network reported.
#' @param granularity daily, weekly or monthly (default).
#' @return A long tibble with app_id, os, country, date, metric (sov), value,
#'   unit (fraction of the network's impressions in that country and period),
#'   period (day, week or month) and network. A value of 0 means a share below
#'   0.000001.
#' @examples
#' # Empty input returns a typed tibble without authentication or network calls.
#' apps <- tibble::tibble(app_id = character(), os = character())
#' st_ad_sov(apps, "2026-05-01", "2026-10-31")
#' @export
st_ad_sov <- function(data, date_from, date_to, os = NULL, countries = NULL, networks = NULL, granularity = "monthly",
                      errors = c("abort", "partial"), auth_token = NULL) {
  input <- .st_inputs(data, os)
  dates <- .st_dates(date_from, date_to)
  if (!is.null(countries)) countries <- .st_ad_countries(countries, "Share of voice")
  networks <- .st_strings(networks, "networks")
  period <- .st_ad_period(granularity, c("daily", "weekly", "monthly"))
  errors <- match.arg(errors)
  proto <- .st_metric_ptype()
  proto$network <- character()
  .st_special(input, function(id, platform) {
    raw <- .st_get(paste0(platform, "/ad_intel/network_analysis"), c(list(app_ids = id, period = period, countries = countries, networks = networks), dates), auth_token)
    x <- .st_records(raw)
    if (!nrow(x)) {
      return(proto)
    }
    x$app_id <- .st_ids(.st_column(x, "app_id", TRUE))
    x$country <- as.character(.st_column(x, "country", TRUE))
    x$network <- as.character(.st_column(x, "network", TRUE))
    x$date <- .st_response_date(.st_column(x, "date", TRUE))
    x$value <- .st_numeric(.st_column(x, "sov", TRUE))
    x$sov <- NULL
    x$metric <- rep("sov", nrow(x))
    x$unit <- rep("fraction", nrow(x))
    x$period <- rep(period, nrow(x))
    .st_unique(x, c("app_id", "country", "network", "date"))
  }, proto, errors, "ad_intel/network_analysis")
}

#' Rank top advertisers or ad publishers
#'
#' Lists the apps with the largest share of voice as advertisers (or as
#' publishers showing ads) for one network, category, country and period.
#' @inheritParams st_top_creatives
#' @param role advertisers (default) or publishers.
#' @param network One network, such as Youtube or Apple Search Ads. An invalid
#'   name aborts with the provider's list of valid networks for `os`.
#' @param countries Country codes, requested one at a time. WW is rejected.
#' @param limit Maximum apps per country.
#' @param filter Optional st_filter object or custom fields filter ID with one
#'   server ID.
#' @return A tibble with rank (the provider's order), app_id, os, app_name,
#'   publisher_id, publisher_name, sov and prev_sov (fractions of the network's
#'   impressions in the period and the period before), unit, country, network,
#'   category, role, date and period. The provider reports percentages; they
#'   are divided by 100 to match [st_ad_sov()].
#' @export
st_ad_top_apps <- function(date, category, network, role = c("advertisers", "publishers"), os = "unified", countries = "US",
                           granularity = "monthly", limit = 100, filter = NULL, auth_token = NULL) {
  date <- .st_date(date, "date")
  category <- .st_string(as.character(category), "category")
  network <- .st_string(network, "network")
  role <- match.arg(role)
  os <- .st_os(os)
  countries <- .st_ad_countries(countries, "Ad intelligence")
  period <- .st_ad_period(granularity, c("weekly", "monthly", "quarterly"))
  limit <- .st_int(limit, "limit")
  filter_id <- .st_filter_ids(filter)
  if (length(filter_id) > 1L) .st_abort("Top advertisers accept one custom fields filter ID; OR filters are not supported.")
  proto <- tibble::tibble(
    rank = integer(), app_id = character(), os = character(), app_name = character(), publisher_id = character(),
    publisher_name = character(), sov = double(), prev_sov = double(), unit = character(), country = character(),
    network = character(), category = character(), role = character(), date = as.Date(character()), period = character()
  )
  out <- purrr::map(countries, function(country) {
    params <- list(role = role, date = date, period = period, category = category, country = country, network = network, custom_fields_filter_id = filter_id)
    apps <- .st_ad_pages(paste0(os, "/ad_intel/top_apps"), params, auth_token, limit, c(25L, 100L, 250L), "apps")
    if (!length(apps)) {
      return(proto)
    }
    purrr::map(apps, function(a) {
      if (!is.list(a) || is.null(names(a))) .st_abort("Expected named app records.", "st_schema_error")
      tibble::tibble(
        app_id = .st_id1(a$app_id), app_name = .st_chr(a$name), publisher_id = .st_id1(a$publisher_id),
        publisher_name = .st_chr(a$publisher_name), sov = .st_num(a$sov) / 100, prev_sov = .st_num(a$prev_sov) / 100
      )
    }) |>
      purrr::list_rbind() |>
      dplyr::mutate(
        rank = dplyr::row_number(), os = .env$os, unit = "fraction", country = .env$country, network = .env$network,
        category = .env$category, role = .env$role, date = .env$date, period = .env$period
      )
  }) |> purrr::list_rbind()
  .st_schema(out, proto)
}

#' Download creative assets
#'
#' Saves the thumbnail, preview or media file of each creative to a directory.
#' Asset URLs are public storage links: no Sensor Tower token is sent.
#' @param data A tibble from [st_creatives()] or [st_top_creatives()], or any
#'   data frame with `creative_id` and the URL columns for `assets`.
#' @param dir Directory for the files; created if missing.
#' @param assets Any of thumb (`thumb_url`), preview (`preview_url`) and media
#'   (`creative_url`).
#' @param overwrite If FALSE (default), a file already saved for a creative and
#'   asset is reused without a request.
#' @return `data` with `<asset>_path` and `<asset>_status` columns per asset.
#'   Files are named `<creative_id>_<asset>.<ext>`, with the extension taken
#'   from the response content type (or the URL when the type is unknown).
#'   Status is downloaded, exists, no_url, invalid or error. Each creative and
#'   asset is fetched once even when it appears on several rows. Failures do not
#'   abort; they warn and keep a missing path.
#' @examples
#' creatives <- tibble::tibble(creative_id = "a1", thumb_url = NA_character_)
#' st_creative_download(creatives, tempfile("creatives"))
#' @export
st_creative_download <- function(data, dir, assets = "thumb", overwrite = FALSE) {
  if (!is.data.frame(data)) .st_abort("`data` must be a data frame of creatives.")
  data <- tibble::as_tibble(dplyr::ungroup(data))
  .st_string(dir, "dir")
  assets <- .st_names(assets, c("thumb", "preview", "media"), "assets")
  .st_flag(overwrite, "overwrite")
  url_cols <- c(thumb = "thumb_url", preview = "preview_url", media = "creative_url")[assets]
  missing <- setdiff(c("creative_id", url_cols), names(data))
  if (length(missing)) .st_abort(paste0("`data` lacks column(s): ", paste(missing, collapse = ", "), "."))
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dir)) .st_abort("Could not create `dir`.")
  ids <- as.character(data$creative_id)
  failed <- 0L
  for (asset in assets) {
    urls <- as.character(data[[url_cols[[asset]]]])
    key <- paste(ids, urls, sep = "\r")
    first <- !duplicated(key)
    done <- purrr::map(which(first), function(i) {
      .st_download_one(ids[i], urls[i], asset, dir, overwrite)
    })
    index <- match(key, key[first])
    data[[paste0(asset, "_path")]] <- vapply(done, `[[`, character(1), "path")[index]
    data[[paste0(asset, "_status")]] <- vapply(done, `[[`, character(1), "status")[index]
    failed <- failed + sum(vapply(done, `[[`, character(1), "status") == "error")
  }
  if (failed) rlang::warn(paste0(failed, " creative download(s) failed; inspect the *_status columns."), class = "st_download_warning")
  data
}
.st_download_one <- function(id, url, asset, dir, overwrite) {
  result <- function(status, path = NA_character_) list(status = status, path = path)
  if (is.na(url) || !nzchar(url)) {
    return(result("no_url"))
  }
  # IDs come from the API; only plain names may become file names.
  if (is.na(id) || !grepl("^[A-Za-z0-9_-]{1,128}$", id) || !grepl("^https?://", url)) {
    return(result("invalid"))
  }
  stem <- paste0(id, "_", asset)
  existing <- list.files(dir, pattern = paste0("^", stem, "\\.[A-Za-z0-9]+$"), full.names = TRUE)
  if (length(existing) && !overwrite) {
    return(result("exists", existing[[1]]))
  }
  part <- file.path(dir, paste0(".", stem, ".part"))
  on.exit(unlink(part), add = TRUE)
  type <- tryCatch(.st_fetch_asset(url, part), error = function(e) NULL)
  if (is.null(type) || !file.exists(part)) {
    return(result("error"))
  }
  path <- file.path(dir, paste0(stem, ".", .st_asset_ext(type, url)))
  unlink(existing)
  if (!file.rename(part, path)) {
    return(result("error"))
  }
  result("downloaded", path)
}
# A plain request: asset links are public storage URLs and never receive the token.
.st_fetch_asset <- function(url, path) {
  resp <- httr2::request(url) |>
    httr2::req_user_agent("sensortowerR") |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 3, max_seconds = 60, is_transient = function(resp) httr2::resp_status(resp) %in% c(429L, 500L, 502L, 503L, 504L)) |>
    httr2::req_perform(path = path)
  httr2::resp_header(resp, "content-type") %||% NA_character_
}
.st_asset_ext <- function(type, url) {
  type <- tolower(trimws(sub(";.*$", "", as.character(type %||% NA_character_)[1])))
  known <- c(
    "image/jpeg" = "jpg", "image/jpg" = "jpg", "image/png" = "png", "image/gif" = "gif", "image/webp" = "webp",
    "video/mp4" = "mp4", "video/webm" = "webm", "video/quicktime" = "mov", "text/html" = "html", "application/zip" = "zip"
  )
  if (!is.na(type) && type %in% names(known)) {
    return(known[[type]])
  }
  path <- sub("^.*/", "", sub("^[a-z]+://[^/]*", "", sub("[?#].*$", "", url)))
  ext <- if (grepl("\\.[A-Za-z0-9]{1,5}$", path)) tolower(sub("^.*\\.", "", path)) else "bin"
  ext
}
