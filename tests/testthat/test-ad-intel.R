ad_unit <- function(id = "u1", app_id = 6504948123, n = 2, network = "Youtube", ...) {
  creatives <- lapply(seq_len(n), function(i) {
    list(
      id = paste0(id, "c", i), creative_url = paste0("https://assets.example/", id, i, ".mp4"),
      preview_url = paste0("https://assets.example/p", i), thumb_url = paste0("https://assets.example/t", i, ".jpg"),
      video_duration = 15, width = 720, height = 1280, title = "Design", message = "Play now", button_text = "Install"
    )
  })
  c(list(
    id = id, app_id = app_id, network = network, phashion_group = paste0("g", id), ad_type = "video",
    first_seen_at = "2026-05-02", last_seen_at = "2026-10-30", creatives = creatives, ad_formats = list("interstitial", "rewarded"),
    share = 0.25, breakdown = list(date = list(list("2026-05-01", 0.1), list("2026-06-01", 0.4)), dimensions = list(list("720x1280", 1))),
    top_publishers = list(count = 2, data = list(list(1234567890123, 0.6), list("com.pub", 0.4)))
  ), list(...))
}

test_that("creatives map parameters and return one row per creative", {
  calls <- local_api(function(path, q, req) {
    expect_equal(path, "/v1/ios/ad_intel/creatives")
    expect_equal(q$app_ids, "6504948123")
    expect_equal(q$countries, "US,GB")
    expect_equal(q$networks, "Admob,Youtube")
    expect_equal(q$ad_types, "video,playable")
    expect_equal(q$start_date, "2026-05-01")
    expect_equal(q$end_date, "2026-10-31")
    expect_equal(q$display_breakdown, "false")
    expect_equal(q$limit, "100")
    expect_equal(q$page, "1")
    expect_equal(q$placements, "feed,story")
    expect_equal(q$video_durations, ":15,60:")
    expect_equal(q$aspect_ratios, "9:16")
    expect_equal(q$new_creative, "true")
    expect_null(q$banner_dimensions)
    list(count = 2, available_networks = list("Youtube"), ad_units = list(ad_unit("u1"), ad_unit("u2", n = 0)))
  })
  input <- tibble::tibble(app_id = "6504948123", os = "ios", cohort = "home")
  out <- st_creatives(input, "2026-05-01", "2026-10-31",
    countries = c("US", "GB"), networks = c("Admob", "Youtube"), ad_types = c("video", "playable"),
    placements = c("feed", "story"), video_durations = c(":15", "60:"), aspect_ratios = "9:16", new_creative = TRUE
  )
  expect_length(calls$requests, 1L)
  expect_equal(nrow(out), 3L)
  expect_equal(setdiff(names(out), names(.st_creative_ptype())), "cohort")
  expect_equal(out$app_id, rep("6504948123", 3))
  expect_equal(out$cohort, rep("home", 3))
  expect_equal(out$countries, rep("US,GB", 3))
  expect_equal(out$ad_unit_id, c("u1", "u1", "u2"))
  expect_equal(out$creative_id, c("u1c1", "u1c2", NA))
  expect_equal(out$ad_formats[1], "interstitial,rewarded")
  expect_equal(out$first_seen[1], as.Date("2026-05-02"))
  expect_s3_class(out$last_seen, "Date")
  expect_equal(out$share, rep(0.25, 3))
  expect_equal(out$video_duration[1], 15)
  expect_equal(out$button_text[1], "Install")
  expect_false(any(c("share_breakdown", "app_name") %in% names(out)))
})

test_that("creatives details add breakdown and publisher list-columns", {
  local_api(function(path, q, req) {
    expect_equal(q$display_breakdown, "true")
    list(count = 1, ad_units = list(ad_unit("u1", n = 1)))
  })
  out <- st_creatives("6504948123", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", details = TRUE)
  expect_equal(out$share_breakdown[[1]]$date, as.Date(c("2026-05-01", "2026-06-01")))
  expect_equal(out$share_breakdown[[1]]$share, c(0.1, 0.4))
  expect_true(all(is.na(out$share_breakdown[[1]]$date_to)))
  expect_equal(out$dimensions[[1]], tibble::tibble(dimension = "720x1280", share = 1))
  expect_equal(out$top_publishers[[1]]$publisher_app_id, c("1234567890123", "com.pub"))
})

test_that("creatives share breakdown reads the provider's period pairs", {
  local_api(function(path, q, req) {
    u <- ad_unit("u1", n = 1)
    u$breakdown$date <- list(
      list(list("2026-09-01T00:00:00Z", "2026-09-06T00:00:00Z"), 1),
      list(list("2026-09-07T00:00:00Z", "2026-09-13T00:00:00Z"), 0.234)
    )
    list(count = 1, ad_units = list(u))
  })
  out <- st_creatives("6504948123", "2026-09-01", "2026-09-30", os = "ios", networks = "Youtube", details = TRUE)
  expect_equal(out$share_breakdown[[1]], tibble::tibble(
    date = as.Date(c("2026-09-01", "2026-09-07")), date_to = as.Date(c("2026-09-06", "2026-09-13")), share = c(1, 0.234)
  ))
})

test_that("creatives retrieve every page up to the ad unit limit", {
  calls <- local_api(function(path, q, req) {
    size <- as.integer(q$limit)
    page <- as.integer(q$page)
    n <- max(0L, min(size, 110L - (page - 1L) * size))
    list(count = 110, ad_units = lapply(seq_len(n), function(i) ad_unit(paste0("p", page, "u", i), n = 1)))
  })
  out <- st_creatives("6504948123", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", limit = 30)
  expect_length(calls$requests, 1L)
  expect_equal(httr2::url_parse(calls$requests[[1]]$url)$query$limit, "50")
  expect_equal(nrow(out), 30L)
  all <- st_creatives("6504948123", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", limit = 500)
  expect_length(calls$requests, 3L)
  expect_equal(nrow(all), 110L)
  expect_equal(httr2::url_parse(calls$requests[[3]]$url)$query[c("limit", "page")], list(limit = "100", page = "2"))
  local_api(function(path, q, req) list(count = 500, ad_units = lapply(1:100, function(i) ad_unit(paste0("u", i), n = 1))))
  expect_error(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", limit = 300), "repeated a page")
})

test_that("creatives validate inputs before any request", {
  calls <- local_api(function(path, q, req) stop("unexpected request"))
  expect_error(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios"), "networks` is required")
  expect_error(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios", countries = "WW", networks = "Youtube"), "no worldwide scope")
  expect_error(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", ad_types = "gif"), "ad_types")
  expect_error(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", aspect_ratios = "3:1"), "aspect_ratios")
  expect_error(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", limit = 0), "limit")
  empty <- st_creatives(empty_apps(), "2026-05-01", "2026-10-31", networks = "Youtube")
  expect_equal(nrow(empty), 0L)
  expect_named(empty, names(.st_creative_ptype()))
  expect_length(calls$requests, 0L)
})

test_that("creatives surface provider validation titles without the token", {
  secret <- "do-not-expose-secret"
  local_api(function(path, q, req) {
    if (identical(q$app_ids, "2")) return(httr2::response(401L, body = charToRaw(paste0('{"errors":[{"title":"bad ', secret, '"}]}'))))
    body <- paste0('{"errors":[{"title":"Invalid network Facebook for ', secret, ' at /v1?auth_token=', secret, '&x=1. Possible values are: Admob, Youtube."}]}')
    httr2::response(422L, body = charToRaw(body))
  })
  err <- tryCatch(st_creatives("1", "2026-05-01", "2026-10-31", os = "ios", networks = "Facebook", auth_token = secret), error = identity)
  while (!inherits(err, "sensortower_error") && !is.null(err$parent)) err <- err$parent
  expect_s3_class(err, "st_http_error")
  expect_equal(err$status, 422L)
  expect_match(conditionMessage(err), "HTTP 422): Invalid network Facebook", fixed = TRUE)
  expect_match(conditionMessage(err), "Possible values are: Admob, Youtube")
  expect_false(grepl(secret, paste(capture.output(str(err)), collapse = "\n"), fixed = TRUE))
  hidden <- tryCatch(st_creatives("2", "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", auth_token = secret), error = identity)
  expect_false(grepl("bad", conditionMessage(hidden)))
  expect_warning(out <- st_creatives(c("1", "2"), "2026-05-01", "2026-10-31", os = "ios", networks = "Youtube", errors = "partial", auth_token = secret), class = "st_partial_warning")
  expect_equal(out$status, c("error", "error"))
  expect_equal(out$countries, c("US", "US"))
  expect_false(any(grepl(secret, out$error, fixed = TRUE)))
})

test_that("unified creatives keep unified IDs", {
  local_api(function(path, q, req) {
    expect_equal(path, "/v1/unified/ad_intel/creatives")
    list(count = 1, ad_units = list(ad_unit("u1", app_id = "578c96820211a6b097000054", n = 1)))
  })
  out <- st_creatives("578c96820211a6b097000054", "2026-05-01", "2026-10-31", os = "unified", networks = c("Facebook", "Instagram"))
  expect_equal(out$app_id, "578c96820211a6b097000054")
  expect_equal(out$os, "unified")
  local_api(function(path, q, req) list(count = 1, ad_units = list(ad_unit("u1", app_id = "other", n = 1))))
  expect_error(st_creatives("a", "2026-05-01", "2026-10-31", os = "unified", networks = "Facebook"), "unrequested ID")
})

test_that("share of voice returns a long fraction series per network", {
  calls <- local_api(function(path, q, req) {
    expect_equal(path, "/v1/ios/ad_intel/network_analysis")
    expect_equal(q$app_ids, "1010962391")
    expect_equal(q$period, "week")
    expect_equal(q$countries, "US")
    expect_null(q$networks)
    list(
      list(app_id = 1010962391, country = "US", network = "Admob", date = "2026-05-04", sov = 0.04),
      list(app_id = 1010962391, country = "US", network = "Unity", date = "2026-05-04", sov = 0)
    )
  })
  out <- st_ad_sov(tibble::tibble(app_id = "1010962391", os = "ios", game = "Design Home"), "2026-05-01", "2026-05-31", countries = "US", granularity = "weekly")
  expect_equal(out$value, c(0.04, 0))
  expect_equal(out$network, c("Admob", "Unity"))
  expect_equal(unique(out$metric), "sov")
  expect_equal(unique(out$unit), "fraction")
  expect_equal(unique(out$period), "week")
  expect_equal(unique(out$game), "Design Home")
  expect_equal(out$date[1], as.Date("2026-05-04"))
  local_api(function(path, q, req) {
    expect_null(q$countries)
    expect_equal(q$networks, "Admob")
    list()
  })
  empty <- st_ad_sov("1010962391", "2026-05-01", "2026-05-31", os = "ios", networks = "Admob")
  expect_equal(nrow(empty), 0L)
  expect_true("network" %in% names(empty))
  expect_error(st_ad_sov("1", "2026-05-01", "2026-05-31", os = "ios", countries = "WW"), "no worldwide scope")
  expect_error(st_ad_sov("1", "2026-05-01", "2026-05-31", os = "ios", granularity = "quarterly"), "granularity")
  expect_equal(nrow(st_ad_sov(empty_apps(), "2026-05-01", "2026-05-31")), 0L)
})

test_that("top creatives rank ad units by provider order and page by count", {
  calls <- local_api(function(path, q, req) {
    expect_equal(path, "/v1/ios/ad_intel/creatives/top")
    expect_equal(q$date, "2026-10-01")
    expect_equal(q$period, "quarter")
    expect_equal(q$category, "6014")
    expect_equal(q$country, "US")
    expect_equal(q$network, "Youtube")
    expect_equal(q$ad_types, "video")
    expect_equal(q$limit, "250")
    n <- if (q$page == "1") 250 else 50
    units <- lapply(seq_len(n), function(i) {
      ad_unit(paste0(q$page, "u", i), n = if (i == 1) 2 else 1, app_info = list(name = "Game", publisher_name = "Pub"))
    })
    list(count = 300, ad_units = units)
  })
  out <- st_top_creatives("2026-10-01", 6014, "Youtube", os = "ios", ad_types = "video", granularity = "quarterly", limit = 1000)
  expect_length(calls$requests, 2L)
  expect_equal(length(unique(out$ad_unit_id)), 300L)
  expect_equal(out$rank[1:3], c(1L, 1L, 2L))
  expect_equal(max(out$rank), 300L)
  expect_equal(unique(out$app_name), "Game")
  expect_equal(unique(out$countries), "US")
  expect_equal(unique(out$period), "quarter")
  expect_equal(unique(out$date), as.Date("2026-10-01"))
  expect_error(st_top_creatives("2026-10-01", 6014, "Youtube", countries = "WW"), "no worldwide scope")
})

test_that("top advertisers convert percentage share of voice to fractions", {
  calls <- local_api(function(path, q, req) {
    expect_equal(path, "/v1/unified/ad_intel/top_apps")
    expect_equal(q$role, "publishers")
    expect_equal(q$network, "Apple Search Ads")
    expect_equal(q$period, "month")
    expect_equal(q$custom_fields_filter_id, "0123456789abcdef01234567")
    expect_equal(q$limit, "250")
    if (q$page == "2") return(list(apps = list(list(app_id = "c", name = "C", publisher_id = 7, publisher_name = "P", sov = 1, prev_sov = NULL)), pages = 2, max = 10))
    apps <- lapply(1:250, function(i) list(app_id = paste0("a", i), name = "A", publisher_id = 6504948123, publisher_name = "P", sov = 10 - i / 100, prev_sov = 5, custom_tags = list(x = "y")))
    list(apps = apps, pages = 2, max = 10)
  })
  out <- st_ad_top_apps("2026-10-01", 6014, "Apple Search Ads", role = "publishers", limit = 300, filter = "0123456789abcdef01234567")
  expect_length(calls$requests, 2L)
  expect_equal(nrow(out), 251L)
  expect_equal(out$rank, 1:251)
  expect_equal(out$sov[1], 0.0999)
  expect_equal(out$prev_sov[c(1, 251)], c(0.05, NA))
  expect_equal(out$publisher_id[1], "6504948123")
  expect_equal(unique(out$unit), "fraction")
  expect_equal(unique(out$role), "publishers")
  expect_false("custom_tags" %in% names(out))
  expect_error(st_ad_top_apps("2026-10-01", 6014, "Youtube", countries = "WW"), "no worldwide scope")
  expect_error(st_ad_top_apps("2026-10-01", 6014, "Youtube", granularity = "daily"), "granularity")
})

test_that("creative downloads name files by ID and type, skip existing files and never send the token", {
  dir <- withr::local_tempdir()
  fetched <- character()
  local_mocked_bindings(.st_fetch_asset = function(url, path) {
    fetched <<- c(fetched, url)
    if (grepl("fail", url)) stop("network down")
    writeBin(charToRaw("bytes"), path)
    if (grepl("mp4", url)) "video/mp4" else if (grepl("noext|webm", url)) NA_character_ else "image/jpeg; charset=binary"
  })
  data <- tibble::tibble(
    creative_id = c("c1", "c1", "c2", "c3", "../x", "c4"),
    thumb_url = c("https://a/t1", "https://a/t1", "https://a/fail", NA, "https://a/t5", "https://a/noext"),
    creative_url = c("https://a/v1.mp4", "https://a/v1.mp4", NA, NA, NA, "https://a/clip.webm?sig=1")
  )
  expect_warning(out <- st_creative_download(data, dir, assets = c("thumb", "media")), class = "st_download_warning")
  expect_equal(out$thumb_status, c("downloaded", "downloaded", "error", "no_url", "invalid", "downloaded"))
  expect_equal(basename(out$thumb_path[c(1, 6)]), c("c1_thumb.jpg", "c4_thumb.bin"))
  expect_true(is.na(out$thumb_path[3]))
  expect_equal(basename(out$media_path[c(1, 6)]), c("c1_media.mp4", "c4_media.webm"))
  expect_equal(sum(fetched == "https://a/t1"), 1L)
  expect_false(any(grepl("auth_token", fetched)))
  expect_false(any(grepl("\\.part$", list.files(dir, all.files = TRUE))))
  n <- length(fetched)
  again <- st_creative_download(data[1, ], dir)
  expect_equal(again$thumb_status, "exists")
  expect_length(fetched, n)
  st_creative_download(data[1, ], dir, overwrite = TRUE)
  expect_length(fetched, n + 1L)
  expect_error(st_creative_download(data["creative_id"], dir), "thumb_url")
  expect_equal(nrow(st_creative_download(data[0, ], dir)), 0L)
})

test_that("asset requests carry no credential", {
  withr::local_envvar(SENSORTOWER_AUTH_TOKEN = "test-token")
  seen <- NULL
  local_mocked_bindings(req_perform = function(req, path = NULL, ...) {
    seen <<- req
    writeBin(raw(1), path)
    httr2::response(200L, headers = list(`content-type` = "image/png"))
  }, .package = "httr2")
  expect_equal(.st_fetch_asset("https://assets.example/t.png", withr::local_tempfile()), "image/png")
  expect_equal(seen$url, "https://assets.example/t.png")
  expect_false(grepl("test-token", paste(capture.output(str(unclass(seen))), collapse = "\n"), fixed = TRUE))
})
