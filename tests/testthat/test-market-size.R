market_row <- function(id = "games", revenue = 12300, downloads = 0, rpd = 125, date = "2026-01-01") {
  list(
    app_game_category = id, date = date, est_mobile_revenue = revenue,
    est_mobile_downloads = downloads, est_mobile_rpd = rpd
  )
}
market_call <- function(...) st_market_size("2026-01-01", "2026-01-31", ...)

test_that("market size requests facets and normalizes values", {
  calls <- local_api(function(path, q, req) {
    expect_equal(path, "/v1/facets/metrics")
    expect_equal(q$bundle, "mobile_store_estimates")
    expect_equal(q$breakdown, "app_game_category,date")
    expect_equal(q$date_granularity, "month")
    expect_equal(q$devices, "iphone,ipad,android")
    expect_null(q$regions)
    list(data = list(market_row(), market_row(id = 42, revenue = NULL)))
  })
  out <- market_call(metrics = c("revenue", "downloads", "rpd"))
  expect_length(calls$requests, 1L)
  expect_true(is.character(out$app_game_category))
  expect_setequal(out$app_game_category, c("games", "42"))
  expect_s3_class(out$date, "Date")
  expect_true(all(out$country == "WW"))
  expect_true(all(out$devices == "iphone,ipad,android"))
  expect_true(all(out$period == "month" & out$source == "market_size"))
  expect_equal(out$value[out$app_game_category == "games" & out$metric == "revenue"], 123)
  expect_equal(out$value[out$app_game_category == "games" & out$metric == "rpd"], 1.25)
  expect_equal(out$value[out$app_game_category == "games" & out$metric == "downloads"], 0)
  expect_true(is.na(out$value[out$app_game_category == "42" & out$metric == "revenue"]))
  expect_setequal(out$unit, c("USD", "downloads", "USD_per_download"))
})

test_that("countries are requested separately and filters and devices are routed", {
  calls <- local_api(function(path, q, req) {
    expect_equal(path, "/v1/facets/metrics")
    expect_equal(q$app_game_categories, "1,2")
    expect_equal(q$app_primary_categories, "10,20")
    expect_equal(q$devices, "iphone,android")
    expect_equal(q$date_granularity, "day")
    list(data = list(market_row(id = 1)))
  })
  out <- market_call(
    countries = c("US", "GB"), categories = c("10", "20"),
    game_categories = c("1", "2"), devices = c("iphone", "android"),
    granularity = "daily", metrics = "revenue", revenue_unit = "cents"
  )
  expect_length(calls$requests, 2L)
  expect_setequal(vapply(calls$requests, function(x) httr2::url_parse(x$url)$query$regions, character(1)), c("US", "GB"))
  expect_setequal(out$country, c("US", "GB"))
  expect_true(all(out$value == 12300 & out$unit == "USD_cents" & out$period == "day"))
})

test_that("wide shape preserves missing values and restricted metrics", {
  local_api(function(...) list(data = list(market_row(revenue = NULL))))
  out <- market_call(metrics = c("revenue", "downloads", "rpd"), shape = "wide", revenue_unit = "cents")
  expect_true(is.na(out$revenue))
  expect_equal(out$downloads, 0)
  expect_equal(out$rpd, 125)
  restricted <- market_call(metrics = "rpd")
  expect_equal(restricted$unit, "USD_per_download")
  expect_equal(restricted$value, 1.25)
})

test_that("duplicate rows deduplicate but conflicting values fail", {
  local_api(function(...) list(data = list(market_row(), market_row())))
  expect_equal(nrow(market_call()), 2L)
  local_api(function(...) list(data = list(market_row(), market_row(revenue = 999))))
  expect_error(market_call(), class = "st_schema_error")
})

test_that("empty and unfiltered blank category results retain schema", {
  local_api(function(...) list(data = list()))
  out <- market_call()
  expect_equal(nrow(out), 0L)
  expect_true(all(c("app_game_category", "country", "devices", "date", "metric", "value", "unit", "period", "source") %in% names(out)))
  expect_s3_class(out$date, "Date")
  expect_true(all(c("revenue", "downloads") %in% names(market_call(shape = "wide"))))
  local_api(function(...) list(data = list(market_row(id = NULL), market_row(id = "", date = "2026-01-02"))))
  out <- market_call(granularity = "daily")
  expect_equal(nrow(out), 4L)
  expect_true(all(is.na(out$app_game_category)))
})

test_that("invalid arguments fail before any request", {
  calls <- local_api(function(...) stop("unexpected request"))
  expect_error(market_call(breakdown = c("app_game_category", "region")))
  expect_error(market_call(breakdown = "invalid"))
  expect_error(market_call(countries = c("WW", "US")))
  expect_error(market_call(devices = "desktop"))
  expect_error(market_call(game_categories = list(1, 2)))
  expect_error(market_call(categories = c("1", "")), class = "st_input_error")
  expect_error(market_call(game_categories = c(1, 2)), class = "st_input_error")
  expect_error(market_call(game_categories = "1,2"), class = "st_input_error")
  expect_error(market_call(metrics = "invalid"))
  expect_error(st_market_size("2026-02-01", "2026-01-01"))
  expect_error(st_market_size("not-a-date", "2026-01-01"))
  expect_length(calls$requests, 0L)
})

test_that("malformed responses and unexpected filtered keys fail", {
  local_api(function(...) list(data = list(market_row(id = "other"))))
  expect_error(market_call(game_categories = "1"), class = "st_schema_error")
  local_api(function(...) list(data = list(list(date = "2026-01-01", est_mobile_revenue = 1))))
  expect_error(market_call(), class = "st_schema_error")
  local_api(function(...) list(data = list(market_row(date = "bad"))))
  expect_error(market_call(), class = "st_schema_error")
  local_api(function(...) list(data = list(market_row(revenue = "bad"))))
  expect_error(market_call(), class = "st_schema_error")
})

test_that("usage filters by OS and preserves native time fields", {
  local_api(function(path, q, req) {
    expect_equal(path, "/v1/facets/metrics")
    expect_equal(q$bundle, "mobile_usage_estimates")
    expect_equal(q$os, "android")
    expect_null(q$devices)
    expect_equal(q$breakdown, "game_genre,date")
    expect_equal(q$regions, "US")
    list(data = list(list(
      game_genre = "Puzzle", date = "2026-01-01",
      est_mobile_time_spent = 3.5, est_mobile_total_time_spent = 45
    )))
  })
  out <- st_market_usage("2026-01-01", "2026-01-31", "android",
    breakdown = "game_genre", countries = "US", shape = "wide"
  )
  expect_equal(out$os, "android")
  expect_equal(out$game_genre, "Puzzle")
  expect_equal(out$time_spent, 3.5)
  expect_equal(out$total_time_spent, 45)
  expect_equal(out$time_spent_unit, "provider_native")
  expect_error(st_market_usage("2026-01-01", "2026-01-31", "unified"), class = "st_input_error")
  expect_error(st_market_usage("2026-01-01", "2026-01-31", "ios", breakdown = "device"), class = "st_input_error")
})

test_that("region rows retain the returned country and cover multiple regions in one request", {
  calls <- local_api(function(path, q, req) {
    expect_equal(q$regions, "GB,CA")
    expect_equal(q$breakdown, "region,date")
    list(data = lapply(c("GB", "CA"), function(code) {
      list(region = code, date = "2026-01-01", est_mobile_downloads = 10)
    }))
  })
  out <- market_call(breakdown = "region", countries = c("GB", "CA"), metrics = "downloads")
  expect_length(calls$requests, 1L)
  expect_equal(out$country, c("CA", "GB"))
  expect_equal(out$value, c(10, 10))
})

test_that("native periods keep only requested starts and device labels", {
  local_api(function(path, q, req) {
    expect_equal(q$date_granularity, "week")
    list(data = lapply(c("2025-12-29", "2026-01-05"), function(day) {
      list(device = "iphone", date = day, est_mobile_downloads = 1)
    }))
  })
  out <- market_call(breakdown = "device", granularity = "weekly", metrics = "downloads")
  expect_equal(out$date, as.Date("2026-01-05"))
  expect_equal(out$device, "iphone")
  expect_equal(out$period, "week")
  expect_error(market_call(
    breakdown = "device", devices = "ipad", granularity = "weekly",
    metrics = "downloads"
  ), class = "st_schema_error")
})

test_that("a full series is never truncated or requested twice", {
  calls <- local_api(function(path, q, req) {
    expect_null(q$limit)
    expect_null(q$offset)
    expect_equal(q$date_granularity, "quarter")
    list(data = lapply(seq_len(275), function(i) {
      list(game_sub_genre = paste("Group", i), date = "2026-01-01", est_mobile_revenue = i)
    }))
  })
  out <- market_call(breakdown = "game_sub_genre", granularity = "quarterly", metrics = "revenue")
  expect_length(calls$requests, 1L)
  expect_equal(nrow(out), 275L)
  expect_equal(sum(out$value), sum(seq_len(275)) / 100)
})

test_that("unknown groups survive explicit filters without taking a requested ID", {
  local_api(function(...) list(data = list(market_row(id = "7012"), market_row(id = NULL))))
  out <- market_call(game_categories = "7012", metrics = "downloads")
  expect_identical(out$app_game_category, c("7012", NA_character_))
})

test_that("nested and boolean values cannot become market observations", {
  for (field in c("app_game_category", "date", "est_mobile_downloads")) {
    row <- market_row()
    row[[field]] <- list(list(key = "nested"))
    local_api(function(...) list(data = list(row)))
    expect_error(market_call(), class = "st_schema_error")
  }
  local_api(function(...) list(data = list(market_row(revenue = TRUE))))
  expect_error(market_call(), class = "st_schema_error")
})

test_that("primary store IDs are checked and undated observations fail", {
  row <- list(
    app_primary_category = "6014", date = "2026-01-01",
    est_mobile_downloads = 100, est_mobile_revenue = 500
  )
  local_api(function(...) list(data = list(row)))
  query <- function(ids) market_call(breakdown = "app_primary_category", categories = ids)
  expect_identical(unique(query("6014")$app_primary_category), "6014")
  expect_error(query("game"), class = "st_schema_error")
  row$date <- NA_character_
  expect_error(query("6014"), "missing date", class = "st_schema_error")
})
