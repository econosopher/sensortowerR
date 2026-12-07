entry <- function(before, after, notes) list(before = before, after = after, version_summary = notes)
event <- function(date, ...) list(paste0(date, "T00:00:00Z"), list(...))
updates_api <- function(path, q, req) {
  info <- list(app_id = 1L)
  if (grepl("version_history", path)) {
    return(list(app_info = info, update_data = list(
      "2025-03-01 00:00:00 UTC" = entry("1.1", "1.2", "Third"),
      "2023-12-01 00:00:00 UTC" = entry("N/A", "1.0", "First"),
      "2025-01-10 00:00:00 UTC" = entry("1.0", "1.1", "Second")
    )))
  }
  list(app_info = info, update_data = list(
    event("2025-04-01", icon = list(before = "a", after = "b")),
    event("2025-02-01", screenshot = list(phone = list(before = list("x"), after = list("y"))), ab_tests = list(before = list(), after = list())),
    event("2025-01-10", description = list(before = "old", after = "new"), version = entry("1.0", "1.1", "Second"), price = list()),
    event("2024-06-01", icon = list(before = "0", after = "a"))
  ))
}

test_that("app updates return one dated row per version with the changes made while it was current", {
  calls <- local_api(updates_api)
  out <- st_app_updates(tibble::tibble(app_id = "1", os = "ios", game = "g"), "2024-01-01", "2025-03-15")
  expect_equal(out$version, c("1.1", "1.2"))
  expect_equal(out$date, as.Date(c("2025-01-10", "2025-03-01")))
  expect_equal(out$release_notes, c("Second", "Third"))
  expect_equal(out$game, c("g", "g"))
  expect_equal(out$changed_fields, c("description,screenshot", NA))
  expect_equal(out$changes[[1]]$date, as.Date(c("2025-01-10", "2025-02-01")))
  expect_equal(nrow(out$changes[[2]]), 0L) # the April icon change is after date_to
  urls <- lapply(calls$requests, function(r) httr2::url_parse(r$url))
  expect_equal(vapply(urls, `[[`, "", "path"), c("/v1/ios/apps/version_history", "/v1/ios/app_update/get_app_update_history"))
  expect_equal(urls[[1]]$query$app_id, "1")
  expect_equal(urls[[1]]$query$country, "US")
  # The look-back must reach date_from.
  expect_gte(as.numeric(urls[[2]]$query$date_limit), as.numeric(Sys.Date() - as.Date("2024-01-01")))
  first <- st_app_updates("1", "2023-01-01", "2023-12-31", os = "ios")
  expect_true(is.na(first$previous_version))
})

test_that("app updates handle unknown apps, empty input, bad scope and failures", {
  local_api(function(...) list(update_data = structure(list(), names = character()), app_info = NULL))
  expect_equal(nrow(st_app_updates("1", "2024-01-01", "2024-02-01", os = "ios")), 0L)
  expect_type(st_app_updates(empty_apps(), "2024-01-01", "2024-02-01")$changes, "list")
  expect_error(st_app_updates("1", "2024-01-01", "2024-02-01", os = "unified"), "store IDs")
  expect_error(st_app_updates("1", "2024-01-01", "2024-02-01", os = "ios", countries = "WW"), "WW")
  local_api(updates_api)
  expect_error(st_app_updates("2", "2024-01-01", "2024-02-01", os = "ios"), "unrequested ID", class = "st_schema_error")
  local_api(function(...) httr2::response(403L, body = charToRaw("[]")))
  expect_error(st_app_updates("1", "2024-01-01", "2024-02-01", os = "ios"), class = "st_http_error")
  expect_warning(out <- st_app_updates("1", "2024-01-01", "2024-02-01", os = "ios", errors = "partial"), class = "st_partial_warning")
  expect_equal(out$app_id, "1")
  expect_equal(out$country, "US")
  expect_equal(out$status, "error")
})
