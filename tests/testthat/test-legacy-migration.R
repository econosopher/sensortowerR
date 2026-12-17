test_that("legacy market endpoints report 404 with migration guidance and no fallback", {
  token <- "test-legacy-secret"
  calls <- local_api(function(...) httr2::response(404L, body = charToRaw(token)))
  helpers <- list(games_breakdown = st_market_metrics, store_summary = st_store_metrics)

  for (endpoint in names(helpers)) {
    err <- tryCatch(
      helpers[[endpoint]]("6014", "ios", "2026-01-01", "2026-01-31", auth_token = token),
      error = identity
    )
    expect_s3_class(err, "st_http_error")
    expect_identical(err$status, 404L)
    expect_match(conditionMessage(err), paste0("ios/", endpoint, " failed (HTTP 404)"), fixed = TRUE)
    expect_match(conditionMessage(err), "Use st_market_size()", fixed = TRUE)
    expect_match(conditionMessage(err), "establish a new baseline", fixed = TRUE)
    expect_false(grepl(token, paste(capture.output(str(err)), collapse = "\n"), fixed = TRUE))
  }
  expect_length(calls$requests, 2L)
})

test_that("request errors from httr2 retain targeted guidance for 404 only", {
  withr::local_envvar(SENSORTOWER_AUTH_TOKEN = "test-token")
  status <- 403L
  testthat::local_mocked_bindings(
    req_perform1 = function(...) httr2::response(status, body = charToRaw("[]")),
    .package = "httr2"
  )
  run <- function() st_store_metrics("6014", "ios", "2026-01-01", "2026-01-31")
  err <- tryCatch(run(), error = identity)
  expect_s3_class(err, "st_http_error")
  expect_identical(err$status, 403L)
  expect_identical(conditionMessage(err), "Request to ios/store_summary failed (HTTP 403).")

  status <- 404L
  err <- tryCatch(run(), error = identity)
  expect_s3_class(err, "st_http_error")
  expect_identical(err$status, 404L)
  expect_match(conditionMessage(err), "Use st_market_size()", fixed = TRUE)
})

test_that("legacy retention preserves 404 guidance in abort and partial modes", {
  calls <- local_api(function(path, q, req) {
    if (path == "/v1/ios/usage/retention") {
      return(httr2::response(404L, body = charToRaw("[]")))
    }
    expect_identical(path, "/v1/facets/metrics")
    expect_identical(q$facets, "retention")
    list(data = list(list(app_id = "1", date = "2026-01-01", est_retention_d1 = 0.7)))
  })
  run <- function(...) st_retention("1", "2026-01-01", "2026-01-31", os = "ios", ...)
  err <- expect_error(run(method = "legacy"), class = "st_http_error")
  while (!inherits(err, "st_http_error") && !is.null(err$parent)) err <- err$parent
  expect_identical(err$status, 404L)
  expect_match(conditionMessage(err), "ios/usage/retention failed (HTTP 404)", fixed = TRUE)
  expect_match(conditionMessage(err), 'Use st_retention(method = "facets")', fixed = TRUE)

  expect_warning(out <- run(method = "legacy", errors = "partial"), class = "st_partial_warning")
  expect_identical(out$status, "error")
  expect_match(out$error, 'Use st_retention(method = "facets")', fixed = TRUE)
  expect_length(calls$requests, 2L)

  expect_identical(run()$value, 0.7)
  expect_length(calls$requests, 3L)
})
