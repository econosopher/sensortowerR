# sensortowerR 2.2

Sensor Tower data through ordinary tibble pipelines. Search for apps, retain your
analysis context, and fetch sales and audiences with one function.

```r
library(sensortowerR)
library(dplyr)

st_apps("Clash of Clans", os = "unified") |>
  filter(app_name == "Clash of Clans") |>
  st_app() |>
  st_metrics(
    date_from = "2026-01-01",
    date_to = "2026-03-31",
    countries = c("US", "JP"),
    metrics = c("revenue", "downloads", "mau"),
    granularity = "monthly"
  )
```

Set `SENSORTOWER_AUTH_TOKEN` in your R environment, or supply `auth_token`.
The package never prints tokens. Both `|>` and `%>%` work. Vector inputs require
an explicit platform; tibbles supply their own `app_id` and `os` columns.

```r
st_metrics(c("529479190", "553834731"), os = "ios",
           date_from = "2026-01-01", date_to = "2026-01-31")
```

## Output and measurement

Long output contains `app_id`, `os`, `country`, `date`, `metric`, `value`, `unit`
and `period`. User columns survive row expansion. Colliding input columns get
an `.input` suffix. Results are ungrouped tibbles, including empty results.

Revenue defaults to USD dollars; downloads are counts. `shape = "wide"` provides
one value column per metric with explicit unit and period columns. Missing values
remain `NA`; they are never filled with zero.

`granularity` controls sales. DAU, WAU and MAU retain their native day, week and
month windows. Dates label period starts. Periods starting outside the requested
range are excluded; partial periods are not prorated. Unified and iOS audience
sums are labeled `platform_users` and `device_users`, respectively. They are not
deduplicated people. Audiences are never summed over time.

Use `countries = "WW"` separately from country-specific requests. Unified sales
come directly from the unified endpoint, including regional SKUs. The package
does not infer identities from names or merge related publishers.

## Main functions

| Task | Functions |
|---|---|
| Find apps and publishers | `st_apps()`, `st_publishers()` |
| Metadata and ID mapping | `st_app()`, `st_publisher_apps()` |
| App time series | `st_metrics()` |
| Market Size | `st_market_size()`, `st_market_usage()` |
| Legacy category endpoints | `st_market_metrics()`, `st_store_metrics()` |
| Ranked estimates and store positions | `st_rankings()`, `st_ad_rankings()`, `st_charts()` |
| Specialist data | `st_retention()`, `st_demographics()`, `st_sessions()`, `st_ratings()`, `st_reviews()`, `st_app_tags()`, `st_ad_monetization()`, `st_app_updates()` |
| Ad intelligence | `st_creatives()`, `st_top_creatives()`, `st_ad_sov()`, `st_ad_top_apps()`, `st_creative_download()` |
| Filters and reference data | `st_filter()`, `st_filter_create()`, `st_filter_read()`, `st_fields()`, `st_categories()` |
| Advanced access and utilities | `st_facets()`, `st_parse_url()`, `st_build_url()`, `st_diagnostics()`, `st_cache_info()`, `st_cache_clear()` |

Metadata conversion is explicit: `st_app(data, target_os = "ios")` expands all
mapped iOS SKUs; `target_os = "unified"` uses provider mappings. Conversions retain
`input_app_id` and `input_os`. Demographics, legacy retention, ratings, reviews and
tags require store IDs; convert first when starting with unified IDs. Ad
monetization requires unified IDs. Its coverage is a limited set of countries:
the default total is labeled `covered_regions`, not `WW`.
Ad intelligence functions need explicit countries (WW is rejected) and
network names valid for the platform; an invalid network returns the provider's list.

## Ad revenue

Use unified IDs for ad estimates. This example ranks apps in one country
and returns the top three apps' monthly ad revenue in USD.

```r
top_ads <- st_ad_rankings(
  "ad_revenue", "2026-01-01", "2026-01-31",
  countries = "US", limit = 3
)

top_ads |>
  dplyr::select(app_id, os, rank) |>
  st_ad_monetization(
    date_from = "2026-01-01", date_to = "2026-01-31",
    countries = "US"
  ) |>
  dplyr::filter(metric == "est_ad_monetization_revenue")
```

The default ad total covers the provider's supported regions. Match
countries and dates when comparing it with app store estimates. This
release does not estimate purchases through external web stores.

## Market Size

Use the Facets series for both sides of a comparison. For example, this
query returns separate daily estimates for the iOS and Android Puzzle
categories. Category IDs are character strings.

```r
puzzle <- st_market_size(
  "2026-01-01", "2026-01-31",
  game_categories = c("7012", "game_puzzle"),
  granularity = "daily", shape = "wide"
)

puzzle |>
  dplyr::select(app_game_category, date, revenue, downloads)
```

For the full Games category, use `breakdown = "app_primary_category"`
and `categories = c("6014", "game")`. A genre such as Puzzle in Sensor Tower's
taxonomy can have different coverage from the store's Puzzle category.
Use `breakdown = "game_genre"` or `"game_sub_genre"` for that taxonomy.

`st_market_usage()` keeps time spent in provider units and requires a store
OS. `st_market_size()` accepts device filters for sales and downloads.
Choose one breakdown per request. To measure a category on iPads, set
`devices = "ipad"` and keep the category breakdown.

Sensor Tower [introduced Market Size](https://sensortower.com/blog/platform-updates-summer-2025)
to replace the Store Summary, Game Summary and Game Intelligence reports.
The legacy API routes can return HTTP 404. The package keeps those calls
explicit because historical totals can differ. Rebuild the comparison
periods before switching a report. See the [migration guide](https://github.com/econosopher/sensortowerR/blob/main/MIGRATION.md)
for the full mapping.

## Filters and failures

`st_filter()` constructs a local predicate without network activity.
`st_filter_create()` explicitly creates it on the server. A failed creation
raises an error and never manufactures an ID. AND sends all fields in one
request; OR creates one filter per field and unions matching IDs. Multiple
server writes are therefore possible for an OR filter.

```r
# This call creates server-side filters:
f <- st_filter(genre = "RPG", publisher = "Supercell", combine = "or") |>
  st_filter_create()
st_apps(filter = f)
```

Request and schema failures stop the pipeline by default. `errors = "partial"`
on data-first retrieval functions returns identifiable failure rows with `NA`
values, `status`, `error` and `endpoint`, plus a warning. A successful empty result
is distinct from an error. Sales and audience requests do not silently substitute
one platform's data for a failed combined result.

Caching is off by default. `cache = TRUE` on `st_metrics()` enables a session-only,
credential-scoped cache for 300 seconds (`cache_ttl` changes this). Partial results
and errors are not cached. Use `st_cache_clear()` to clear entries.

## Reports and migration

Portfolio totals, YoY comparisons, charts, formatting and dashboards now use
recipes built from dplyr, ggplot2, scales and gt. See `vignette("recipes")` and
`inst/recipes/reports.R`. See [the migration table](https://github.com/econosopher/sensortowerR/blob/main/MIGRATION.md) for every v1.x export.
Version 2.0.0 was a breaking release; v1.x scripts need migration.

## Verification

Run `Rscript tools/check.R` for offline tests, build and package checks. Run
`SENSORTOWER_RUN_LIVE=true Rscript tools/live-audit.R` separately for bounded
read-only checks. Live results, unavailable entitlements and empty responses are
recorded separately in [the audit directory](https://github.com/econosopher/sensortowerR/tree/main/audit). Filter creation is tested
offline. A successful package check is not a claim that every API entitlement is
available.
