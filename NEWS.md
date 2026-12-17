# sensortowerR 2.2.0

* `st_market_size()` retrieves Market Size revenue, downloads and revenue per
  download through Facets. `st_market_usage()` retrieves time spent by OS.
  Both return ungrouped tibbles in long or wide form.
* `st_store_metrics()` accesses legacy Store Summary. It and
  `st_market_metrics()` now explain how to migrate on HTTP 404. Historical
  coverage can differ, so the package never substitutes Market Size.
  Legacy retention errors also point to the default Facets method.
* `st_app_metadata()` retrieves batches of app records by ID. Mixed field
  types and fields missing from an entire page now survive row binding.
* `st_unified_breakdown()` reports sales or weekly active users by platform.
  Revenue is in USD cents. Missing components stay missing.
* `st_rankings(details = TRUE)` retains source downloads and nested tags for
  unified app sales. The new argument follows `auth_token` to preserve
  positional calls from 2.1.0.
* New `st_app_updates()` returns the version history of iOS and Android apps:
  one row per version with its date and release notes, plus the store page
  changes (screenshots, description, icon, events and more) made while it was
  current.
* New ad intelligence wrappers:
  * `st_creatives()` returns the Creative Gallery for iOS, Android or unified
    apps: one row per creative asset with its ad unit's network, type, formats,
    first and last seen dates and share of voice, retrieving every page up to
    `limit` ad units. `details = TRUE` adds share-by-period, dimension and top
    publisher list-columns. Each share period carries its first and last day
    (`date`, `date_to`); the provider sends them as a pair, which previously
    parsed to missing dates.
  * `st_top_creatives()` ranks the top creatives for a category, network,
    country and week, month or quarter.
  * `st_ad_sov()` returns each app's share of voice by network, country and
    day, week or month.
  * `st_ad_top_apps()` ranks the top advertisers or ad publishers for a
    category, network, country and period. The provider's percentages are
    returned as fractions.
  * `st_creative_download()` saves creative thumbnails, previews or media to
    `<creative_id>_<asset>.<ext>`, skipping files already saved. Asset links
    are public storage URLs, so no token is sent.
* Ad intelligence functions reject `countries = "WW"`. Creatives answer WW
  with no rows rather than a worldwide total; the other ad intelligence
  endpoints were not verified with WW.
* HTTP 422 errors now include the provider's validation message, such as the
  networks valid for the requested platform, with the token removed. Other
  failures still report only the status.

# sensortowerR 2.1.0

* `st_rankings()` gains `tags`, returning requested custom tags (such as
  `"Game Genre"` and `"Game Sub-genre"`) as columns for app sales rankings. One
  unfiltered ranking can then be split by genre locally instead of one filtered
  call per genre.
* New `st_ad_monetization()` returns estimated ad impressions and ad revenue for
  unified apps from 2024 onward, weekly, monthly or quarterly, optionally by ad
  network and/or country. Revenue is converted from cents to USD by default.
* New `st_ad_rankings()` ranks unified apps by ad revenue, ad impressions or
  share of ad impressions, with optional network, category and filter limits.
* Ad monetization coverage is a limited set of countries with no worldwide row.
  The default `countries = "WW"` returns the total over covered regions, labeled
  `covered_regions` rather than `WW`.
* `st_filter_create()` now sends named `custom_fields` as a JSON array of field records.
  A named list was serialized as an object and the API answered HTTP 422, so filters such as
  ``st_filter(custom_fields = list(`Game Sub-genre` = "Card Battler"))`` could not be created.
* Existing functions are otherwise unchanged.

# sensortowerR 2.0.0

* Breaking redesign around eager, data-first tibble pipelines with explicit IDs.
* One metrics function handles sales and DAU/WAU/MAU, retaining native windows.
* Unified sales use the provider's unified endpoint for single and batch calls.
* Missing observations remain missing; failures abort or produce explicit partial statuses.
* Rankings honor measure; store chart positions have a separate function.
* Metadata conversion retains all regional store mappings and input identity.
* Filter construction is local. Creation returns only server-confirmed IDs.
* One httr2 request layer supplies timeouts, bounded read retries and safe errors.
* Cache defaults off, expires and is scoped to credentials.
* Specialist wrappers share data-first conventions; reporting moves to recipes.
* See MIGRATION.md and the audit directory for compatibility and verification.
