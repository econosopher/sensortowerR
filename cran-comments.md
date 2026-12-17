This updates sensortowerR from 2.1.0 to 2.2.0. The maintainer and MIT
license are unchanged.

The release adds Market Size and usage estimates, store category metrics,
app metadata and version history, platform breakdowns and ad intelligence.
It also improves handling of missing values across pages and explains how
to migrate when a legacy endpoint returns HTTP 404. The new rankings
argument follows all arguments from 2.1.0.

Live retrieval requires a Sensor Tower subscription and API token.
The examples, tests and vignettes run without credentials or calls to
Sensor Tower. The live audit is excluded from the source archive.

I built the source archive with R 4.6.2 on Ubuntu 24.04 arm64 and checked
the same file on all three systems. Each check reported 0 errors, 0
warnings and 0 notes.

* Ubuntu 24.04 arm64, R 4.6.2, R CMD check --as-cran --no-manual
* Ubuntu 24.04 arm64, R-devel (2026-12-15 r91103), R CMD check --as-cran --no-manual
* macOS arm64, R 4.2.2, R CMD check --no-manual

All 631 offline assertions passed. On 2026-12-17 the CRAN index listed
no reverse dependencies, including optional dependencies. The CRAN checks
for version 2.1.0 were OK on all 13 platforms.
