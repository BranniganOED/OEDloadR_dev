# OEDloadR

OEDloadR discovers, downloads, caches, validates, and standardizes public
[Oregon Employment Department QualityInfo](https://www.qualityinfo.org/)
workbooks. Every source uses the same request, plan, acquisition, parsing, and
result contracts.

## Load data

```r
library(OEDloadR)

qcew <- oed_qcew()
laus <- oed_laus()
ces <- oed_ces(type = "seasonally adjusted")
projections <- oed_data(
  category = "industry projections",
  geographies = "Portland Tri-County"
)
profiles <- oed_industry_profiles(geographies = "Oregon")
businesses <- oed_businesses(geographies = "Oregon")
```

All loaders share these acquisition arguments:

```text
paths, destination, refresh, max_age, max_downloads,
preview, offline, allow_partial, progress, timeout
```

There are no compatibility aliases. `refresh` is one of `"auto"`, `"always"`,
or `"never"`.

## Inspect before downloading

```r
plan <- oed_qcew(
  years = 2025,
  periods = c("Annual", "Q4"),
  geographies = c("Oregon", "Multnomah County"),
  preview = TRUE
)

plan[c("item", "status", "status_reason", "destination_path")]
```

Plan lifecycle states are `planned`, `cached`, `stale`, `downloading`,
`downloaded`, `stale_cache_used`, `download_failed`, `parsing`, `parsed`, and
`parse_failed`. State changes are validated centrally.

## Local and offline work

Local workbooks use the same parser and finalizer as downloaded workbooks:

```r
qcew <- oed_qcew(paths = "Oregon QCEW 2025.xlsx")
laus <- oed_laus(
  paths = c("LAUS SA.xlsx", "LAUS NSA.xlsx"),
  area_lookup = read.csv("laus_area_lookup.csv"),
  years = c(2020, 2025)
)
```

After a connected request has saved a matching plan and validated workbooks,
repeat the same source filters with `offline = TRUE`. Offline requests reject
plans produced for different filters.

## Results and diagnostics

Every parsed result is an ordinary tibble with one `oed` metadata envelope:

```r
oed_plan(qcew)
oed_diagnostics(qcew)
oed_failures(qcew)
oed_source_metadata(qcew)
```

QCEW NAICS availability and reconciliation are returned by
`oed_source_metadata()`. LAUS missing-month information is stored there as
well. Download and parse failures have one stable tabular schema.

## Discover choices

```r
catalog <- oed_catalog()
qcew_options <- oed_qcew_options()
laus_options <- oed_laus_options()
ces_options <- oed_ces_options()
```
