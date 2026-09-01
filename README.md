# OEDloadR

OEDloadR turns public [Oregon Employment Department QualityInfo](https://www.qualityinfo.org/) workbooks into dependable analysis tables. It owns discovery, request planning, conservative downloads, caching, offline reuse, validation, source-specific parsing, stable schemas, and structured diagnostics. Visualization belongs in the companion OEDvizR package.

## Quick start

```r
library(OEDloadR)

# Latest statewide annual QCEW
qcew <- OED_QCEW_Table()

# All published areas, seasonally adjusted monthly LAUS, 2000 to latest
laus <- OED_LAUS_Table()

# Discover a static-catalog workbook without guessing its exact title
projections <- OED_Data(
  Category = "industry projections",
  Geographies = "Portland Tri-County"
)
```

The defaults are intentionally useful, but every network operation is inspectable first:

```r
plan <- OED_QCEW_Table(
  Years = 2025,
  Periods = c("Annual", "Q4"),
  Geographies = c("Oregon", "Multnomah County"),
  PreviewOnly = TRUE
)

plan[c("geography", "year", "qcew_period_label", "download_status")]
```

Previewing does not write files or contact a workbook endpoint. Plan states are `planned`, `cached`, or `stale`; completed work becomes `downloaded` or `failed`.

## Local and offline work

All source-specific parsers accept existing workbooks through `Paths`:

```r
qcew <- OED_QCEW_Table(Paths = "Oregon QCEW 2025.xlsx")

laus <- OED_LAUS_Table(
  Paths = c("LAUS SA.xlsx", "LAUS NSA.xlsx"),
  AreaLookup = read.csv("laus_area_lookup.csv")
)
```

Local-file calls follow the same inspect/read contract as acquired data.
`PreviewOnly = TRUE` returns a plan without parsing; its `download_status` is
`cached`, `missing`, or `invalid`. For `OED_Data()`, `OED_IProfile()`, and
`OED_Businesses()`, `Read = FALSE` also returns the plan. Parsed local results
carry the same `OED_Diagnostics()` and `OED_Failures()` interfaces as cached or
live results.

For LAUS, supply both `StartYear` and `EndYear`, or neither. The inclusive
range applies to local, explicit-URL, cached, and live results. A request for
both frequencies or seasonal-adjustment variants fails explicitly if the
provided workbooks do not contain every requested series.

After a successful cached request, repeat it with `Offline = TRUE`. OEDloadR will accept only a matching saved plan and validated workbooks; it will not refresh metadata or silently fall back to the network.

```r
qcew <- OED_QCEW_Table(
  Years = 2025,
  Geographies = "Oregon",
  Offline = TRUE,
  MaxRequests = 0
)
```

Cached files do not consume `MaxDownloads` or `MaxRequests`. All five loader
families use the same cache controls:

```r
# Use a cache when it is fresh; refresh it when its dataset clock expires.
data <- OED_Data(Refresh = "auto", MaxAge = 7)

# Other policies are explicit and predictable.
cached <- OED_Data(Refresh = "never")
fresh  <- OED_Data(Refresh = "always")
```

`Overwrite = TRUE` remains a compatibility alias for `Refresh = "always"`.
When `MaxAge = NULL`, defaults are one day for LAUS, seven days for
current/latest QCEW, 90 days for historical QCEW, and 30 days for general
data, Industry Profiles, and Business Lists.

With `DownloadDir = NULL`, caches live below a shared root. Set it for a
session with `options(OEDloadR.data_dir = "D:/OED data")`, or for a process
with `OEDLOADR_DATA_DIR`. Otherwise OEDloadR uses `OEDloadR data` below the
working directory. Each validated download receives a `.metadata.json`
sidecar containing its source, request context, timestamp, size, and hash.

Refreshes are downloaded to a temporary sibling and validated before
replacement. If a refresh fails, the prior validated workbook is returned
with an `oed_stale_cache_used` warning and an explicit diagnostic state.

## Diagnostics and failure policy

The default is complete-or-error. Opt into partial results only when that tradeoff is acceptable:

```r
result <- OED_QCEW_Table(
  Years = 2025,
  Geographies = c("Oregon", "Multnomah County"),
  allow_partial = TRUE
)

OED_Diagnostics(result)
OED_Failures(result)
OED_NAICS_Availability(result)
```

An allowed partial result always emits a typed warning and carries a complete failures table. Suppressed QCEW values remain `NA`; use `keep_raw_values = TRUE` to retain their published markers beside suppression flags.
When `NAICS` was requested, `OED_NAICS_Availability()` returns one typed row
per geography/code combination; otherwise it returns a stable zero-row table.

For QCEW totals, use the source's published all-ownership topline. Ownership
components are useful analytical breakouts, but are not a reconstruction
recipe for the published topline; source averaging and rounding can produce
small differences. OEDloadR preserves both and reports the comparison rather
than altering either value.

## Discover supported choices

```r
data_catalog <- OED_Data(List = TRUE)  # network-free fallback catalog
qcew_options <- OED_QCEW_Options()    # current live choices
laus_options <- OED_LAUS_Options()    # current live choices
```

See the vignettes for schemas, offline/cache behavior, diagnostics, and performance guidance.
