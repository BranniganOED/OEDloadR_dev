# OEDloadR 0.3.0

- Added `oed_ces()` and `oed_ces_options()` for Current Employment Statistics,
  using the shared request, plan, cache, acquisition, parsing, diagnostics, and
  result contracts.
- Replaced the `OED_*` API with consistently named `oed_*` loaders and removed
  compatibility aliases.
- Added canonical request, source specification, plan, lifecycle transition,
  acquisition, parsing, and result contracts shared by every source.
- Consolidated cache resolution, request limits, manifests, downloads, parse
  failures, diagnostics, Excel validation, filename cleaning, and HTTP retry
  behavior into single implementations.
- Routed local and downloaded workbooks through the same parsing and
  finalization pipeline.
- Standardized result inspection through `oed_plan()`, `oed_diagnostics()`,
  `oed_failures()`, and `oed_source_metadata()`.
- Added GitHub Actions checks for the R/platform matrix, lint, spelling, and
  coverage, with deterministic tests remaining network-free.

# OEDloadR 0.2.0

- Represented the documented October 2025 LAUS source gap with explicit numeric
  `NA` observations across measures and completed monthly date grids so
  ggplot2 and other tidyverse plotting workflows display a real gap rather
  than a zero or a line connecting September directly to November.

## Reliability and contracts

- Made local `Paths` mode obey `PreviewOnly` across every loader and `Read =
  FALSE` for the three generic page loaders. Local plans distinguish cached,
  missing, and invalid workbooks, while parsed results retain diagnostics.
- Corrected Industry Profile provenance that was mislabeled as Business List
  (or missing in local mode).
- Enforced paired LAUS year bounds in every acquisition mode and reject
  incomplete requested frequency or seasonal-adjustment series rather than
  silently returning less data than requested.

- Established the recovered LAUS-capable snapshot as the canonical monorepo source.
- Added deterministic, collision-resistant, Windows-portable cache filenames with bounded components.
- Added validated replacement writes that preserve the previous cache when a refresh fails.
- Serialized replacement writes with bounded, stale-aware per-cache locks so concurrent processes cannot corrupt the same destination.
- Added explicit offline operation, saved request manifests, timeout/retry policy, and network-free warm QCEW reuse.
- Unified all five loader families around `Refresh = "auto"`, `"always"`, or
  `"never"` and `MaxAge`, with dataset-specific freshness defaults and
  `Overwrite = TRUE` retained as a compatibility alias for forced refresh.
- Added a shared cache root configurable through `OEDloadR.data_dir` or
  `OEDLOADR_DATA_DIR`, plus atomic JSON metadata sidecars for every validated
  workbook download.
- Failed refreshes now return the prior validated workbook with a typed
  `oed_stale_cache_used` warning and truthful attempted-network diagnostics.
- Added structured diagnostics, typed conditions, `OED_Failures()`, and explicit `allow_partial` behavior.
- Fixed explicit LAUS URL area-code lookup and conflicting-overlap detection.
- Fixed generic and QCEW request limits so cached work does not consume network budgets.
- Standardized QCEW local and cached outputs, including a `date` column and durable diagnostics.
- Preview plans now report `planned`, `cached`, or `stale`; they no longer claim pending files were downloaded.
- Added regression fixtures and tests for the confirmed defects.
- Added versioned release-family catalog matching and live QCEW portlet ID discovery with a versioned fallback.
- Request user agents now derive the installed package version and use the authoritative QualityInfo URL instead of assuming a repository destination.
- Split the three monolithic source adapters into focused catalog, parser, schema, request, page-loader, and public-API modules without changing their parsed expressions or public contracts.
- Fixed NAICS validation so local Paths and acquired QCEW modes reject the same invalid inputs.
- Added mocked adapter, malformed-input, cache, and guardrail coverage.
- Added locally verified, package-specific lint and spelling policies plus a dedicated CI quality gate for both packages.
- Optimized all-area LAUS parsing to a 2.81-second median while preserving exact output equivalence.
- Switched default all-area LAUS acquisition to QualityInfo's dedicated
  one-workbook endpoint when advertised, reducing four measure requests to
  one. A five-iteration installed benchmark measured 0.71 seconds for the
  one-workbook parse versus 9.89 seconds for the former four-workbook path.
- Excluded future LAUS placeholder months and added a typed error when a
  requested measure has no published observations.
- Rebuilt `OED_IProfile()` and `OED_Businesses()` around the current QualityInfo interactive report endpoints, including live metadata discovery, session-aware workbook downloads, bounded filters, and typed drift failures.
- Added schema-aware Industry Profile and Business List parsers so report prose and first data rows are never mistaken for headers; profile results identify their table family and business results expose clean NAICS fields.
- Corrected `network_downloads_planned` diagnostics so completed requests retain their original network intent.
- Added a bounded, opt-in installed-package live smoke suite for all five source families; the 2026-08-10 release candidate passed every source with zero failed requests.
- Expanded deterministic adapter regressions; measured OEDloadR line coverage is 85.70%.
- Added a stable Industry Employment Projections schema with industry hierarchy, explicit base/projection years, employment levels, change, and percent change; year values are no longer mistaken for column names.
- Fixed all Occupational Wage Information catalog titles and added a stable schema for selected-geography and all-area sheets, SOC hierarchy, employment, hourly percentiles, mean hourly wage, annual mean wage, release years, and relative standard errors.
- Bounded wage header discovery to the published workbook preamble, reducing a 9,670-row local parse from about 21.5 seconds to a 0.69-second median (about 31x faster).
- Added `OED_NAICS_Availability()` as a stable public accessor and made it work consistently for live/cached and local `Paths` QCEW results.
- Fixed multi-sheet Occupations in Demand parsing when a sheet mixes suppressed
  employment values or top-coded wages with ordinary numbers. Published wage
  bounds are numeric and retain a companion `*_qualifier` field.
- Fixed quarterly QCEW workbooks whose published period line places the
  quarter before the year (for example, `1st Quarter 2024`). Invalid or missing
  period metadata now yields a missing date rather than a `charToDate()` error.
- Fixed selected-area `_unadj` LAUS sheets, removed nonpositive rate sentinels,
  and report source calendar gaps through `OED_Diagnostics()` without imputing.
- Removed exact QCEW hierarchy aliases while retaining rows with distinct
  published measures; ownership reconciliation gaps are exposed in diagnostics.
- Occupations in Demand now returns only SOC records and preserves `-s-` in
  per-measure suppression flags. Business List provenance and text are clean.
- Added lifecycle/compatibility and troubleshooting guides plus a locally buildable pkgdown reference site.

## Compatibility

- QCEW `Paths` mode now follows the live-mode metadata policy. Set `KeepDownloadMetadata = TRUE` to retain workbook paths and source download timestamps.
- Cache filenames now include a request hash. Existing unhashed caches are not deleted and can still be supplied through `Paths`.
