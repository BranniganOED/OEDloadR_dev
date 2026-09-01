testthat::test_that("portable filenames are short, deterministic, and collision resistant", {
  long_label <- paste(rep("Very long Oregon geography", 60), collapse = " ")
  first <- OEDloadR:::oed_portable_filename(long_label, key = long_label)
  second <- OEDloadR:::oed_portable_filename(long_label, key = long_label)

  testthat::expect_identical(first, second)
  testthat::expect_lte(nchar(first, type = "bytes"), 120L)
  testthat::expect_false(grepl("[<>:\"/\\\\|?*]", first))
  testthat::expect_false(identical(
    OEDloadR:::oed_portable_filename("a:b"),
    OEDloadR:::oed_portable_filename("a/b")
  ))
})

testthat::test_that("the request user agent does not assume a repository URL", {
  agent <- OEDloadR:::oed_user_agent()

  testthat::expect_match(agent, "^OEDloadR/")
  testthat::expect_match(agent, "qualityinfo\\.org")
  testthat::expect_false(grepl("github\\.com", agent, ignore.case = TRUE))
})

testthat::test_that("portable filenames handle Windows reserved and trailing names", {
  values <- vapply(
    c("CON", "prn.", "AUX ", "LPT1", "ordinary."),
    OEDloadR:::oed_portable_filename,
    character(1)
  )
  stems <- tools::file_path_sans_ext(values)

  testthat::expect_false(any(grepl("^(con|prn|aux|nul|com[1-9]|lpt[1-9])(?:[.]|$)", stems, ignore.case = TRUE)))
  testthat::expect_false(any(grepl("[. ]$", stems)))
})

testthat::test_that("atomic replacement preserves a valid cache on failed validation", {
  destination <- tempfile(fileext = ".txt")
  writeLines("known-good", destination)

  testthat::expect_error(
    OEDloadR:::oed_atomic_replace(
      destination,
      writer = function(path) writeLines("bad-refresh", path),
      validator = function(path) FALSE
    ),
    class = "oed_invalid_download"
  )
  testthat::expect_identical(readLines(destination), "known-good")
})

testthat::test_that("atomic replacement installs validated content and removes debris", {
  directory <- tempfile("atomic-")
  dir.create(directory)
  destination <- file.path(directory, "cache.txt")
  writeLines("old", destination)

  result <- OEDloadR:::oed_atomic_replace(
    destination,
    writer = function(path) writeLines("new", path),
    validator = function(path) identical(readLines(path), "new")
  )

  testthat::expect_identical(result, destination)
  testthat::expect_identical(readLines(destination), "new")
  testthat::expect_identical(setdiff(list.files(directory, all.files = TRUE), c(".", "..")), "cache.txt")
})

testthat::test_that("path locks are released after success and error", {
  destination <- tempfile("locked-cache-")

  result <- OEDloadR:::oed_with_path_lock(destination, "complete")
  testthat::expect_identical(result, "complete")
  testthat::expect_false(dir.exists(paste0(destination, ".lock")))

  testthat::expect_error(
    OEDloadR:::oed_with_path_lock(destination, stop("simulated failure")),
    "simulated failure"
  )
  testthat::expect_false(dir.exists(paste0(destination, ".lock")))
})

testthat::test_that("path locks time out with a typed condition", {
  destination <- tempfile("busy-cache-")
  dir.create(paste0(destination, ".lock"))
  on.exit(unlink(paste0(destination, ".lock"), recursive = TRUE), add = TRUE)

  testthat::expect_error(
    OEDloadR:::oed_with_path_lock(destination, NULL, timeout_seconds = 0),
    class = "oed_cache_lock_timeout"
  )
})

testthat::test_that("stale path locks are recovered", {
  destination <- tempfile("stale-cache-")
  lock_path <- paste0(destination, ".lock")
  dir.create(lock_path)
  Sys.setFileTime(lock_path, Sys.time() - 120)

  result <- OEDloadR:::oed_with_path_lock(
    destination,
    "recovered",
    stale_seconds = 60
  )
  testthat::expect_identical(result, "recovered")
  testthat::expect_false(dir.exists(lock_path))
})

testthat::test_that("failure helper always has a stable shape", {
  empty <- OED_Failures(tibble::tibble(value = 1))
  testthat::expect_identical(
    names(empty),
    c("request_id", "source", "stage", "url", "path", "message", "condition_class")
  )
  testthat::expect_equal(nrow(empty), 0L)
})

testthat::test_that("partial downloads require opt-in and retain structured failures", {
  directory <- tempfile("partial-plan-")
  dir.create(directory)
  plan <- tibble::tibble(
    download_url = c("https://example.org/good.xlsx", "https://example.org/bad.xlsx"),
    destination_path = file.path(directory, c("good.xlsx", "bad.xlsx")),
    download_status = "planned"
  )
  download_one <- function(index) {
    if (index == 2L) stop("simulated transfer failure")
    writeLines("downloaded", plan$destination_path[[index]])
    plan$destination_path[[index]]
  }

  error <- testthat::expect_error(
    OEDloadR:::oed_run_download_plan(
      plan,
      command = "test",
      download_one = download_one,
      allow_partial = FALSE
    ),
    class = "oed_request_failed"
  )
  testthat::expect_s3_class(error$failures, "data.frame")
  testthat::expect_equal(error$failures$stage, "download")

  testthat::expect_warning(
    result <- OEDloadR:::oed_run_download_plan(
      plan,
      command = "test",
      download_one = download_one,
      allow_partial = TRUE
    ),
    class = "oed_partial_result"
  )
  testthat::expect_equal(result$plan$download_status, c("downloaded", "failed"))
  testthat::expect_equal(nrow(result$failures), 1L)
  testthat::expect_identical(names(result$failures), names(OEDloadR:::oed_empty_failures()))
})

testthat::test_that("offline plans accept only complete valid caches", {
  directory <- tempfile("offline-plan-")
  dir.create(directory)
  valid <- file.path(directory, "valid.xlsx")
  file.copy(
    testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx"),
    valid
  )
  plan <- tibble::tibble(
    destination_path = valid,
    download_url = "https://example.org/valid.xlsx",
    download_status = "planned"
  )

  accepted <- OEDloadR:::oed_assert_offline_plan(plan, "test")
  testthat::expect_equal(accepted$download_status, "cached")
  testthat::expect_match(accepted$cache_reason, "explicit offline mode")

  plan$destination_path <- file.path(directory, "missing.xlsx")
  testthat::expect_error(
    OEDloadR:::oed_assert_offline_plan(plan, "test"),
    class = "oed_offline_cache_miss"
  )
})

testthat::test_that("failure normalization fills missing fields and discards extras", {
  failures <- OEDloadR:::oed_normalize_failures(tibble::tibble(
    request_id = 1L,
    message = "failed",
    extra = "discard me"
  ))
  testthat::expect_identical(names(failures), names(OEDloadR:::oed_empty_failures()))
  testthat::expect_equal(failures$request_id, "1")
  testthat::expect_true(is.na(failures$source))
})

testthat::test_that("portable filename validation rejects incomplete inputs", {
  testthat::expect_error(
    OEDloadR:::oed_portable_filename(c("a", "b")),
    class = "oed_invalid_filename"
  )
  testthat::expect_error(
    OEDloadR:::oed_portable_filename("a", key = NA_character_),
    class = "oed_invalid_filename"
  )
  testthat::expect_error(
    OEDloadR:::oed_portable_filename("a", max_bytes = 10L),
    class = "oed_invalid_filename"
  )
  testthat::expect_match(
    OEDloadR:::oed_portable_filename("", extension = "RDS"),
    "[.]rds$"
  )
})

testthat::test_that("xlsx validation and cache status distinguish every state", {
  missing <- tempfile(fileext = ".xlsx")
  invalid <- tempfile(fileext = ".xlsx")
  writeLines("not xlsx", invalid)
  valid <- testthat::test_path("fixtures", "qcew", "qcew_oregon_2025_annual.xlsx")

  testthat::expect_false(OEDloadR:::oed_xlsx_is_valid(missing))
  testthat::expect_false(OEDloadR:::oed_xlsx_is_valid(invalid))
  testthat::expect_true(OEDloadR:::oed_xlsx_is_valid(valid))
  testthat::expect_equal(OEDloadR:::oed_cache_status(missing), "planned")
  testthat::expect_equal(OEDloadR:::oed_cache_status(invalid), "stale")
  testthat::expect_equal(OEDloadR:::oed_cache_status(valid), "cached")
  testthat::expect_equal(OEDloadR:::oed_cache_status(valid, overwrite = TRUE), "stale")
  testthat::expect_equal(
    OEDloadR:::oed_cache_status(valid, rolling = TRUE, max_age_days = -1),
    "stale"
  )
})

testthat::test_that("plans and manifests reject malformed state", {
  testthat::expect_error(
    OEDloadR:::oed_prepare_plan(tibble::tibble(value = 1), "test"),
    class = "oed_invalid_plan"
  )
  plan <- OEDloadR:::oed_prepare_plan(
    tibble::tibble(destination_path = tempfile(), download_url = NA_character_),
    "test"
  )
  testthat::expect_equal(plan$download_status, "planned")
  testthat::expect_true(all(is.na(plan$completed_at)))

  directory <- tempfile("manifest-")
  dir.create(directory)
  testthat::expect_error(
    OEDloadR:::oed_read_manifest(directory, "test"),
    class = "oed_offline_cache_miss"
  )
  corrupt <- OEDloadR:::oed_manifest_path(directory, "test")
  writeLines("corrupt", corrupt)
  testthat::expect_error(
    OEDloadR:::oed_read_manifest(directory, "test"),
    class = "oed_cache_corrupt"
  )
  unlink(corrupt)
  OEDloadR:::oed_write_manifest(plan, directory, "test")
  testthat::expect_equal(nrow(OEDloadR:::oed_read_manifest(directory, "test")), 1L)
})
