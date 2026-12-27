test_that("ci_build_archive_shim redirects osrm-binaries URLs to fixture mirror and caches per job", {
  calls <- character()
  fake_download <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls <<- c(calls, url)
    writeBin(charToRaw(paste0("bytes-from:", url)), dest_file)
    invisible(dest_file)
  }

  cache_dir <- tempfile("ci_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)

  shim <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    live_canary_latest = FALSE,
    cache_dir = cache_dir
  )

  url_old <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.10.0/osrm-v26.10.0-linux-x64-Release.tar.gz"
  dest1 <- tempfile(fileext = ".tar.gz")
  dest2 <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(c(dest1, dest2)), add = TRUE)

  shim(url_old, dest1)
  shim(url_old, dest2)

  # Only one network call, directed to the fixture release; second call served from cache
  expect_equal(
    calls,
    "https://github.com/e-kotov/osrm.backend/releases/download/ci-fixtures/osrm-v26.10.0-linux-x64-Release.tar.gz"
  )
  expect_equal(readLines(dest1, warn = FALSE), readLines(dest2, warn = FALSE))
})

test_that("ci_build_archive_shim passes non-osrm-binaries URLs through untouched", {
  calls <- character()
  fake_download <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls <<- c(calls, url)
    writeBin(charToRaw("official"), dest_file)
    invisible(dest_file)
  }

  cache_dir <- tempfile("ci_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  shim <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    cache_dir = cache_dir
  )

  official_url <- "https://github.com/Project-OSRM/osrm-backend/releases/download/v26.10.0/node_osrm-v26.10.0-8-linux-x64-release.tar.gz"
  dest <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(dest), add = TRUE)

  shim(official_url, dest)
  expect_equal(calls, official_url)
})

test_that("ci_build_archive_shim falls back to live URL when fixture is missing", {
  calls <- character()
  fake_download <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls <<- c(calls, url)
    if (grepl("/ci-fixtures/", url, fixed = TRUE)) {
      stop("HTTP 404 Not Found", call. = FALSE)
    }
    writeBin(charToRaw("live-fallback"), dest_file)
    invisible(dest_file)
  }

  cache_dir <- tempfile("ci_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  shim <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    cache_dir = cache_dir
  )

  url_new <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.12.0/osrm-v26.12.0-linux-x64-Release.tar.gz"
  dest <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(dest), add = TRUE)

  expect_warning(
    shim(url_new, dest),
    "mirror fallback to public URL.*HTTP 404"
  )
  expect_equal(
    calls,
    c(
      "https://github.com/e-kotov/osrm.backend/releases/download/ci-fixtures/osrm-v26.12.0-linux-x64-Release.tar.gz",
      url_new
    )
  )
  expect_equal(readLines(dest, warn = FALSE), "live-fallback")

  # When fallback is disabled, mirror failure aborts instead of hitting public URL
  shim_strict <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    allow_fallback = FALSE,
    cache_dir = tempfile("ci_cache_strict_")
  )
  expect_error(
    shim_strict(url_new, tempfile(fileext = ".tar.gz")),
    "fallback is disabled"
  )
})

test_that("ci_build_archive_shim live canary downloads latest live once and older versions from fixture", {
  calls <- character()
  fake_download <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls <<- c(calls, url)
    writeBin(charToRaw(url), dest_file)
    invisible(dest_file)
  }

  cache_dir <- tempfile("ci_cache_")
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  shim <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    live_canary_latest = TRUE,
    latest_version_fn = function() "v26.11.0",
    cache_dir = cache_dir
  )

  url_latest <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.11.0/osrm-v26.11.0-linux-x64-Release.tar.gz"
  url_older <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.10.0/osrm-v26.10.0-linux-x64-Release.tar.gz"
  d1 <- tempfile(fileext = ".tar.gz")
  d2 <- tempfile(fileext = ".tar.gz")
  d3 <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(c(d1, d2, d3)), add = TRUE)

  shim(url_latest, d1)
  shim(url_latest, d2) # second call served from cache
  shim(url_older, d3)

  expect_equal(
    calls,
    c(
      url_latest,
      "https://github.com/e-kotov/osrm.backend/releases/download/ci-fixtures/osrm-v26.10.0-linux-x64-Release.tar.gz"
    )
  )
})

test_that("ci_build_archive_shim retries canary discovery and fails instead of silently running mirror-only", {
  # 1. Transient failure recovers on retry and still runs live canary for latest version
  calls_retry <- character()
  lookup_attempts <- 0L
  fake_download_retry <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls_retry <<- c(calls_retry, url)
    writeBin(charToRaw(url), dest_file)
    invisible(dest_file)
  }

  cache_retry <- tempfile("ci_cache_retry_")
  d1 <- tempfile(fileext = ".tar.gz")
  d2 <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(c(cache_retry, d1, d2), recursive = TRUE), add = TRUE)

  shim_retry <- ci_build_archive_shim(
    orig_download = fake_download_retry,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    live_canary_latest = TRUE,
    allow_fallback = FALSE,
    latest_version_fn = function() {
      lookup_attempts <<- lookup_attempts + 1L
      if (lookup_attempts == 1L) stop("transient 502", call. = FALSE)
      "v26.11.0"
    },
    latest_version_max_tries = 3L,
    latest_version_retry_delay = 0,
    cache_dir = cache_retry
  )

  url_older <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.10.0/osrm-v26.10.0-linux-x64-Release.tar.gz"
  url_latest <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.11.0/osrm-v26.11.0-linux-x64-Release.tar.gz"

  shim_retry(url_older, d1)
  shim_retry(url_latest, d2)

  expect_equal(lookup_attempts, 2L)
  expect_equal(
    calls_retry,
    c(
      "https://github.com/e-kotov/osrm.backend/releases/download/ci-fixtures/osrm-v26.10.0-linux-x64-Release.tar.gz",
      url_latest
    )
  )

  # 2. Persistent discovery failure aborts explicitly (never silently falls back to mirror-only)
  calls_fail <- character()
  fail_attempts <- 0L
  fake_download_fail <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls_fail <<- c(calls_fail, url)
    writeBin(charToRaw(url), dest_file)
    invisible(dest_file)
  }

  cache_fail <- tempfile("ci_cache_fail_")
  d3 <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(c(cache_fail, d3), recursive = TRUE), add = TRUE)

  shim_fail <- ci_build_archive_shim(
    orig_download = fake_download_fail,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    live_canary_latest = TRUE,
    allow_fallback = FALSE,
    latest_version_fn = function() {
      fail_attempts <<- fail_attempts + 1L
      stop("GitHub API unreachable", call. = FALSE)
    },
    latest_version_max_tries = 2L,
    latest_version_retry_delay = 0,
    cache_dir = cache_fail
  )

  expect_error(
    shim_fail(url_latest, d3),
    "failed to resolve latest release tag.*GitHub API unreachable"
  )
  expect_equal(fail_attempts, 2L)
  expect_equal(calls_fail, character())
  # Failure must not be cached as ""; a subsequent call still attempts discovery and fails
  expect_error(
    shim_fail(url_older, d3),
    "failed to resolve latest release tag"
  )
  expect_equal(fail_attempts, 4L)
  expect_equal(calls_fail, character())
})

test_that("ci_build_archive_shim default canary lookup retries without clobbering caller repository option", {
  old_opt <- options(osrm.backend.repository = "custom/caller-repo")
  on.exit(options(old_opt), add = TRUE)

  seen_repos <- character()
  lookup_attempts <- 0L
  calls <- character()
  fake_download <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    calls <<- c(calls, url)
    writeBin(charToRaw(url), dest_file)
    invisible(dest_file)
  }

  cache_dir <- tempfile("ci_cache_default_lookup_")
  d1 <- tempfile(fileext = ".tar.gz")
  d2 <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(c(cache_dir, d1, d2), recursive = TRUE), add = TRUE)

  testthat::local_mocked_bindings(
    osrm_check_available_versions = function(prereleases = FALSE, ...) {
      lookup_attempts <<- lookup_attempts + 1L
      seen_repos <<- c(seen_repos, getOption("osrm.backend.repository", ""))
      if (lookup_attempts == 1L) stop("transient lookup failure", call. = FALSE)
      c("v26.11.0", "v26.10.0")
    },
    .package = "osrm.backend"
  )

  shim <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    live_canary_latest = TRUE,
    allow_fallback = FALSE,
    latest_version_fn = NULL,
    latest_version_max_tries = 3L,
    latest_version_retry_delay = 0,
    cache_dir = cache_dir
  )

  url_older <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.10.0/osrm-v26.10.0-linux-x64-Release.tar.gz"
  url_latest <- "https://github.com/e-kotov/osrm-binaries/releases/download/v26.11.0/osrm-v26.11.0-linux-x64-Release.tar.gz"

  shim(url_older, d1)
  shim(url_latest, d2)

  expect_equal(lookup_attempts, 2L)
  expect_equal(seen_repos, c("e-kotov/osrm-binaries", "e-kotov/osrm-binaries"))
  expect_equal(getOption("osrm.backend.repository"), "custom/caller-repo")
  expect_equal(
    calls,
    c(
      "https://github.com/e-kotov/osrm.backend/releases/download/ci-fixtures/osrm-v26.10.0-linux-x64-Release.tar.gz",
      url_latest
    )
  )
})

test_that("tampered fixture archive still fails osrm_install checksum verification offline", {
  seen_urls <- character()
  fake_download <- function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    seen_urls <<- c(seen_urls, url)
    writeBin(charToRaw("corrupted-not-a-valid-osrm-archive"), dest_file)
    invisible(dest_file)
  }

  cache_dir <- tempfile("ci_cache_")
  dest_dir <- tempfile("osrm_dest_")
  on.exit(unlink(c(cache_dir, dest_dir), recursive = TRUE), add = TRUE)

  shim <- ci_build_archive_shim(
    orig_download = fake_download,
    mirror_repo = "e-kotov/osrm.backend",
    mirror_tag = "ci-fixtures",
    allow_fallback = FALSE,
    cache_dir = cache_dir
  )

  testthat::local_mocked_bindings(
    get_platform_info = function(...) list(os = "linux", arch = "x64"),
    osrm_check_available_versions = function(...) c("v99.0.0"),
    download_archive_file = shim,
    get_expected_hash = function(version, platform, ...) {
      paste(rep("0", 64), collapse = "")
    },
    .package = "osrm.backend"
  )

  expect_error(
    osrm_install(
      version = "v99.0.0",
      dest_dir = dest_dir,
      path_action = "none",
      quiet = TRUE,
      check_tested = FALSE
    ),
    "SECURITY ERROR.*checksum does not match",
    ignore.case = TRUE
  )
  expect_equal(
    seen_urls,
    "https://github.com/e-kotov/osrm.backend/releases/download/ci-fixtures/osrm-v99.0.0-linux-x64-Release.tar.gz"
  )
})
