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
