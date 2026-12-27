# Test-only shim to serve immutable e-kotov/osrm-binaries archives from a
# mirror release (ci-fixtures) during osrm.backend CI runs so repeated CI
# checks do not inflate e-kotov/osrm-binaries download counters.
#
# Inactive unless OSRM_CI_ARCHIVE_MIRROR_REPO and OSRM_CI_ARCHIVE_MIRROR_TAG
# are both set in the environment (never active on CRAN or local user runs).

ci_parse_osrm_binaries_url <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url)) {
    return(NULL)
  }
  pattern <- "^https://github\\.com/e-kotov/osrm-binaries/releases/download/([^/]+)/([^/?#]+)$"
  m <- regexec(pattern, url)
  parts <- regmatches(url, m)[[1]]
  if (length(parts) != 3L) {
    return(NULL)
  }
  list(tag = parts[[2]], asset = parts[[3]])
}

ci_build_archive_shim <- function(
  orig_download,
  mirror_repo,
  mirror_tag,
  live_canary_latest = FALSE,
  allow_fallback = TRUE,
  latest_version_fn = NULL,
  latest_version_max_tries = 3L,
  latest_version_retry_delay = 1,
  cache_dir = file.path(tempdir(), "osrm_ci_archive_cache"),
  state = new.env(parent = emptyenv())
) {
  if (is.null(state$canary_done)) {
    state$canary_done <- character()
  }
  if (is.null(state$latest_tag)) {
    state$latest_tag <- NULL
  }

  lookup_default_latest_tag <- function() {
    old <- options(osrm.backend.repository = "e-kotov/osrm-binaries")
    on.exit(options(old), add = TRUE)
    versions <- osrm_check_available_versions(prereleases = FALSE)
    if (length(versions) > 0L) versions[[1L]] else ""
  }

  resolve_latest_tag <- function() {
    if (is.character(state$latest_tag) && length(state$latest_tag) == 1L && nzchar(state$latest_tag)) {
      return(state$latest_tag)
    }
    max_attempts <- max(1L, as.integer(latest_version_max_tries))
    last_err <- "no stable release versions returned"
    for (attempt in seq_len(max_attempts)) {
      tag <- tryCatch(
        {
          if (is.function(latest_version_fn)) {
            latest_version_fn()
          } else {
            lookup_default_latest_tag()
          }
        },
        error = function(e) {
          last_err <<- conditionMessage(e)
          ""
        }
      )
      if (is.character(tag) && length(tag) == 1L && !is.na(tag) && nzchar(trimws(tag))) {
        state$latest_tag <- trimws(tag)
        return(state$latest_tag)
      }
      if (attempt < max_attempts && is.numeric(latest_version_retry_delay) && latest_version_retry_delay > 0) {
        Sys.sleep(latest_version_retry_delay * attempt)
      }
    }
    stop(
      sprintf(
        "[osrm-ci-fixture] live canary enabled, but failed to resolve latest release tag after %d attempt(s): %s",
        max_attempts,
        last_err
      ),
      call. = FALSE
    )
  }

  function(url, dest_file, max_tries = 3, timeout_seconds = 60) {
    parsed <- ci_parse_osrm_binaries_url(url)
    if (is.null(parsed)) {
      return(orig_download(
        url,
        dest_file,
        max_tries = max_tries,
        timeout_seconds = timeout_seconds
      ))
    }

    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    cache_file <- file.path(cache_dir, parsed$asset)

    # Reuse archive already fetched earlier in this CI job (avoids double downloads
    # between setup-osrm.R, test-live-integration.R, and test-compatibility.R).
    if (file.exists(cache_file) && isTRUE(file.info(cache_file)$size > 0)) {
      message(sprintf("[osrm-ci-fixture] local cache hit: %s", parsed$asset))
      ok <- file.copy(cache_file, dest_file, overwrite = TRUE)
      if (!isTRUE(ok)) {
        stop("Failed to copy cached CI archive to destination.", call. = FALSE)
      }
      return(invisible(dest_file))
    }

    use_live_canary <- FALSE
    if (isTRUE(live_canary_latest)) {
      latest_tag <- resolve_latest_tag()
      use_live_canary <- identical(parsed$tag, latest_tag) &&
        !(parsed$asset %in% state$canary_done)
    }

    part_file <- paste0(cache_file, ".part.", Sys.getpid())
    on.exit(unlink(part_file), add = TRUE)

    if (use_live_canary) {
      message(sprintf("[osrm-ci-fixture] live canary download: %s/%s", parsed$tag, parsed$asset))
      orig_download(
        url,
        part_file,
        max_tries = max_tries,
        timeout_seconds = timeout_seconds
      )
      state$canary_done <- unique(c(state$canary_done, parsed$asset))
    } else {
      fixture_url <- sprintf(
        "https://github.com/%s/releases/download/%s/%s",
        mirror_repo,
        mirror_tag,
        parsed$asset
      )
      mirror_err <- NULL
      fetched_from_fixture <- tryCatch(
        {
          orig_download(
            fixture_url,
            part_file,
            max_tries = max_tries,
            timeout_seconds = timeout_seconds
          )
          message(sprintf("[osrm-ci-fixture] mirror hit (%s@%s): %s", mirror_repo, mirror_tag, parsed$asset))
          TRUE
        },
        error = function(e) {
          mirror_err <<- conditionMessage(e)
          unlink(part_file)
          FALSE
        }
      )
      if (!fetched_from_fixture) {
        if (!isTRUE(allow_fallback)) {
          stop(
            sprintf(
              "[osrm-ci-fixture] mirror download failed for %s (%s) and fallback is disabled",
              parsed$asset,
              mirror_err
            ),
            call. = FALSE
          )
        }
        warning(
          sprintf(
            "[osrm-ci-fixture] mirror fallback to public URL for %s: %s",
            parsed$asset,
            mirror_err
          ),
          call. = FALSE
        )
        orig_download(
          url,
          part_file,
          max_tries = max_tries,
          timeout_seconds = timeout_seconds
        )
      }
    }

    if (!file.rename(part_file, cache_file)) {
      ok_cache <- file.copy(part_file, cache_file, overwrite = TRUE)
      if (!isTRUE(ok_cache)) {
        stop("Failed to populate local CI archive cache.", call. = FALSE)
      }
    }
    ok_dest <- file.copy(cache_file, dest_file, overwrite = TRUE)
    if (!isTRUE(ok_dest)) {
      stop("Failed to copy CI archive to destination.", call. = FALSE)
    }
    invisible(dest_file)
  }
}

install_ci_archive_shim <- function(env = testthat::teardown_env()) {
  mirror_repo <- trimws(Sys.getenv("OSRM_CI_ARCHIVE_MIRROR_REPO", ""))
  mirror_tag <- trimws(Sys.getenv("OSRM_CI_ARCHIVE_MIRROR_TAG", ""))
  if (!nzchar(mirror_repo) || !nzchar(mirror_tag)) {
    return(invisible(FALSE))
  }

  live_canary <- identical(
    tolower(trimws(Sys.getenv("OSRM_CI_LIVE_CANARY_LATEST", "false"))),
    "true"
  )
  allow_fallback <- !identical(
    tolower(trimws(Sys.getenv("OSRM_CI_ARCHIVE_ALLOW_FALLBACK", "true"))),
    "false"
  )
  orig_download <- get("download_archive_file", envir = asNamespace("osrm.backend"))
  shim <- ci_build_archive_shim(
    orig_download = orig_download,
    mirror_repo = mirror_repo,
    mirror_tag = mirror_tag,
    live_canary_latest = live_canary,
    allow_fallback = allow_fallback
  )
  testthat::local_mocked_bindings(
    download_archive_file = shim,
    .package = "osrm.backend",
    .env = env
  )
  invisible(TRUE)
}
