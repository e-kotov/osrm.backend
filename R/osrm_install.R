#' Install OSRM Backend Binaries
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Downloads and installs pre-compiled binaries for the OSRM backend. By
#' default, `osrm_install()` uses the `e-kotov/osrm-binaries` release repository,
#' which publishes immutable backend command-line archives primarily for this R
#' package. The upstream `Project-OSRM/osrm-backend` release repository can still
#' be used with `osrm_binaries_provider = "official"`.
#'
#' The function automatically detects the user's operating system and
#' architecture to download the appropriate files. Validated versions are
#' maintained by the package's live integration tests; see the OSRM live tests
#' workflow and per-OS badges on GitHub Actions for the current validated
#' versions. Other releases available on GitHub can be installed but are not
#' guaranteed to function correctly.
#'
#' @details
#' The function performs the following steps:
#' 1.  Queries the GitHub API to find the specified release of
#'     `e-kotov/osrm-binaries`.
#' 2.  Identifies the correct binary (`.tar.gz` archive) for the user's OS
#'     (Linux, macOS, or Windows) and architecture (x64, arm64).
#' 3.  Downloads the archive to a temporary location.
#' 4.  Extracts the archive and locates the OSRM executables (e.g.,
#'     `osrm-routed`, `osrm-extract`).
#' 5.  Copies these executables to a local directory (defaults to
#'     `file.path(tools::R_user_dir("osrm.backend", which = "cache"), <version>)`).
#' 6.  Downloads the matching Lua profiles from the release tarball and installs
#'     them alongside the binaries.
#' 7.  Optionally modifies the `PATH` environment variable for the current
#'     session or project.
#'
#' \subsection{Binary Providers}{
#' The `osrm_binaries_provider` argument allows choosing between two release sources:
#' \itemize{
#'   \item \strong{`"default"` (e-kotov/osrm-binaries)}: This provider is highly recommended and is the
#'   primary supported path for this R package. It offers standalone, immutable OSRM backend archives
#'   with predictable asset names, bundled runtime libraries where practical, SHA-256 verification,
#'   and no Node.js wrapper artifacts. It also provides native `linux-arm64` and `darwin-arm64`
#'   archives.
#'   \item \strong{`"official"` (Project-OSRM/osrm-backend)}: The upstream releases provided by the core
#'   OSRM team. These releases are intended primarily for upstream OSRM's Node.js distribution and are
#'   packaged as `node_osrm` archives. Their platform coverage and bundled runtime libraries may differ
#'   across OSRM versions, and recent upstream binaries may depend on runtime libraries from newer build
#'   environments. `osrm_install()` keeps compatibility code for this provider, but it is a secondary
#'   path rather than the package's main installation source.
#' }
#' }
#'
#' Power users (including package authors running cross-platform tests) can
#' override the auto-detected platform by setting the R options
#' `osrm.backend.override_os` and `osrm.backend.override_arch` (e.g.,
#' `options(osrm.backend.override_os = "linux", osrm.backend.override_arch = "arm64")`)
#' before calling `osrm_install()`. Overrides allow requesting binaries for any
#' OS and CPU combination that exists on the GitHub releases.
#'
#' @param version A string specifying the OSRM version tag to install.
#'   Defaults to `"latest"`. Use `"latest"` to automatically find the most
#'   recent stable version (internally calls [osrm_check_latest_version()]).
#'   Versions published in `e-kotov/osrm-binaries` and validated by this package
#'   are installed without warnings; other available versions are still attempted
#'   with a warning.
#' @param osrm_binaries_provider A string specifying the provider to download binaries from.
#'   Defaults to `"default"`, which pulls from `"e-kotov/osrm-binaries"` and is the primary supported
#'   provider for this package. Set to `"official"` to download upstream binaries from
#'   `"Project-OSRM/osrm-backend"` where available.
#'   Advanced users can override the provider completely by setting the R option
#'   `osrm.backend.custom_repository` to a custom GitHub repository (e.g. `"my-user/my-repo"`).
#' @param dest_dir A string specifying the directory where OSRM binaries should be
#'   installed. If `NULL` (the default), a user-friendly, persistent location is
#'   chosen via `tools::R_user_dir("osrm.backend", which = "cache")`, and the
#'   binaries are installed into a subdirectory named after the OSRM version
#'   (e.g. `.../cache/v26.4.1`).
#' @param force A logical value. If `TRUE`, reinstall OSRM even if it's already
#'   found in `dest_dir`. If `FALSE` (default), the function will stop if an
#'   existing installation is detected.
#' @param path_action A string specifying how to handle the system `PATH`. One of:
#'   \itemize{
#'     \item `"session"` (default): Adds the OSRM bin directory to the `PATH`
#'       for the rest of the current R session. This intentionally changes the
#'       session environment and is not reset automatically.
#'     \item `"project"`: Modifies the `.Rprofile` in the current project to set
#'       the `PATH` for future sessions in that project. Use [osrm_clear_path()]
#'       to remove lines added by `osrm.backend`.
#'     \item `"none"`: Does not modify the `PATH`.
#'   }
#' @param quiet A logical value. If `TRUE`, suppresses installer messages and
#'   warnings. Defaults to `FALSE`.
#' @param check_tested A logical value. If `TRUE` (default), the function emits
#'   a status message pointing to the live integration-test badges that report
#'   currently validated OSRM versions. If `FALSE`, this status message is
#'   suppressed.
#' @param download_url **Advanced usage only.** A direct URL to a `.tar.gz` archive containing OSRM binaries.
#'   If provided, no GitHub release lookup is performed: the archive is fetched as given, `version` is not
#'   resolved online, and the macOS compatibility gate is not applied. The archive must be structured similarly
#'   to the default releases, containing the required OSRM executables (at least `osrm-routed` or `osrm-routed.exe`)
#'   either directly at the root of the archive or nested under a single directory level. Supporting libraries and Lua profiles
#'   placed in the same folder will be installed alongside. Cannot be combined with `file_path`.
#'   Because the archive is not resolved against a release, its OSRM version is unknown: when `dest_dir` is
#'   `NULL` the binaries are installed into a subdirectory named `manual`, and supplementary v6 runtime
#'   libraries are not installed automatically. Passing an explicit `version` tag alongside the archive is
#'   still allowed and is used only to name that subdirectory and to decide whether those runtime libraries
#'   are needed; it never triggers a network lookup.
#' @param file_path **Advanced usage only.** A local file path to a `.tar.gz` archive containing OSRM binaries.
#'   If provided, skips downloading entirely. The path is validated before any directory is created or any
#'   network request is made. The archive structure expectations and the `version` handling are identical to
#'   those of `download_url`. Cannot be combined with `download_url`.
#' @return The path to the installation directory.
#' @export
#' @examples
#' \donttest{
#' if (identical(Sys.getenv("OSRM_EXAMPLES"), "true")) {
#'   old <- setwd(tempdir())
#'   on.exit(setwd(old), add = TRUE)
#'
#'   # Install the default stable version and set PATH for this session
#'   install_dir <- osrm_install(path_action = "session", quiet = TRUE)
#'
#'   # Install for a project non-interactively (e.g., in a script)
#'   osrm_install(path_action = "project", quiet = TRUE, force = TRUE)
#'
#'   # Clean up the project's .Rprofile and uninstall binaries
#'   osrm_clear_path(quiet = TRUE)
#'   osrm_uninstall(
#'     dest_dir = install_dir,
#'     clear_path = TRUE,
#'     force = TRUE,
#'     quiet = TRUE
#'   )
#' }
#' }
osrm_install <- function(
  version = "latest",
  osrm_binaries_provider = c("default", "official"),
  dest_dir = NULL,
  force = FALSE,
  path_action = c("session", "project", "none"),
  quiet = FALSE,
  check_tested = TRUE,
  download_url = NULL,
  file_path = NULL
) {
  osrm_binaries_provider <- match.arg(osrm_binaries_provider)
  repo <- getOption("osrm.backend.custom_repository")
  if (is.null(repo)) {
    repo <- if (osrm_binaries_provider == "default") {
      "e-kotov/osrm-binaries"
    } else {
      "Project-OSRM/osrm-backend"
    }
  }
  old_opts <- options(osrm.backend.repository = repo)
  on.exit(options(old_opts), add = TRUE)

  quiet <- isTRUE(quiet)
  emit_message <- function(...) {
    if (!quiet) {
      message(...)
    }
  }
  emit_warning <- function(...) {
    if (!quiet) {
      warning(...)
    }
  }
  force <- isTRUE(force)
  check_tested <- isTRUE(check_tested)
  path_action <- match.arg(path_action)

  # --- Early manual install validation ---
  manual_install <- !is.null(download_url) || !is.null(file_path)

  if (!is.null(file_path) && !is.null(download_url)) {
    stop(
      "Specify either 'file_path' or 'download_url', not both.",
      call. = FALSE
    )
  }

  if (!is.null(file_path)) {
    if (
      !is.character(file_path) || length(file_path) != 1 || !nzchar(file_path)
    ) {
      stop(
        "Provided 'file_path' must be a non-empty character string.",
        call. = FALSE
      )
    }
    if (!file.exists(file_path)) {
      stop("Provided file_path does not exist: ", file_path, call. = FALSE)
    }
    if (file.access(file_path, mode = 4) != 0) {
      stop("Provided file_path is not readable: ", file_path, call. = FALSE)
    }
  }

  if (!is.null(download_url)) {
    if (
      !is.character(download_url) ||
        length(download_url) != 1 ||
        !nzchar(download_url)
    ) {
      stop(
        "Provided 'download_url' must be a non-empty character string.",
        call. = FALSE
      )
    }
    if (!grepl("^https?://", download_url, ignore.case = TRUE)) {
      stop(
        "Provided 'download_url' must be a non-empty valid HTTP or HTTPS URL: ",
        download_url,
        call. = FALSE
      )
    }
  }

  # An explicit tag is meaningful even for a manual archive: it is never
  # resolved online, but it names the destination and gates runtime libraries.
  requested_version <- version
  manual_version_known <- manual_install && !identical(version, "latest")

  sys_info <- Sys.info()
  platform <- get_platform_info(sys_info = sys_info)
  mac_release_info <- get_macos_release_info(sys_info)

  # --- 1. Determine installation root (final directory depends on version) ---
  using_default_dest <- is.null(dest_dir)
  install_root <- if (using_default_dest) {
    osrm_default_install_root()
  } else {
    dest_dir
  }

  if (!manual_install) {
    # --- 2. Determine version and get release info ---
    # Validated versions are maintained by the package's live integration tests.
    # See the live tests workflow and per-OS test badges for current coverage:
    # https://github.com/e-kotov/osrm.backend/actions/workflows/osrm-live-tests.yml
    mac_release_display <- mac_release_info$display_name
    if (is.null(mac_release_display) || !nzchar(mac_release_display)) {
      raw_release <- mac_release_info$release
      if (!is.na(raw_release) && nzchar(raw_release)) {
        mac_release_display <- paste0("Darwin ", raw_release)
      } else {
        mac_release_display <- "unknown macOS release"
      }
    }
    mac_required_display <- "macOS 15.0 (Sequoia) [Darwin 24]"
    is_macos <- identical(platform$os, "darwin")
    mac_too_old_for_v6 <- is_macos &&
      isFALSE(mac_release_info$meets_v6_requirement)

    if (identical(version, "latest")) {
      emit_message("Finding latest stable version with available binaries...")
      if (mac_too_old_for_v6) {
        version <- find_latest_pre_v6_release(platform)
        emit_message("Latest compatible version is '", version, "'")
        emit_warning(
          sprintf(
            "%s detected. OSRM v6.x requires %s or newer. Upgrade macOS to install v6.",
            mac_release_display,
            mac_required_display
          ),
          call. = FALSE
        )
      } else {
        version <- osrm_check_latest_version()
        emit_message("Latest stable version is '", version, "'")
      }
    }

    if (mac_too_old_for_v6 && version_at_least(version, "v6.0.0")) {
      stop(
        sprintf(
          "%s detected. OSRM v6.x requires %s or newer. Please install a v5.x release instead.",
          mac_release_display,
          mac_required_display
        ),
        call. = FALSE
      )
    }
    if (isTRUE(check_tested)) {
      emit_message(
        "Validated OSRM versions are maintained by the package's live integration tests on GitHub Actions. ",
        "See the OSRM live tests workflow and per-OS badges for the current list of validated versions: ",
        "https://github.com/e-kotov/osrm.backend/actions/workflows/osrm-live-tests.yml"
      )
    }

    # Validate requested tag exists for this platform before hitting the API.
    if (!identical(requested_version, "latest")) {
      available_versions <- tryCatch(
        osrm_check_available_versions(prereleases = TRUE),
        error = identity
      )

      if (inherits(available_versions, "error")) {
        emit_warning(
          sprintf(
            paste(
              "Unable to verify requested version '%s' against",
              "available releases: %s"
            ),
            version,
            available_versions$message
          ),
          call. = FALSE
        )
      } else if (!version %in% available_versions) {
        stop(
          sprintf(
            paste(
              "Version '%s' is not available for this platform.",
              "Run osrm_check_available_versions(prereleases = TRUE) to list",
              "supported tags."
            ),
            version
          ),
          call. = FALSE
        )
      }
    }
  }

  # --- 3. Resolve final destination directory for this version ---
  if (using_default_dest) {
    version_dir <- if (manual_install && !manual_version_known) {
      "manual"
    } else {
      version
    }
    dest_dir <- file.path(install_root, version_dir)
  } else {
    dest_dir <- install_root
  }
  if (!dir.exists(dest_dir)) {
    dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  }
  dest_dir <- normalizePath(dest_dir, mustWork = FALSE)

  bin_candidates <- file.path(dest_dir, c("osrm-routed", "osrm-routed.exe"))
  has_existing_install <- any(file.exists(bin_candidates))
  profiles_dir <- file.path(dest_dir, "profiles")
  profiles_missing <- !dir.exists(profiles_dir)

  if (has_existing_install) {
    if (!force && !profiles_missing) {
      emit_message("OSRM backend already found in: ", dest_dir)
      emit_message("Use force = TRUE to reinstall.")
      # Handle path and return
      handle_path_setting(path_action, dest_dir, quiet)
      return(dest_dir)
    }

    if (profiles_missing) {
      emit_message(
        "Existing OSRM installation in ",
        dest_dir,
        " is missing Lua profiles. Reinstalling to restore them."
      )
    } else if (force) {
      emit_message("force = TRUE; reinstalling OSRM backend in ", dest_dir)
    }
  }

  if (manual_install) {
    if (!is.null(file_path)) {
      tmp_file <- file_path
      emit_message("Using local file: ", tmp_file)
    } else {
      tmp_file <- tempfile(fileext = ".tar.gz")
      on.exit(unlink(tmp_file), add = TRUE)
      emit_message("Downloading from ", download_url)
      download_archive_file(download_url, tmp_file)
    }
  } else {
    # --- 4. Fetch release metadata or construct directly ---
    if (
      identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries")
    ) {
      emit_message(sprintf(
        "Detected platform: %s-%s",
        platform$os,
        platform$arch
      ))
      asset_url <- sprintf(
        "https://github.com/e-kotov/osrm-binaries/releases/download/%s/osrm-%s-%s-%s-Release.tar.gz",
        version,
        version,
        platform$os,
        platform$arch
      )
      emit_message("Found matching binary: ", basename(asset_url))
    } else {
      release_info <- get_release_by_tag(version)

      # --- 5. Detect platform ---
      emit_message(sprintf(
        "Detected platform: %s-%s",
        platform$os,
        platform$arch
      ))
      emit_message(sprintf(
        "Found release: %s (%s)",
        release_info$tag_name,
        release_info$name
      ))

      # --- 6. Find matching asset download URL ---
      asset_url <- find_asset_url(release_info, platform)
      emit_message("Found matching binary: ", basename(asset_url))
    }

    # --- 7. Download and extract ---
    emit_message("Downloading from ", asset_url)
    tmp_file <- tempfile(fileext = ".tar.gz")
    on.exit(unlink(tmp_file), add = TRUE)

    tryCatch(
      download_archive_file(asset_url, tmp_file),
      error = function(e) {
        stop(
          sprintf(
            "Failed to download OSRM binary archive for version '%s' (%s-%s) from %s: %s",
            version,
            platform$os,
            platform$arch,
            asset_url,
            e$message
          ),
          call. = FALSE
        )
      }
    )
  }

  # Check if expert user has explicitly opted out
  skip_validation <- isTRUE(getOption("osrm.backend.skip_validation", FALSE))
  is_official_repo <- identical(
    getOption("osrm.backend.repository"),
    "e-kotov/osrm-binaries"
  )

  if (skip_validation) {
    emit_message(
      "Bypassing SHA-256 checksum validation as requested by user option."
    )
  } else if (!manual_install && is_official_repo) {
    expected_hash <- get_expected_hash(version, platform)
    if (!is.na(expected_hash)) {
      actual_hash <- digest::digest(tmp_file, algo = "sha256", file = TRUE)
      if (actual_hash != expected_hash) {
        stop(
          "SECURITY ERROR: The downloaded binary checksum does not match the known-good hash!\n",
          "Expected: ",
          expected_hash,
          "\n",
          "Actual:   ",
          actual_hash,
          "\n",
          "This could indicate a tampered release or a corrupted download. Aborting installation.\n",
          "To override this check, set options(osrm.backend.skip_validation = TRUE).",
          call. = FALSE
        )
      }
      emit_message("Checksum verified (", actual_hash, ")")
    } else {
      warning(
        "No known-good SHA-256 hash found for version '",
        version,
        "' on platform '",
        platform$os,
        "-",
        platform$arch,
        "'. Proceeding without validation.",
        call. = FALSE
      )
    }
  }

  tmp_extract_dir <- tempfile()
  dir.create(tmp_extract_dir)
  on.exit(unlink(tmp_extract_dir, recursive = TRUE), add = TRUE)
  emit_message("Extracting binaries...")
  status <- tryCatch(
    {
      if (quiet) {
        suppressWarnings(utils::untar(tmp_file, exdir = tmp_extract_dir))
      } else {
        utils::untar(tmp_file, exdir = tmp_extract_dir)
      }
    },
    error = function(e) {
      stop("Failed to extract archive: ", e$message, call. = FALSE)
    }
  )

  if (!is.null(status) && status != 0) {
    stop(
      "Failed to extract archive: tar returned exit code ",
      status,
      call. = FALSE
    )
  }

  # --- 8. Locate and install binaries ---
  bin_regex <- "osrm-(routed|extract|contract|partition|customize|datastore)"

  all_files <- list.files(tmp_extract_dir, recursive = TRUE, full.names = TRUE)
  found_bins <- all_files[
    grepl(
      paste0("^", bin_regex, "(\\.exe)?$"),
      basename(all_files),
      ignore.case = TRUE
    )
  ]

  # Fallback for archives that place binaries alongside additional artefacts (e.g. node bindings)
  if (length(found_bins) == 0) {
    found_bins <- all_files[
      grepl(
        paste0(bin_regex, "(\\.exe)?$"),
        basename(all_files),
        ignore.case = TRUE
      )
    ]
  }

  if (length(found_bins) == 0) {
    stop(
      paste(
        "Could not find OSRM binaries in the downloaded archive.",
        "The archive structure may have changed."
      ),
      call. = FALSE
    )
  }

  bin_source_dir <- dirname(found_bins[1])
  files_to_copy <- list.files(bin_source_dir, full.names = TRUE)

  emit_message("Installing binaries to ", dest_dir)
  file.copy(
    from = files_to_copy,
    to = dest_dir,
    overwrite = TRUE,
    recursive = TRUE
  )

  # Check if we need to install supplementary libraries/dlls. A manual archive
  # is never resolved against a release, so its version is only known when the
  # caller supplied an explicit tag alongside file_path/download_url.
  if (
    manual_install &&
      !manual_version_known &&
      !identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries")
  ) {
    # Only relevant for providers whose archives do not bundle the runtime.
    emit_message(
      "Skipping automatic installation of v6 runtime libraries: the OSRM ",
      "version of a manually supplied archive is unknown. Pass an explicit ",
      "'version' tag alongside 'file_path' or 'download_url' if the archive ",
      "is OSRM v6.0.0 or newer and needs them."
    )
  } else {
    maybe_install_windows_v6_runtime(
      version,
      platform,
      dest_dir,
      quiet = quiet
    )
    maybe_install_linux_v6_runtime(
      version,
      platform,
      dest_dir,
      quiet = quiet
    )
    maybe_install_macos_v6_runtime(
      version,
      platform,
      dest_dir,
      quiet = quiet
    )
  }

  # --- 9. Download and install Lua profiles ---
  # If we are using our custom binaries, the profiles directory is already bundled inside the tarball
  # and was copied recursively above. We only need to download them for official binaries.
  if (
    !identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries") &&
      !dir.exists(file.path(dest_dir, "profiles"))
  ) {
    if (manual_install) {
      emit_message(
        "The supplied archive does not bundle Lua profiles and they cannot be ",
        "fetched for a manual installation. Provide an archive that contains a ",
        "'profiles' directory if you need them."
      )
    } else {
      install_profiles_for_release(release_info, dest_dir, quiet = quiet)
    }
  }

  # --- 10. Set permissions and update PATH ---
  installed_bins <- file.path(dest_dir, basename(found_bins))
  if (.Platform$OS.type != "windows") {
    emit_message("Setting executable permissions...")
    Sys.chmod(
      installed_bins[
        grepl(
          paste0("^", bin_regex, "$"),
          basename(installed_bins),
          ignore.case = TRUE
        )
      ],
      mode = "0755"
    )
  }

  handle_path_setting(path_action, dest_dir, quiet)

  # --- 11. Final verification and user message ---
  osrm_path_check <- Sys.which("osrm-routed")
  if (path_action != "none" && !nzchar(osrm_path_check)) {
    emit_warning(
      paste(
        "Installation completed, but 'osrm-routed' was not found on the",
        "PATH immediately. You may need to restart your R session."
      ),
      call. = FALSE
    )
  } else if (path_action != "none") {
    emit_message("Installation successful!")
  } else {
    emit_message("Installation successful! Binaries are in ", dest_dir)
  }

  return(dest_dir)
}

#' Check for the Latest Stable OSRM Version
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Queries the GitHub API to find the most recent stable (non-pre-release)
#' version tag for the OSRM backend that has binaries available for the current platform.
#'
#' @return A string containing the latest version tag (e.g., `"v26.4.1"`).
#' @export
#' @examples
#' \donttest{
#' if (identical(Sys.getenv("OSRM_EXAMPLES"), "true")) {
#'   # Get the latest stable version number of OSRM backend
#'   osrm_check_latest_version()
#' }
#' }
osrm_check_latest_version <- function() {
  releases <- get_all_releases()
  platform <- get_platform_info()
  for (rel in releases) {
    if (!isTRUE(rel$prerelease) && release_has_binaries(rel, platform)) {
      return(rel$tag_name)
    }
  }
  stop(
    "Could not find any stable releases with binaries for your platform.",
    call. = FALSE
  )
}

#' @noRd
find_latest_pre_v6_release <- function(platform) {
  releases <- get_all_releases()
  for (rel in releases) {
    if (isTRUE(rel$prerelease)) {
      next
    }
    if (!release_has_binaries(rel, platform)) {
      next
    }
    if (version_at_least(rel$tag_name, "v6.0.0")) {
      next
    }
    return(rel$tag_name)
  }

  stop(
    paste(
      "No pre-v6 releases with compatible binaries were found for this",
      "platform. Upgrade macOS to install OSRM v6.x or later."
    ),
    call. = FALSE
  )
}

#' Check for Available OSRM Versions
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Queries the GitHub API to get a list of all available version tags for the
#' OSRM backend that have binaries for the current platform.
#'
#' @param prereleases A logical value. If `TRUE`, include pre-release versions
#'   in the returned list. Defaults to `FALSE`.
#' @return A character vector of available version tags.
#' @export
#'
#' @examples
#' \donttest{
#' if (identical(Sys.getenv("OSRM_EXAMPLES"), "true")) {
#'   # Get all stable versions with binaries for this platform
#'   osrm_check_available_versions()
#' }
#' }
osrm_check_available_versions <- function(prereleases = FALSE) {
  releases <- get_all_releases()
  platform <- get_platform_info()

  # Filter for releases that have binaries for the current platform
  releases_with_binaries <- Filter(
    function(rel) release_has_binaries(rel, platform),
    releases
  )

  if (!prereleases) {
    releases_with_binaries <- Filter(
      function(rel) !isTRUE(rel$prerelease),
      releases_with_binaries
    )
  }

  tags <- vapply(
    releases_with_binaries,
    function(rel) rel$tag_name,
    FUN.VALUE = character(1)
  )
  return(tags)
}

#' Clear OSRM Path from Project's .Rprofile
#'
#' Scans the `.Rprofile` file in the current project's root directory and
#' removes lines that were added by `osrm_install(path_action = "project")` to
#' modify the `PATH` for future R sessions in that project.
#'
#' @param quiet A logical value. If `TRUE`, suppresses messages. Defaults to `FALSE`.
#' @return `TRUE` if the file was modified, `FALSE` otherwise.
#' @export
#' @examples
#' \donttest{
#' if (identical(Sys.getenv("OSRM_EXAMPLES"), "true")) {
#'   # Clean up a temporary project's .Rprofile
#'   old <- setwd(tempdir())
#'   on.exit(setwd(old), add = TRUE)
#'   writeLines(
#'     c(
#'       "#added-by-r-pkg-osrm.backend",
#'       'Sys.setenv(PATH = paste("dummy", Sys.getenv("PATH"), sep = .Platform$path.sep))'
#'     ),
#'     ".Rprofile"
#'   )
#'   osrm_clear_path(quiet = TRUE)
#'   unlink(".Rprofile")
#' }
#' }
osrm_clear_path <- function(quiet = FALSE) {
  r_profile_path <- file.path(getwd(), ".Rprofile")

  if (!file.exists(r_profile_path)) {
    if (!quiet) {
      message("No .Rprofile file found in the current project directory.")
    }
    return(FALSE)
  }

  lines <- readLines(r_profile_path, warn = FALSE)
  comment_tag <- "#added-by-r-pkg-osrm.backend"

  lines_to_keep <- lines[!grepl(comment_tag, lines, fixed = TRUE)]

  if (length(lines_to_keep) == length(lines)) {
    if (!quiet) {
      message(
        ".Rprofile does not contain any paths set by osrm.backend. No changes made."
      )
    }
    return(FALSE)
  }

  if (!quiet) {
    message("Removing osrm.backend PATH configuration from: ", r_profile_path)
  }
  writeLines(lines_to_keep, r_profile_path)
  if (!quiet) {
    message(
      "Successfully removed configuration. Please restart R for changes to take effect."
    )
  }

  return(TRUE)
}


# --- Helper functions (not exported) ---

#' @noRd
osrm_default_install_root <- function() {
  tools::R_user_dir("osrm.backend", which = "cache")
}

#' @noRd
osrm_try_normalize_path <- function(path) {
  if (!file.exists(path)) {
    return(path)
  }
  tryCatch(
    normalizePath(path),
    error = function(...) path
  )
}

#' @noRd
osrm_is_install_dir <- function(path) {
  if (is.null(path) || !length(path)) {
    return(FALSE)
  }
  candidate <- osrm_try_normalize_path(path)
  if (!dir.exists(candidate)) {
    return(FALSE)
  }
  bin_candidates <- file.path(candidate, c("osrm-routed", "osrm-routed.exe"))
  any(file.exists(bin_candidates))
}

#' @noRd
osrm_detect_installations <- function(root = osrm_default_install_root()) {
  root_norm <- osrm_try_normalize_path(root)
  installs <- character(0)

  if (dir.exists(root_norm)) {
    entries <- dir(
      root_norm,
      full.names = TRUE,
      recursive = FALSE,
      include.dirs = TRUE,
      no.. = TRUE
    )
    if (length(entries)) {
      info <- file.info(entries)
      dirs <- entries[!is.na(info$isdir) & info$isdir]
      if (length(dirs)) {
        dir_norms <- vapply(dirs, osrm_try_normalize_path, character(1))
        valid <- vapply(dir_norms, osrm_is_install_dir, logical(1))
        installs <- unique(dir_norms[valid])
      }
    }
  }

  installs
}

#' @noRd
get_platform_info <- function(sys_info = Sys.info()) {
  if (is.null(sys_info)) {
    sys_info <- list()
  }

  sys_info <- as.list(sys_info)
  sysname <- sys_info[["sysname"]]
  if (!is.null(sysname)) {
    sysname <- as.character(sysname)[1]
  }

  machine <- sys_info[["machine"]]
  if (!is.null(machine)) {
    machine <- as.character(machine)[1]
  }

  if (is.null(sysname) || !nzchar(sysname)) {
    os <- NULL
  } else {
    sysname_key <- tolower(sysname)
    os <- switch(
      sysname_key,
      linux = "linux",
      darwin = "darwin",
      windows = "win32"
    )
  }

  normalized_machine <- NULL
  if (!is.null(machine) && isTRUE(nzchar(machine))) {
    normalized_machine <- tolower(machine)
    normalized_machine <- gsub("[^a-z0-9]+", "_", normalized_machine)
    normalized_machine <- gsub("^_+|_+$", "", normalized_machine)
  }

  arch_map <- c(
    x86_64 = "x64",
    amd64 = "x64",
    x64 = "x64",
    x86 = "x86",
    i386 = "x86",
    i686 = "x86",
    aarch64 = "arm64",
    arm64 = "arm64"
  )
  arch <- if (!is.null(normalized_machine)) arch_map[[normalized_machine]]

  override_os <- getOption("osrm.backend.override_os")
  if (!is.null(override_os)) {
    if (length(override_os) != 1 || !is.character(override_os)) {
      override_os <- as.character(override_os)[1]
    }
    override_os <- trimws(override_os)
    if (!nzchar(override_os)) {
      stop(
        "Option 'osrm.backend.override_os' must be a non-empty string when set.",
        call. = FALSE
      )
    }
    os <- override_os
  }

  override_arch <- getOption("osrm.backend.override_arch")
  if (!is.null(override_arch)) {
    if (length(override_arch) != 1 || !is.character(override_arch)) {
      override_arch <- as.character(override_arch)[1]
    }
    override_arch <- trimws(override_arch)
    if (!nzchar(override_arch)) {
      stop(
        "Option 'osrm.backend.override_arch' must be a non-empty string when set.",
        call. = FALSE
      )
    }
    arch <- override_arch
  }

  if (is.null(os) || is.null(arch) || !nzchar(os) || !nzchar(arch)) {
    stop(
      sprintf(
        "Your platform is not supported by pre-compiled OSRM binaries. OS: %s, Arch: %s.",
        if (!is.null(override_os)) {
          override_os
        } else if (!is.null(sysname)) {
          sysname
        } else {
          "unknown"
        },
        if (!is.null(override_arch)) {
          override_arch
        } else if (!is.null(machine)) {
          machine
        } else {
          "unknown"
        }
      ),
      call. = FALSE
    )
  }

  list(os = os, arch = arch)
}

#' @noRd
get_macos_release_info <- function(sys_info) {
  if (is.null(sys_info)) {
    sys_info <- list()
  }
  sys_info <- as.list(sys_info)

  sysname <- sys_info[["sysname"]]
  if (!is.null(sysname) && length(sysname)) {
    sysname <- as.character(sysname)[1]
  }
  if (is.null(sysname) || tolower(sysname) != "darwin") {
    return(list(
      release = NA_character_,
      darwin_major = NA_integer_,
      marketing_version = NA_character_,
      marketing_codename = NA_character_,
      display_name = NULL,
      meets_v6_requirement = TRUE
    ))
  }

  release <- NA_character_
  raw_release <- sys_info[["release"]]
  if (!is.null(raw_release) && length(raw_release)) {
    release_candidate <- as.character(raw_release)[1]
    release_candidate <- trimws(release_candidate)
    if (nzchar(release_candidate)) {
      release <- release_candidate
    }
  }

  darwin_major <- NA_integer_
  meets_requirement <- NA
  if (!is.na(release)) {
    numeric_release <- tryCatch(
      suppressWarnings(as.numeric_version(release)),
      error = function(e) NULL
    )
    if (!is.null(numeric_release) && length(numeric_release)) {
      components <- unclass(numeric_release)[[1]]
      if (length(components)) {
        major_component <- components[1]
        if (!is.na(major_component)) {
          darwin_major <- major_component
          meets_requirement <- major_component >= 24
        }
      }
    }
  }

  darwin_map <- list(
    `14` = list(version = "10.10", codename = "Yosemite"),
    `15` = list(version = "10.11", codename = "El Capitan"),
    `16` = list(version = "10.12", codename = "Sierra"),
    `17` = list(version = "10.13", codename = "High Sierra"),
    `18` = list(version = "10.14", codename = "Mojave"),
    `19` = list(version = "10.15", codename = "Catalina"),
    `20` = list(version = "11", codename = "Big Sur"),
    `21` = list(version = "12", codename = "Monterey"),
    `22` = list(version = "13", codename = "Ventura"),
    `23` = list(version = "14", codename = "Sonoma"),
    `24` = list(version = "15", codename = "Sequoia")
  )

  marketing <- NULL
  if (!is.na(darwin_major)) {
    marketing <- darwin_map[[as.character(darwin_major)]]
  }

  marketing_label <- NULL
  if (!is.null(marketing)) {
    marketing_label <- paste0("macOS ", marketing$version)
    if (!is.null(marketing$codename) && nzchar(marketing$codename)) {
      marketing_label <- paste0(marketing_label, " ", marketing$codename)
    }
  }

  darwin_label <- NULL
  if (!is.na(release)) {
    darwin_label <- paste0("Darwin ", release)
  }

  display_name <- NULL
  if (!is.null(marketing_label) && !is.null(darwin_label)) {
    display_name <- paste0(marketing_label, " [", darwin_label, "]")
  } else if (!is.null(marketing_label)) {
    display_name <- marketing_label
  } else if (!is.null(darwin_label)) {
    display_name <- darwin_label
  }

  list(
    release = release,
    darwin_major = darwin_major,
    marketing_version = if (!is.null(marketing)) {
      marketing$version
    } else {
      NA_character_
    },
    marketing_codename = if (!is.null(marketing)) {
      marketing$codename
    } else {
      NA_character_
    },
    display_name = display_name,
    meets_v6_requirement = if (!is.na(darwin_major)) {
      darwin_major >= 24
    } else {
      meets_requirement
    }
  )
}

#' @noRd
download_archive_file <- function(
  url,
  dest_file,
  max_tries = 3,
  timeout_seconds = 60
) {
  tryCatch(
    {
      req <- httr2::request(url)
      req <- httr2::req_timeout(req, timeout_seconds)
      req <- httr2::req_retry(req, max_tries = max_tries)
      httr2::req_perform(req, path = dest_file)
    },
    error = function(e) {
      stop("Failed to download file: ", e$message, call. = FALSE)
    }
  )
}

#' @noRd
github_response_is_transient <- function(resp) {
  status <- httr2::resp_status(resp)
  if (status %in% c(429L, 503L)) {
    return(TRUE)
  }
  if (status == 403L) {
    remaining <- httr2::resp_header(resp, "x-ratelimit-remaining")
    if (identical(remaining, "0")) {
      return(FALSE)
    }
    retry_after <- httr2::resp_header(resp, "retry-after")
    if (!is.null(retry_after) && nzchar(retry_after)) {
      retry_seconds <- suppressWarnings(as.numeric(retry_after))
      if (!is.na(retry_seconds) && retry_seconds > 0 && retry_seconds <= 15) {
        return(TRUE)
      }
    }
    return(FALSE)
  }
  FALSE
}

#' @noRd
github_response_retry_after <- function(resp) {
  retry_after <- httr2::resp_header(resp, "retry-after")
  if (!is.null(retry_after) && nzchar(retry_after)) {
    retry_seconds <- suppressWarnings(as.numeric(retry_after))
    if (!is.na(retry_seconds)) {
      return(retry_seconds)
    }
  }
  NA_real_
}

#' @noRd
format_github_api_error <- function(
  e,
  default_prefix = "GitHub API request failed: "
) {
  prefix <- if (is.null(default_prefix) || !nzchar(default_prefix)) {
    ""
  } else {
    default_prefix
  }
  resp <- e$resp
  if (!is.null(resp)) {
    status <- httr2::resp_status(resp)
    remaining <- httr2::resp_header(resp, "x-ratelimit-remaining")
    reset <- httr2::resp_header(resp, "x-ratelimit-reset")
    if (status == 403L && identical(remaining, "0")) {
      reset_info <- ""
      if (!is.null(reset) && nzchar(reset)) {
        reset_num <- suppressWarnings(as.numeric(reset))
        if (!is.na(reset_num)) {
          reset_time <- as.POSIXct(reset_num, origin = "1970-01-01", tz = "UTC")
          reset_info <- sprintf(
            " (rate limit resets at %s)",
            format(reset_time, "%Y-%m-%d %H:%M:%S UTC")
          )
        }
      }
      return(sprintf(
        "%sGitHub API rate limit exceeded%s. Set the GITHUB_PAT environment variable to increase rate limits.",
        prefix,
        reset_info
      ))
    }
    if (status == 403L) {
      body_msg <- tryCatch(
        httr2::resp_body_json(resp)$message,
        error = function(err) NULL
      )
      detail <- if (!is.null(body_msg) && nzchar(body_msg)) {
        paste0(": ", body_msg)
      } else {
        ""
      }
      return(sprintf(
        "%sGitHub API request forbidden (HTTP 403)%s. Set GITHUB_PAT to authenticate if needed.",
        prefix,
        detail
      ))
    }
    if (status == 429L) {
      return(paste0(
        prefix,
        "GitHub API rate limit exceeded (HTTP 429). Please try again later or set GITHUB_PAT."
      ))
    }
    if (status == 503L) {
      return(paste0(
        prefix,
        "GitHub API service temporarily unavailable (HTTP 503). Please try again later."
      ))
    }
  }
  msg <- if (!is.null(e$message) && nzchar(e$message)) {
    e$message
  } else {
    "Failed to perform HTTP request."
  }
  paste0(prefix, msg)
}

#' @noRd
execute_github_request <- function(req) {
  httr2::req_perform(req)
}

#' @noRd
github_api_request_with_retries <- function(
  url,
  error_message = "GitHub API request failed: ",
  verb = "GET",
  timeout_seconds = 15
) {
  req <- httr2::request(url)
  if (!identical(verb, "GET")) {
    req <- httr2::req_method(req, verb)
  }
  req <- httr2::req_timeout(req, timeout_seconds)
  req <- httr2::req_error(req, body = function(resp) {
    tryCatch(httr2::resp_body_json(resp)$message, error = function(e) NULL)
  })
  req <- httr2::req_retry(
    req,
    max_tries = 3,
    max_seconds = 15,
    is_transient = github_response_is_transient,
    after = github_response_retry_after
  )

  # Check for a GitHub Personal Access Token to increase rate limits.
  # This is especially important for CI/CD environments.
  token <- Sys.getenv("GITHUB_PAT")
  if (nzchar(token)) {
    # Add authentication header if token is found
    req <- httr2::req_auth_bearer_token(req, token)
  }

  resp <- tryCatch(
    execute_github_request(req),
    error = function(e) {
      formatted <- format_github_api_error(e, default_prefix = error_message)
      stop(formatted, call. = FALSE)
    }
  )
  return(resp)
}

#' @noRd
get_all_releases <- function(
  repo = getOption("osrm.backend.repository", "e-kotov/osrm-binaries")
) {
  url <- paste0("https://api.github.com/repos/", repo, "/releases")

  resp <- github_api_request_with_retries(
    url,
    error_message = sprintf(
      "Failed to fetch the list of releases from '%s': ",
      repo
    )
  )

  httr2::resp_body_json(resp)
}

#' @noRd
get_release_by_tag <- function(
  version,
  repo = getOption("osrm.backend.repository", "e-kotov/osrm-binaries")
) {
  url <- paste0(
    "https://api.github.com/repos/",
    repo,
    "/releases/tags/",
    version
  )

  resp <- github_api_request_with_retries(
    url,
    error_message = sprintf(
      "Failed to fetch release '%s' from '%s': ",
      version,
      repo
    )
  )

  httr2::resp_body_json(resp)
}

#' @noRd
release_has_binaries <- function(release, platform) {
  pattern <- sprintf(".*%s-%s-Release\\.tar\\.gz$", platform$os, platform$arch)
  for (asset in release$assets) {
    if (grepl(pattern, asset$name, ignore.case = TRUE)) {
      return(TRUE)
    }
  }
  return(FALSE)
}

#' @noRd
find_asset_url <- function(release_info, platform) {
  pattern <- sprintf(".*%s-%s-Release\\.tar\\.gz$", platform$os, platform$arch)

  matching_assets <- Filter(
    function(asset) grepl(pattern, asset$name, ignore.case = TRUE),
    release_info$assets
  )

  if (!length(matching_assets)) {
    stop(
      "Could not find a compatible binary for your platform in release '",
      release_info$tag_name,
      "'.\nLooked for asset name matching pattern: ",
      pattern,
      call. = FALSE
    )
  }

  node_versions <- vapply(
    matching_assets,
    function(asset) {
      matches <- regexec("node-v([0-9]+)", asset$name, ignore.case = TRUE)
      captured <- regmatches(asset$name, matches)[[1]]
      if (length(captured) >= 2) {
        return(suppressWarnings(as.integer(captured[2])))
      }
      NA_integer_
    },
    integer(1)
  )

  if (all(is.na(node_versions))) {
    selected_asset <- matching_assets[[1]]
  } else {
    max_node <- max(node_versions, na.rm = TRUE)
    idx <- which(node_versions == max_node)[1]
    selected_asset <- matching_assets[[idx]]
  }

  selected_asset$browser_download_url
}

#' @noRd
install_profiles_for_release <- function(
  release_info,
  dest_dir,
  quiet = FALSE
) {
  tarball_url <- release_info$tarball_url

  if (is.null(tarball_url) || !nzchar(tarball_url)) {
    if (!quiet) {
      warning(
        "Release metadata did not include a tarball URL. Skipping installation of profiles.",
        call. = FALSE
      )
    }
    return(invisible(NULL))
  }

  if (!quiet) {
    message("Downloading profiles from release tarball...")
  }
  tmp_tarball <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(tmp_tarball), add = TRUE)

  tryCatch(
    {
      req <- httr2::req_retry(httr2::request(tarball_url), max_tries = 3)
      httr2::req_perform(req, path = tmp_tarball)
    },
    error = function(e) {
      stop(
        "Failed to download source tarball for profiles: ",
        e$message,
        call. = FALSE
      )
    }
  )

  tmp_profiles_extract <- tempfile()
  dir.create(tmp_profiles_extract)
  on.exit(unlink(tmp_profiles_extract, recursive = TRUE), add = TRUE)

  allow_tar_warnings_env <- tolower(Sys.getenv(
    "OSRM_BACKEND_ALLOW_TAR_WARNINGS",
    unset = ""
  ))
  suppress_tar_warnings <- !allow_tar_warnings_env %in% c("1", "true", "yes")
  run_untar <- function(arg_list) {
    if (quiet || suppress_tar_warnings) {
      suppressWarnings(do.call(utils::untar, arg_list))
    } else {
      do.call(utils::untar, arg_list)
    }
  }

  list_args <- list(tarfile = tmp_tarball, list = TRUE)
  list_attempts <- list(list_args)
  if (.Platform$OS.type == "windows") {
    list_attempts[[1]]$tar <- "internal"
    list_attempts[[2]] <- list_args
  }

  tar_members <- NULL
  last_list_error <- NULL
  for (args in list_attempts) {
    result <- tryCatch(
      {
        res <- run_untar(args)
        if (is.character(res)) {
          list(members = res, error = NULL)
        } else {
          list(
            members = NULL,
            error = list(message = paste0("tar returned exit code ", res))
          )
        }
      },
      error = function(e) {
        list(members = NULL, error = e)
      }
    )
    tar_members <- result$members
    last_list_error <- result$error
    if (!is.null(tar_members)) {
      break
    }
  }

  if (is.null(tar_members)) {
    msg <- if (is.list(last_list_error)) {
      last_list_error$message
    } else if (inherits(last_list_error, "error")) {
      conditionMessage(last_list_error)
    } else {
      "Unknown error"
    }

    stop(
      "Failed to inspect source tarball for profiles: ",
      msg,
      call. = FALSE
    )
  }

  # We verify that a 'profiles' directory exists in the members list
  # before attempting full extraction.
  profile_exists <- any(grepl("(^|/)profiles(/|$)", tar_members))

  if (!profile_exists) {
    stop(
      "The release tarball did not contain a 'profiles' directory.",
      call. = FALSE
    )
  }

  if (!quiet) {
    message("Extracting profiles...")
  }
  untar_args <- list(
    tarfile = tmp_tarball,
    exdir = tmp_profiles_extract
  )
  untar_attempts <- list(untar_args)
  if (.Platform$OS.type == "windows") {
    untar_attempts[[1]]$tar <- "internal"
    untar_attempts[[2]] <- untar_args
  }

  last_extract_error <- NULL
  extracted <- FALSE
  for (args in untar_attempts) {
    result <- tryCatch(
      {
        status <- run_untar(args)
        if (is.null(status) || status == 0) {
          list(extracted = TRUE, error = NULL)
        } else {
          list(
            extracted = FALSE,
            error = list(message = paste0("tar returned exit code ", status))
          )
        }
      },
      error = function(e) {
        list(extracted = FALSE, error = e)
      }
    )
    extracted <- result$extracted
    last_extract_error <- result$error
    if (isTRUE(extracted)) {
      break
    }
  }

  if (!isTRUE(extracted)) {
    msg <- if (is.list(last_extract_error)) {
      last_extract_error$message
    } else if (inherits(last_extract_error, "error")) {
      conditionMessage(last_extract_error)
    } else {
      "Unknown error"
    }

    stop(
      "Failed to extract profiles archive: ",
      msg,
      call. = FALSE
    )
  }

  profile_dirs_found <- list.dirs(
    tmp_profiles_extract,
    recursive = TRUE,
    full.names = TRUE
  )
  profile_dirs_found <- profile_dirs_found[
    basename(profile_dirs_found) == "profiles"
  ]

  if (length(profile_dirs_found) == 0) {
    stop(
      "The release tarball did not contain a 'profiles' directory.",
      call. = FALSE
    )
  }

  # Pick the profiles directory closest to the root (fewest segments)
  # This correctly handles cases where nested 'profiles' directories exist (e.g. in tests)
  path_depths <- nchar(gsub("[^/]", "", profile_dirs_found))
  profile_source <- profile_dirs_found[[which.min(path_depths)]]

  dest_profiles_dir <- file.path(dest_dir, "profiles")
  if (dir.exists(dest_profiles_dir)) {
    unlink(dest_profiles_dir, recursive = TRUE)
  }

  copied <- file.copy(
    from = profile_source,
    to = dest_dir,
    recursive = TRUE,
    overwrite = TRUE
  )

  if (!all(copied)) {
    stop(
      "Failed to copy the profiles directory to the destination.",
      call. = FALSE
    )
  }

  if (!quiet) {
    message("Installed profiles to ", dest_profiles_dir)
  }
  invisible(dest_profiles_dir)
}

#' @noRd
maybe_install_windows_v6_runtime <- function(
  version,
  platform,
  dest_dir,
  quiet = FALSE
) {
  if (!identical(platform$os, "win32")) {
    return(invisible(NULL))
  }

  if (
    identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries")
  ) {
    return(invisible(NULL))
  }

  if (is.null(version) || !nzchar(version)) {
    return(invisible(NULL))
  }

  if (!version_at_least(version, "v6.0.0")) {
    return(invisible(NULL))
  }

  install_windows_v6_runtime(dest_dir, quiet = quiet)
}

#' @noRd
read_elf_needed_libs <- function(path) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path) || dir.exists(path)) {
    return(NULL)
  }

  file_size <- file.info(path)$size
  if (is.na(file_size) || file_size < 52) {
    return(NULL)
  }

  read_uint <- function(buf, offset, nbytes, little) {
    vals <- as.numeric(buf[(offset + 1L):(offset + nbytes)])
    weights <- if (little) {
      256^(seq_len(nbytes) - 1)
    } else {
      256^(rev(seq_len(nbytes)) - 1)
    }
    sum(vals * weights)
  }

  tryCatch(
    {
      con <- suppressWarnings(file(path, "rb"))
      on.exit(close(con), add = TRUE)

      hdr <- readBin(con, what = "raw", n = 64L)
      if (
        length(hdr) < 52L ||
          !identical(hdr[1L:4L], as.raw(c(0x7f, 0x45, 0x4c, 0x46)))
      ) {
        return(NULL)
      }

      ei_class <- as.integer(hdr[5L])
      ei_data <- as.integer(hdr[6L])
      if (!(ei_class %in% c(1L, 2L)) || !(ei_data %in% c(1L, 2L))) {
        return(NULL)
      }
      little <- (ei_data == 1L)

      if (ei_class == 2L) {
        if (length(hdr) < 64L) {
          return(NULL)
        }
        e_shoff <- read_uint(hdr, 40L, 8L, little)
        e_shentsize <- read_uint(hdr, 58L, 2L, little)
        e_shnum <- read_uint(hdr, 60L, 2L, little)
        min_sh_size <- 64L
        dyn_entry_size <- 16L
        off_pos <- 24L
        size_pos <- 32L
        link_pos <- 40L
        field_bytes <- 8L
      } else {
        e_shoff <- read_uint(hdr, 32L, 4L, little)
        e_shentsize <- read_uint(hdr, 46L, 2L, little)
        e_shnum <- read_uint(hdr, 48L, 2L, little)
        min_sh_size <- 40L
        dyn_entry_size <- 8L
        off_pos <- 16L
        size_pos <- 20L
        link_pos <- 24L
        field_bytes <- 4L
      }

      total_sh_bytes <- e_shnum * e_shentsize
      if (
        e_shnum == 0 ||
          e_shoff == 0 ||
          e_shentsize < min_sh_size ||
          total_sh_bytes > .Machine$integer.max ||
          (e_shoff + total_sh_bytes) > file_size
      ) {
        return(NULL)
      }

      seek(con, where = e_shoff, origin = "start")
      sh_bytes <- readBin(con, what = "raw", n = as.integer(total_sh_bytes))
      if (length(sh_bytes) != total_sh_bytes) {
        return(NULL)
      }

      dyn_indices <- integer(0)
      for (i in seq_len(e_shnum) - 1) {
        sh_base <- i * e_shentsize
        sh_type <- read_uint(sh_bytes, sh_base + 4L, 4L, little)
        if (sh_type == 6) {
          dyn_indices <- c(dyn_indices, as.integer(i))
        }
      }

      if (!length(dyn_indices)) {
        return(character(0))
      }

      needed <- character(0)
      for (idx in dyn_indices) {
        sh_base <- idx * e_shentsize
        sh_offset <- read_uint(sh_bytes, sh_base + off_pos, field_bytes, little)
        sh_size <- read_uint(sh_bytes, sh_base + size_pos, field_bytes, little)
        sh_link <- read_uint(sh_bytes, sh_base + link_pos, 4L, little)

        if (
          sh_link < 0 ||
            sh_link >= e_shnum ||
            sh_size <= 0 ||
            (sh_size %% dyn_entry_size) != 0 ||
            sh_size > .Machine$integer.max ||
            (sh_offset + sh_size) > file_size
        ) {
          return(NULL)
        }

        str_base <- sh_link * e_shentsize
        str_type <- read_uint(sh_bytes, str_base + 4L, 4L, little)
        if (str_type != 3) {
          return(NULL)
        }
        str_off <- read_uint(sh_bytes, str_base + off_pos, field_bytes, little)
        str_size <- read_uint(sh_bytes, str_base + size_pos, field_bytes, little)
        if (
          str_size <= 0 ||
            str_size > .Machine$integer.max ||
            (str_off + str_size) > file_size
        ) {
          return(NULL)
        }

        seek(con, where = str_off, origin = "start")
        dynstr <- readBin(con, what = "raw", n = as.integer(str_size))
        if (length(dynstr) != str_size) {
          return(NULL)
        }

        seek(con, where = sh_offset, origin = "start")
        dyn_bytes <- readBin(con, what = "raw", n = as.integer(sh_size))
        if (length(dyn_bytes) != sh_size) {
          return(NULL)
        }

        pos <- 0
        found_null <- FALSE
        while (pos + dyn_entry_size <= length(dyn_bytes)) {
          d_tag <- read_uint(dyn_bytes, pos, field_bytes, little)
          d_val <- read_uint(dyn_bytes, pos + field_bytes, field_bytes, little)
          if (d_tag == 0) {
            found_null <- TRUE
            break
          }
          if (d_tag == 1) {
            if (d_val < 0 || d_val >= length(dynstr)) {
              return(NULL)
            }
            start_idx <- d_val + 1L
            rel_nul <- which(dynstr[start_idx:length(dynstr)] == as.raw(0x00))
            if (!length(rel_nul)) {
              return(NULL)
            }
            if (rel_nul[1L] > 1L) {
              end_idx <- start_idx + rel_nul[1L] - 2L
              needed <- c(needed, rawToChar(dynstr[start_idx:end_idx]))
            }
          }
          pos <- pos + dyn_entry_size
        }
        if (!found_null) {
          return(NULL)
        }
      }

      unique(needed)
    },
    error = function(e) NULL
  )
}

#' @noRd
linux_binaries_need_tbb <- function(dest_dir) {
  if (!is.character(dest_dir) || length(dest_dir) != 1L || !dir.exists(dest_dir)) {
    return(NA)
  }

  bins <- list.files(
    dest_dir,
    pattern = "^osrm-(routed|extract|contract|partition|customize|datastore|components)$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  bins <- bins[!dir.exists(bins)]
  if (!length(bins)) {
    return(NA)
  }

  libs <- list.files(
    dest_dir,
    pattern = "\\.so(\\.[0-9]+)*$",
    full.names = TRUE,
    ignore.case = TRUE
  )
  libs <- libs[!dir.exists(libs)]

  targets <- unique(c(bins, libs))

  any_unparsed <- FALSE
  for (target in targets) {
    needed <- read_elf_needed_libs(target)
    if (is.null(needed)) {
      any_unparsed <- TRUE
    } else if (any(grepl("^libtbb", needed, ignore.case = TRUE, useBytes = TRUE))) {
      return(TRUE)
    }
  }

  if (any_unparsed) {
    return(NA)
  }
  FALSE
}

#' @noRd
maybe_install_linux_v6_runtime <- function(
  version,
  platform,
  dest_dir,
  quiet = FALSE
) {
  if (!identical(platform$os, "linux")) {
    return(invisible(NULL))
  }

  if (
    identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries")
  ) {
    return(invisible(NULL))
  }

  if (!version_at_least(version, "v6.0.0")) {
    return(invisible(NULL))
  }

  if (isFALSE(linux_binaries_need_tbb(dest_dir))) {
    return(invisible(NULL))
  }

  ensure_linux_tbb_runtime(dest_dir, platform, quiet = quiet)
}

#' @noRd
install_windows_v6_runtime <- function(dest_dir, quiet = FALSE) {
  if (!quiet) {
    message("Fetching additional Windows runtime dependencies (TBB, BZip2)...")
  }

  tbb_url <- paste0(
    "https://github.com/uxlfoundation/oneTBB/releases/download/v2022.3.0/",
    "oneapi-tbb-2022.3.0-win.zip"
  )
  download_zip_asset(
    url = tbb_url,
    member_path = "oneapi-tbb-2022.3.0/redist/intel64/vc14/tbb12.dll",
    dest_path = file.path(dest_dir, "tbb12.dll"),
    sha256 = "e1b2373f25558bf47d16b4c89cf0a31e6689aaf7221400d209e8527afc7c9eee",
    quiet = quiet
  )
  if (!quiet) {
    message("  - Installed tbb12.dll")
  }

  bzip_url <- paste0(
    "https://github.com/philr/bzip2-windows/releases/download/v1.0.8.0/",
    "bzip2-dll-1.0.8.0-win-x64.zip"
  )
  download_zip_asset(
    url = bzip_url,
    member_path = "libbz2.dll",
    dest_path = file.path(dest_dir, "bz2.dll"),
    sha256 = "50340fece047960f49cf869034c778ff9f6af27dde2f1ea9773cd89ddb326254",
    quiet = quiet
  )
  if (!quiet) {
    message("  - Installed bz2.dll")
  }

  invisible(dest_dir)
}

#' @noRd
maybe_install_macos_v6_runtime <- function(
  version,
  platform,
  dest_dir,
  quiet = FALSE
) {
  if (!identical(platform$os, "darwin")) {
    return(invisible(NULL))
  }

  if (
    identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries")
  ) {
    return(invisible(NULL))
  }

  if (!version_at_least(version, "v6.0.0")) {
    return(invisible(NULL))
  }

  ensure_macos_tbb_runtime(dest_dir, platform, quiet = quiet)
  patch_macos_bzip2_rpath(dest_dir, quiet = quiet)
}

#' @noRd
ensure_linux_tbb_runtime <- function(
  dest_dir,
  platform,
  reference_version = "v5.27.1",
  quiet = FALSE
) {
  required_libs <- c(
    "libtbbmalloc.so.2.3",
    "libtbbmalloc.so.2",
    "libtbbmalloc.so",
    "libtbbmalloc_proxy.so.2.3",
    "libtbbmalloc_proxy.so.2",
    "libtbbmalloc_proxy.so",
    "libtbb.so.12.3",
    "libtbb.so.12",
    "libtbb.so"
  )

  missing_libs <- required_libs[
    !file.exists(file.path(dest_dir, required_libs))
  ]
  if (length(missing_libs)) {
    if (!quiet) {
      message(
        "Fetching Linux TBB runtime components from OSRM release ",
        reference_version,
        "..."
      )
    }
  } else {
    if (!quiet) {
      message(
        "Refreshing Linux TBB runtime components from OSRM release ",
        reference_version,
        "..."
      )
    }
  }

  release_info <- get_release_by_tag(
    reference_version,
    repo = "Project-OSRM/osrm-backend"
  )
  asset_url <- find_asset_url(release_info, platform)

  tmp_tar <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(tmp_tar), add = TRUE)

  tryCatch(
    {
      req <- httr2::req_retry(httr2::request(asset_url), max_tries = 3)
      httr2::req_perform(req, path = tmp_tar)
    },
    error = function(e) {
      stop(
        "Failed to download Linux TBB runtime from OSRM release ",
        reference_version,
        ": ",
        e$message,
        call. = FALSE
      )
    }
  )

  tmp_extract_dir <- tempfile()
  dir.create(tmp_extract_dir)
  on.exit(unlink(tmp_extract_dir, recursive = TRUE), add = TRUE)

  status <- tryCatch(
    {
      if (quiet) {
        suppressWarnings(utils::untar(tmp_tar, exdir = tmp_extract_dir))
      } else {
        utils::untar(tmp_tar, exdir = tmp_extract_dir)
      }
    },
    error = function(e) {
      stop(
        "Failed to extract OSRM release ",
        reference_version,
        " while retrieving Linux TBB runtime: ",
        e$message,
        call. = FALSE
      )
    }
  )

  if (!is.null(status) && status != 0) {
    stop(
      "Failed to extract OSRM release ",
      reference_version,
      " while retrieving Linux TBB runtime: tar returned exit code ",
      status,
      call. = FALSE
    )
  }

  extracted_files <- list.files(
    tmp_extract_dir,
    recursive = TRUE,
    full.names = TRUE
  )

  locate_lib <- function(lib) {
    matches <- extracted_files[
      tolower(basename(extracted_files)) == tolower(lib)
    ]
    if (!length(matches)) {
      return(NA_character_)
    }
    matches[[1]]
  }

  lib_sources <- vapply(required_libs, locate_lib, FUN.VALUE = character(1))

  if (anyNA(lib_sources)) {
    missing <- required_libs[is.na(lib_sources)]
    stop(
      "Could not locate required Linux TBB libraries in OSRM release ",
      reference_version,
      ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  dest_paths <- file.path(dest_dir, required_libs)
  copied <- mapply(
    function(src, dest) {
      if (is.na(src)) {
        return(TRUE)
      }
      file.copy(src, dest, overwrite = TRUE)
    },
    lib_sources,
    dest_paths,
    USE.NAMES = FALSE
  )

  if (!all(copied)) {
    stop(
      "Failed to copy one or more Linux TBB runtime libraries into ",
      dest_dir,
      call. = FALSE
    )
  }

  Sys.chmod(dest_paths, mode = "0644", use_umask = FALSE)

  invisible(dest_dir)
}

#' @noRd
ensure_macos_tbb_runtime <- function(
  dest_dir,
  platform,
  reference_version = "v5.27.1",
  quiet = FALSE
) {
  required_libs <- c(
    "libtbbmalloc.dylib",
    "libtbbmalloc.2.3.dylib",
    "libtbbmalloc_proxy.2.3.dylib",
    "libtbb.dylib",
    "libtbb.12.3.dylib",
    "libtbbmalloc.2.dylib",
    "libtbbmalloc_proxy.dylib",
    "libtbbmalloc_proxy.2.dylib",
    "libtbb.12.dylib"
  )

  missing_libs <- required_libs[
    !file.exists(file.path(dest_dir, required_libs))
  ]
  if (length(missing_libs)) {
    if (!quiet) {
      message(
        "Fetching macOS TBB runtime components from OSRM release ",
        reference_version,
        "..."
      )
    }
  } else {
    if (!quiet) {
      message(
        "Refreshing macOS TBB runtime components from OSRM release ",
        reference_version,
        "..."
      )
    }
  }

  release_info <- get_release_by_tag(
    reference_version,
    repo = "Project-OSRM/osrm-backend"
  )
  asset_url <- find_asset_url(release_info, platform)

  tmp_tar <- tempfile(fileext = ".tar.gz")
  on.exit(unlink(tmp_tar), add = TRUE)

  tryCatch(
    {
      req <- httr2::req_retry(httr2::request(asset_url), max_tries = 3)
      httr2::req_perform(req, path = tmp_tar)
    },
    error = function(e) {
      stop(
        "Failed to download macOS TBB runtime from OSRM release ",
        reference_version,
        ": ",
        e$message,
        call. = FALSE
      )
    }
  )

  tmp_extract_dir <- tempfile()
  dir.create(tmp_extract_dir)
  on.exit(unlink(tmp_extract_dir, recursive = TRUE), add = TRUE)

  status <- tryCatch(
    {
      if (quiet) {
        suppressWarnings(utils::untar(tmp_tar, exdir = tmp_extract_dir))
      } else {
        utils::untar(tmp_tar, exdir = tmp_extract_dir)
      }
    },
    error = function(e) {
      stop(
        "Failed to extract OSRM release ",
        reference_version,
        " while retrieving macOS TBB runtime: ",
        e$message,
        call. = FALSE
      )
    }
  )

  if (!is.null(status) && status != 0) {
    stop(
      "Failed to extract OSRM release ",
      reference_version,
      " while retrieving macOS TBB runtime: tar returned exit code ",
      status,
      call. = FALSE
    )
  }

  extracted_files <- list.files(
    tmp_extract_dir,
    recursive = TRUE,
    full.names = TRUE
  )

  locate_lib <- function(lib) {
    matches <- extracted_files[
      tolower(basename(extracted_files)) == tolower(lib)
    ]
    if (!length(matches)) {
      return(NA_character_)
    }
    matches[[1]]
  }

  lib_sources <- vapply(required_libs, locate_lib, FUN.VALUE = character(1))

  if (anyNA(lib_sources)) {
    missing <- required_libs[is.na(lib_sources)]
    stop(
      "Could not locate required TBB libraries in OSRM release ",
      reference_version,
      ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  dest_paths <- file.path(dest_dir, required_libs)
  copied <- mapply(
    function(src, dest) {
      if (is.na(src)) {
        return(TRUE)
      }
      file.copy(src, dest, overwrite = TRUE)
    },
    lib_sources,
    dest_paths,
    USE.NAMES = FALSE
  )

  if (!all(copied)) {
    stop(
      "Failed to copy one or more macOS TBB runtime libraries into ",
      dest_dir,
      call. = FALSE
    )
  }

  if (!quiet) {
    message("Installed macOS TBB runtime libraries.")
  }
  invisible(dest_dir)
}

#' @noRd
patch_macos_bzip2_rpath <- function(dest_dir, quiet = FALSE) {
  tool_path <- Sys.which("install_name_tool")
  if (!nzchar(tool_path)) {
    stop(
      "Required tool 'install_name_tool' not found in PATH; cannot rewrite macOS BZip2 linkage.",
      call. = FALSE
    )
  }

  binaries <- file.path(
    dest_dir,
    c(
      "osrm-routed",
      "osrm-partition",
      "osrm-extract",
      "osrm-datastore",
      "osrm-customize",
      "osrm-contract",
      "osrm-components"
    )
  )
  binaries <- binaries[file.exists(binaries)]

  if (!length(binaries)) {
    if (!quiet) {
      warning(
        "No OSRM executables found to patch in ",
        dest_dir,
        call. = FALSE
      )
    }
    return(invisible(dest_dir))
  }

  if (!quiet) {
    message("Updating macOS BZip2 linkage...")
  }
  for (bin in binaries) {
    status <- system2(
      tool_path,
      args = c(
        "-change",
        "@rpath/libbz2.1.dylib",
        "/usr/lib/libbz2.1.0.dylib",
        bin
      )
    )

    if (!identical(status, 0L)) {
      stop(
        sprintf(
          "install_name_tool failed for '%s' with exit status %s.",
          basename(bin),
          status
        ),
        call. = FALSE
      )
    }
  }

  invisible(dest_dir)
}

#' @noRd
version_at_least <- function(version, minimum) {
  normalize_version <- function(x) {
    if (is.null(x) || !length(x)) {
      return(NA_character_)
    }
    x <- as.character(x)[1]
    x <- trimws(x)
    if (!nzchar(x)) {
      return(NA_character_)
    }
    x <- tolower(x)
    sub("^v", "", x)
  }

  v_norm <- normalize_version(version)
  min_norm <- normalize_version(minimum)

  if (anyNA(c(v_norm, min_norm))) {
    return(FALSE)
  }

  cmp <- tryCatch(
    suppressWarnings(utils::compareVersion(v_norm, min_norm)),
    error = function(e) NA_integer_
  )

  if (is.na(cmp)) {
    return(FALSE)
  }

  cmp >= 0
}

#' @noRd
# Download a zip archive, verify its checksum, and extract a single file.
download_zip_asset <- function(
  url,
  member_path,
  dest_path,
  sha256 = NULL,
  quiet = FALSE
) {
  member_path <- gsub("^/+", "", member_path)
  normalized_member <- gsub("\\\\", "/", member_path)

  tmp_zip <- tempfile(fileext = ".zip")
  on.exit(unlink(tmp_zip), add = TRUE)

  req <- httr2::req_retry(httr2::request(url), max_tries = 3)
  tryCatch(
    httr2::req_perform(req, path = tmp_zip),
    error = function(e) {
      stop(
        sprintf("Failed to download '%s': %s", url, e$message),
        call. = FALSE
      )
    }
  )

  if (!is.null(sha256) && nzchar(sha256)) {
    if (!requireNamespace("digest", quietly = TRUE)) {
      stop(
        "Package 'digest' is required to verify download checksums.",
        call. = FALSE
      )
    }
    expected <- tolower(gsub("[^0-9a-f]", "", sha256))
    actual <- digest::digest(file = tmp_zip, algo = "sha256", serialize = FALSE)
    if (!identical(actual, expected)) {
      stop(
        sprintf(
          "SHA-256 checksum mismatch for '%s'. Expected %s but got %s.",
          basename(url),
          expected,
          actual
        ),
        call. = FALSE
      )
    }
  }

  contents <- if (quiet) {
    suppressWarnings(utils::unzip(tmp_zip, list = TRUE))
  } else {
    utils::unzip(tmp_zip, list = TRUE)
  }

  if (is.null(contents) || nrow(contents) == 0) {
    stop(
      sprintf("Archive '%s' did not contain any files.", basename(url)),
      call. = FALSE
    )
  }

  matches <- contents$Name[tolower(contents$Name) == tolower(normalized_member)]
  if (length(matches) == 0) {
    stop(
      sprintf(
        "Archive '%s' did not contain expected file '%s'.",
        basename(url),
        member_path
      ),
      call. = FALSE
    )
  }

  selected_member <- matches[[1]]

  tmp_extract <- tempfile()
  dir.create(tmp_extract)
  on.exit(unlink(tmp_extract, recursive = TRUE), add = TRUE)

  tryCatch(
    {
      if (quiet) {
        suppressWarnings(utils::unzip(
          tmp_zip,
          files = selected_member,
          exdir = tmp_extract
        ))
      } else {
        utils::unzip(tmp_zip, files = selected_member, exdir = tmp_extract)
      }
    },
    error = function(e) {
      stop(
        sprintf(
          "Failed to extract '%s' from archive '%s': %s",
          selected_member,
          basename(url),
          e$message
        ),
        call. = FALSE
      )
    }
  )

  parts <- strsplit(selected_member, "/", fixed = TRUE)[[1]]
  src_path <- do.call(file.path, c(list(tmp_extract), parts))

  if (!file.exists(src_path)) {
    stop(
      sprintf("Extraction did not produce expected file '%s'.", src_path),
      call. = FALSE
    )
  }

  dest_parent <- dirname(dest_path)
  if (!dir.exists(dest_parent)) {
    dir.create(dest_parent, recursive = TRUE, showWarnings = FALSE)
  }

  if (!file.copy(src_path, dest_path, overwrite = TRUE)) {
    stop(
      sprintf("Failed to copy '%s' to '%s'.", src_path, dest_path),
      call. = FALSE
    )
  }

  invisible(dest_path)
}

#' @noRd
handle_path_setting <- function(action, dir, quiet = FALSE) {
  if (action == "session") {
    set_path_session(dir, quiet)
  } else if (action == "project") {
    set_path_project(dir, quiet)
  }
  # If "none", do nothing
}

#' @noRd
set_path_session <- function(dir, quiet = FALSE) {
  path_sep <- .Platform$path.sep
  current_path <- Sys.getenv("PATH")

  path_elements <- strsplit(current_path, path_sep)[[1]]

  # On Windows, use forward slashes for consistent comparison
  # This handles issues with mixed separators and 8.3 short names
  if (.Platform$OS.type == "windows") {
    normalized_dir <- normalizePath(dir, mustWork = FALSE, winslash = "/")
    normalized_paths <- normalizePath(
      path_elements,
      mustWork = FALSE,
      winslash = "/"
    )
    cache_root <- normalizePath(
      osrm_default_install_root(),
      mustWork = FALSE,
      winslash = "/"
    )
    # Use "/" for cache_root_prefix to match the normalized paths
    cache_root_prefix <- paste0(cache_root, "/")
  } else {
    normalized_dir <- normalizePath(dir, mustWork = FALSE)
    normalized_paths <- normalizePath(path_elements, mustWork = FALSE)
    cache_root <- normalizePath(osrm_default_install_root(), mustWork = FALSE)
    cache_root_prefix <- paste0(cache_root, .Platform$file.sep)
  }

  # Helper function for path comparison (case-insensitive on Windows)
  paths_equal <- function(path1, path2) {
    if (.Platform$OS.type == "windows") {
      tolower(path1) == tolower(path2)
    } else {
      path1 == path2
    }
  }

  # Remove any paths that point to other versions in our cache directory
  # but keep system installations (homebrew, manual installs, etc.)
  paths_to_keep <- vapply(
    seq_along(path_elements),
    function(i) {
      norm_path <- normalized_paths[i]
      # Keep this path if:
      # 1. It's the directory we're installing to, OR
      # 2. It's not under our cache root (i.e., it's a system/homebrew install)
      if (paths_equal(norm_path, normalized_dir)) {
        return(TRUE)
      }
      # On Windows, use case-insensitive comparison for path prefix check
      if (.Platform$OS.type == "windows") {
        !startsWith(tolower(norm_path), tolower(cache_root_prefix))
      } else {
        !startsWith(norm_path, cache_root_prefix)
      }
    },
    logical(1)
  )

  filtered_paths <- path_elements[paths_to_keep]

  # Always prepend the new installation directory to the front
  # (even if it was already in the PATH, we want it first)
  first_path_matches <- if (length(normalized_paths) > 0) {
    paths_equal(normalized_paths[1], normalized_dir)
  } else {
    FALSE
  }

  if (!first_path_matches) {
    # Remove the dir if it's already present (to avoid duplicates)
    kept_normalized <- normalized_paths[paths_to_keep]
    paths_not_matching <- !vapply(
      kept_normalized,
      paths_equal,
      logical(1),
      path2 = normalized_dir
    )
    filtered_paths <- filtered_paths[paths_not_matching]
    new_path <- paste(c(normalized_dir, filtered_paths), collapse = path_sep)
    Sys.setenv(PATH = new_path)
    if (!quiet) {
      message(sprintf("Added '%s' to PATH for this session.", normalized_dir))
      message(
        "This session PATH change is intentional and is not reset automatically."
      )
    }
  } else if (!quiet) {
    message(sprintf("'%s' is already first in PATH.", normalized_dir))
  }
}

#' @noRd
set_path_project <- function(dir, quiet = FALSE) {
  r_profile_path <- file.path(getwd(), ".Rprofile")

  if (!quiet) {
    message("You chose to set the OSRM path for this project.")
    message("This will update the following file: ", r_profile_path)
    message("Run osrm_clear_path() to remove this package's PATH entry later.")
  }

  # Use forward slashes for cross-platform compatibility in the .Rprofile
  path_for_r <- normalizePath(dir, mustWork = FALSE, winslash = "/")

  comment_tag <- "#added-by-r-pkg-osrm.backend"
  line_to_add <- sprintf(
    'Sys.setenv(PATH = paste("%s", Sys.getenv("PATH"), sep = "%s")) %s',
    path_for_r,
    .Platform$path.sep,
    comment_tag
  )

  if (!file.exists(r_profile_path)) {
    if (!quiet) {
      message("Creating new .Rprofile file.")
    }
    writeLines(line_to_add, r_profile_path)
  } else {
    lines <- readLines(r_profile_path, warn = FALSE)
    has_tag <- grepl(comment_tag, lines, fixed = TRUE)

    if (any(has_tag)) {
      existing_dirs <- vapply(
        lines[has_tag],
        function(line) {
          match <- regmatches(line, regexec('paste\\("([^"]+)"', line))
          if (length(match[[1]]) >= 2) {
            # Normalize with forward slashes for consistent comparison
            normalizePath(match[[1]][2], mustWork = FALSE, winslash = "/")
          } else {
            ""
          }
        },
        character(1)
      )

      # Case-insensitive comparison on Windows
      is_same_path <- if (.Platform$OS.type == "windows") {
        tolower(path_for_r) %in% tolower(existing_dirs)
      } else {
        path_for_r %in% existing_dirs
      }

      if (any(is_same_path)) {
        if (!quiet) {
          message(
            ".Rprofile already contains this OSRM path configuration. No changes made."
          )
        }
        return(invisible())
      }

      if (!quiet) {
        message("Replacing old OSRM path configuration with new one.")
      }
      lines <- lines[!has_tag]
    } else {
      if (!quiet) {
        message("Appending configuration to existing .Rprofile.")
      }
    }

    # Add a newline for separation if the file doesn't end with one
    if (length(lines) > 0 && nzchar(lines[length(lines)])) {
      lines <- c(lines, "")
    }
    lines <- c(lines, line_to_add)
    writeLines(lines, r_profile_path)
  }

  if (!quiet) {
    message(
      "\nSuccessfully modified .Rprofile. Please restart R for the changes to take effect."
    )
  }
}

#' @noRd
get_expected_hash <- function(version, platform) {
  # We rely entirely on dynamic fetching for e-kotov/osrm-binaries
  # If a provider does not publish checksums (like Project-OSRM/osrm-backend),
  # this safely returns NA_character_ and skips validation.

  if (
    identical(getOption("osrm.backend.repository"), "e-kotov/osrm-binaries")
  ) {
    tar_filename <- get_osrm_archive_name(version, platform)

    # Prefer the GitHub Releases API asset digest when available.
    api_url <- sprintf(
      "https://api.github.com/repos/%s/releases/tags/%s",
      "e-kotov/osrm-binaries",
      version
    )
    tryCatch(
      {
        req <- httr2::request(api_url)
        resp <- httr2::req_perform(req)
        body <- httr2::resp_body_json(resp, simplifyVector = FALSE)
        hash <- get_release_asset_sha256(body, tar_filename)
        if (!is.na(hash)) {
          return(hash)
        }
      },
      error = function(e) {
        # Fall through to checksums.txt fallback on any API error
        NULL
      }
    )

    # Fallback: attempt to fetch checksums.txt from GitHub release (legacy path)
    checksum_url <- sprintf(
      "https://github.com/e-kotov/osrm-binaries/releases/download/%s/checksums.txt",
      version
    )
    tryCatch(
      {
        lines <- suppressWarnings(readLines(checksum_url, warn = FALSE))
        for (line in lines) {
          if (grepl(tar_filename, line, fixed = TRUE)) {
            hash <- strsplit(trimws(line), "\\s+")[[1]][1]
            return(hash)
          }
        }
      },
      error = function(e) NULL
    )
  }

  return(NA_character_)
}

get_osrm_archive_name <- function(version, platform) {
  if (identical(platform$os, "win32") && identical(platform$arch, "x64")) {
    return(sprintf("osrm-%s-win32-x64-Release.tar.gz", version))
  }

  sprintf("osrm-%s-%s-%s-Release.tar.gz", version, platform$os, platform$arch)
}

get_release_asset_sha256 <- function(release_info, asset_name) {
  assets <- release_info$assets
  if (is.null(assets) || length(assets) == 0) {
    return(NA_character_)
  }

  if (is.data.frame(assets)) {
    if (!all(c("name", "digest") %in% names(assets))) {
      return(NA_character_)
    }
    match <- which(as.character(assets$name) == asset_name)
    if (length(match) == 0) {
      return(NA_character_)
    }
    digest <- assets$digest[[match[[1]]]]
  } else {
    digest <- NA_character_
    for (asset in assets) {
      name <- asset$name
      if (is.null(name) || length(name) == 0) {
        next
      }
      if (identical(as.character(name)[[1]], asset_name)) {
        digest <- asset[["digest"]]
        break
      }
    }
  }

  if (is.null(digest) || length(digest) == 0) {
    return(NA_character_)
  }
  digest <- as.character(digest)[[1]]
  if (is.na(digest) || !grepl("^sha256:[[:xdigit:]]{64}$", digest)) {
    return(NA_character_)
  }

  tolower(sub("^sha256:", "", digest))
}
