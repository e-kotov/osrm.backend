find_installed_osrm_routed <- function(bin_dir) {
  routed <- list.files(
    bin_dir,
    pattern = "^osrm-routed(\\.exe)?$",
    full.names = TRUE,
    recursive = FALSE
  )
  routed <- routed[!dir.exists(routed)]
  expect_length(routed, 1L)
  normalizePath(routed[[1L]], mustWork = TRUE, winslash = "/")
}

expect_resolved_bin_dir <- function(bin_dir) {
  expected_dir <- normalizePath(bin_dir, mustWork = TRUE, winslash = "/")
  if (.Platform$OS.type == "windows") {
    expected_dir <- tolower(expected_dir)
  }

  tools <- c("osrm-routed", "osrm-extract", "osrm-partition", "osrm-customize")
  for (tool in tools) {
    tool_dir <- normalizePath(
      dirname(resolve_osrm_bin(tool)),
      mustWork = TRUE,
      winslash = "/"
    )
    if (.Platform$OS.type == "windows") {
      tool_dir <- tolower(tool_dir)
    }
    expect_equal(tool_dir, expected_dir)
  }

  profile_path <- normalizePath(
    osrm_find_profile("car.lua"),
    mustWork = TRUE,
    winslash = "/"
  )
  if (.Platform$OS.type == "windows") {
    profile_path <- tolower(profile_path)
  }

  expect_true(startsWith(profile_path, paste0(expected_dir, "/")))
}

probe_osrm_tool_version <- function(bin_path) {
  tryCatch(
    processx::run(bin_path, "--version", error_on_status = FALSE),
    error = function(e) {
      list(status = 1L, stdout = "", stderr = conditionMessage(e))
    }
  )
}

expect_reported_version <- function(probe, ver) {
  expect_equal(probe$status, 0L)
  out <- paste(probe$stdout, probe$stderr, sep = "\n")
  expected <- sub("^v", "", ver)
  escaped <- gsub(
    "([.|()\\^{}+$*?\\[\\]\\\\])",
    "\\\\\\1",
    expected,
    perl = TRUE
  )
  pattern <- paste0(
    "(^|[^0-9A-Za-z._-])v?",
    escaped,
    "($|[^0-9A-Za-z._-])"
  )
  expect_match(out, pattern, perl = TRUE)
}

test_that("Cross-provider compatibility works for latest versions", {
  skip_if_not(
    identical(Sys.getenv("RUN_OSRM_LIVE_TESTS"), "true"),
    "Live OSRM tests skipped"
  )

  # Use the package's bundled OSM fixture instead of downloading a map.
  test_map <- system.file(
    "extdata/cur.osm.pbf",
    package = "osrm.backend",
    mustWork = TRUE
  )

  old_repo <- options(osrm.backend.repository = "e-kotov/osrm-binaries")
  on.exit(options(old_repo), add = TRUE)
  test_versions <- osrm_check_available_versions(prereleases = FALSE)
  options(osrm.backend.repository = "Project-OSRM/osrm-backend")
  official_versions <- osrm_check_available_versions(prereleases = FALSE)
  options(old_repo)

  test_versions <- intersect(test_versions, official_versions)
  skip_if_not(
    length(test_versions) > 0,
    "No versions available from both providers"
  )

  tested_any <- FALSE
  route_url <- paste0(
    "http://127.0.0.1:5001/route/v1/car/",
    "-49.28,-25.44;-49.26,-25.42"
  )

  old_path <- Sys.getenv("PATH")
  withr::defer(Sys.setenv(PATH = old_path))

  query_route_with_binaries <- function(bin_dir, artifact, port, route_url) {
    routed_bin <- find_installed_osrm_routed(bin_dir)
    withr::local_options(list(osrm.routed.exec = routed_bin))
    expect_resolved_bin_dir(bin_dir)
    srv <- osrm_start(
      artifact,
      port = port,
      verbosity = "NONE"
    )
    withr::defer(try(osrm_stop(srv, quiet = TRUE), silent = TRUE))
    Sys.sleep(2)
    jsonlite::fromJSON(route_url)
  }

  run_compat_version <- function(ver) {
    dir_official <- tempfile()
    dir.create(dir_official)
    withr::defer(unlink(dir_official, recursive = TRUE))

    has_official <- tryCatch(
      {
        osrm_install(
          version = ver,
          osrm_binaries_provider = "official",
          dest_dir = dir_official,
          path_action = "none",
          quiet = TRUE
        )
        TRUE
      },
      error = function(e) {
        message(
          sprintf(
            "Skipping %s because official binaries failed to install: %s",
            ver,
            conditionMessage(e)
          )
        )
        FALSE
      }
    )
    if (!has_official) {
      return(NULL)
    }

    routed_official <- find_installed_osrm_routed(dir_official)

    ext <- if (.Platform$OS.type == "windows") ".exe" else ""
    tools <- c(
      "osrm-routed",
      "osrm-extract",
      "osrm-partition",
      "osrm-customize"
    )
    tool_paths <- file.path(dir_official, paste0(tools, ext))
    missing_tools <- tools[!file.exists(tool_paths)]
    for (tool in missing_tools) {
      expect_true(
        FALSE,
        info = sprintf("Missing official %s for %s", tool, ver)
      )
    }
    if (length(missing_tools) > 0L) {
      return(NULL)
    }

    routed_probe <- NULL
    for (i in seq_along(tools)) {
      tool <- tools[[i]]
      tool_path <- tool_paths[[i]]
      probe <- probe_osrm_tool_version(tool_path)
      if (!identical(as.integer(probe$status), 0L)) {
        message(sprintf(
          "Skipping %s because official %s cannot start on this host: %s",
          ver,
          tool,
          trimws(paste(probe$stdout, probe$stderr))
        ))
        return(NULL)
      }
      if (tool == "osrm-routed") {
        routed_probe <- probe
      }
    }

    expect_reported_version(routed_probe, ver)

    dir_ours <- tempfile()
    dir.create(dir_ours)
    withr::defer(unlink(dir_ours, recursive = TRUE))
    osrm_install(
      version = ver,
      osrm_binaries_provider = "default",
      dest_dir = dir_ours,
      path_action = "none",
      quiet = TRUE
    )
    routed_ours <- find_installed_osrm_routed(dir_ours)

    work_official <- tempfile()
    dir.create(work_official)
    withr::defer(unlink(work_official, recursive = TRUE))
    map_official <- file.path(work_official, "cur.osm.pbf")
    file.copy(test_map, map_official)

    job_official <- withr::with_options(
      list(osrm.routed.exec = routed_official),
      {
        expect_resolved_bin_dir(dir_official)
        osrm_prepare_graph(
          map_official,
          profile = osrm_find_profile("car.lua"),
          verbosity = "NONE"
        )
      }
    )

    res_ours <- query_route_with_binaries(
      dir_ours,
      job_official$osrm_job_artifact,
      port = 5001,
      route_url = route_url
    )
    Sys.sleep(1)

    work_ours <- tempfile()
    dir.create(work_ours)
    withr::defer(unlink(work_ours, recursive = TRUE))
    map_ours <- file.path(work_ours, "cur.osm.pbf")
    file.copy(test_map, map_ours)

    job_ours <- withr::with_options(
      list(osrm.routed.exec = routed_ours),
      {
        expect_resolved_bin_dir(dir_ours)
        osrm_prepare_graph(
          map_ours,
          profile = osrm_find_profile("car.lua"),
          verbosity = "NONE"
        )
      }
    )
    ours_probe <- probe_osrm_tool_version(routed_ours)
    expect_reported_version(ours_probe, ver)

    res_official <- query_route_with_binaries(
      dir_official,
      job_ours$osrm_job_artifact,
      port = 5001,
      route_url = route_url
    )

    list(res_ours = res_ours, res_official = res_official)
  }

  for (ver in test_versions) {
    res <- run_compat_version(ver)
    if (is.null(res)) {
      next
    }

    expect_equal(res$res_ours$code, "Ok")
    expect_equal(res$res_official$code, "Ok")
    expect_gt(nrow(res$res_ours$routes), 0)
    expect_gt(nrow(res$res_official$routes), 0)
    expect_equal(
      res$res_ours$routes$distance,
      res$res_official$routes$distance
    )
    expect_equal(
      res$res_ours$routes$duration,
      res$res_official$routes$duration
    )
    expect_equal(
      res$res_ours$routes$geometry,
      res$res_official$routes$geometry
    )
    tested_any <- TRUE
  }

  skip_if_not(
    tested_any,
    "No cross-provider versions could be installed and started on this host; see messages above"
  )
})

test_that("OSRM darwin-x64 releases run under Rosetta on Apple Silicon", {
  skip_if_not(
    identical(Sys.getenv("RUN_OSRM_LIVE_TESTS"), "true"),
    "Live OSRM tests skipped"
  )

  # Only run this test if we are actually on a macOS ARM64 platform
  platform <- get_platform_info()
  skip_if_not(
    identical(platform$os, "darwin") && identical(platform$arch, "arm64"),
    "Not on macOS arm64"
  )

  # Use the package's bundled OSM fixture instead of downloading a map.
  test_map <- system.file(
    "extdata/cur.osm.pbf",
    package = "osrm.backend",
    mustWork = TRUE
  )

  # Override arch to force download of x64 binary
  old_arch <- options(osrm.backend.override_arch = "x64")
  on.exit(options(old_arch), add = TRUE)

  x64_versions <- osrm_check_available_versions(prereleases = TRUE)
  skip_if_not(length(x64_versions) > 0, "No OSRM darwin-x64 releases available")

  darwin_version <- as.integer(gsub("\\..*", "", Sys.info()[["release"]]))

  for (ver in x64_versions) {
    if (
      !is.na(darwin_version) && darwin_version < 24 && !grepl("^v5\\.", ver)
    ) {
      message(sprintf(
        "Skipping OSRM %s darwin-x64 on Darwin %d (requires Darwin 24+)",
        ver,
        darwin_version
      ))
      next
    }

    local({
      message(sprintf("\n>>> ROSETTA TEST: OSRM %s darwin-x64 <<<", ver))

      install_dir <- file.path(
        tempdir(),
        paste0("osrm_rosetta_", gsub("\\.", "_", ver))
      )
      if (dir.exists(install_dir)) {
        unlink(install_dir, recursive = TRUE)
      }
      dir.create(install_dir, recursive = TRUE)
      withr::defer(unlink(install_dir, recursive = TRUE))

      osrm_install(
        version = ver,
        osrm_binaries_provider = "default",
        dest_dir = install_dir,
        path_action = "none",
        quiet = TRUE
      )

      routed_x64 <- find_installed_osrm_routed(install_dir)

      work_dir <- tempfile()
      dir.create(work_dir)
      withr::defer(unlink(work_dir, recursive = TRUE))
      version_map <- file.path(work_dir, "monaco.osm.pbf")
      file.copy(test_map, version_map)

      withr::local_options(list(osrm.routed.exec = routed_x64))
      expect_resolved_bin_dir(install_dir)
      file_res <- processx::run("file", routed_x64, error_on_status = FALSE)
      expect_equal(file_res$status, 0L)
      expect_match(file_res$stdout, "x86_64", fixed = TRUE)
      x64_probe <- probe_osrm_tool_version(routed_x64)
      expect_reported_version(x64_probe, ver)
      job_ours <- osrm_prepare_graph(
        version_map,
        profile = osrm_find_profile("car.lua"),
        verbosity = "NONE"
      )
      port <- sample(15000:25000, 1)
      server_ours <- osrm_start(
        job_ours$osrm_job_artifact,
        port = port,
        verbosity = "NONE"
      )
      withr::defer(try(osrm_stop(server_ours, quiet = TRUE), silent = TRUE))
      Sys.sleep(2)
      res <- jsonlite::fromJSON(sprintf(
        "http://127.0.0.1:%d/route/v1/car/-49.28,-25.44;-49.26,-25.42",
        port
      ))
      osrm_stop(server_ours, quiet = TRUE)

      expect_equal(res$code, "Ok")
      expect_gt(nrow(res$routes), 0)
    })
  }
})
