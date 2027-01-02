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
  routed_dir <- normalizePath(
    dirname(resolve_osrm_bin("osrm-routed")),
    mustWork = TRUE,
    winslash = "/"
  )
  extract_dir <- normalizePath(
    dirname(resolve_osrm_bin("osrm-extract")),
    mustWork = TRUE,
    winslash = "/"
  )
  profile_path <- normalizePath(
    osrm_find_profile("car.lua"),
    mustWork = TRUE,
    winslash = "/"
  )

  if (.Platform$OS.type == "windows") {
    expected_dir <- tolower(expected_dir)
    routed_dir <- tolower(routed_dir)
    extract_dir <- tolower(extract_dir)
    profile_path <- tolower(profile_path)
  }

  expect_equal(routed_dir, expected_dir)
  expect_equal(extract_dir, expected_dir)
  expect_true(startsWith(profile_path, paste0(expected_dir, "/")))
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
        tryCatch(
          osrm_prepare_graph(
            map_official,
            profile = osrm_find_profile("car.lua"),
            verbosity = "NONE"
          ),
          error = identity
        )
      }
    )
    if (inherits(job_official, "error")) {
      message(
        sprintf(
          "Skipping %s because official binaries cannot prepare the test graph: %s",
          ver,
          conditionMessage(job_official)
        )
      )
      return(NULL)
    }
    expect_match(
      paste(
        system2(routed_official, "--version", stdout = TRUE, stderr = TRUE),
        collapse = "\n"
      ),
      sub("^v", "", ver),
      fixed = TRUE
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
    expect_match(
      paste(
        system2(routed_ours, "--version", stdout = TRUE, stderr = TRUE),
        collapse = "\n"
      ),
      sub("^v", "", ver),
      fixed = TRUE
    )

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

  skip_if_not(tested_any, "No cross-provider versions could prepare graphs")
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
        "Skipping OSRM %s darwin-x64 on macOS %d (requires Darwin 24+)",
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
      expect_match(
        paste(system2("file", routed_x64, stdout = TRUE), collapse = "\n"),
        "x86_64",
        fixed = TRUE
      )
      expect_match(
        paste(
          system2(routed_x64, "--version", stdout = TRUE, stderr = TRUE),
          collapse = "\n"
        ),
        sub("^v", "", ver),
        fixed = TRUE
      )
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
