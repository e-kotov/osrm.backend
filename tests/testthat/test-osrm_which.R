# Tests for osrm_which.R

test_that("osrm_which returns correct structure", {
  skip_if_not_installed("processx")
  skip_on_cran()
  skip_if(Sys.which("osrm-routed") == "", "osrm-routed not available")

  result <- osrm_which(quiet = TRUE)

  expect_type(result, "list")
  expect_named(result, c("executable", "directory", "osrm_version", "logs"))
  expect_true(file.exists(result$executable))
  expect_true(dir.exists(result$directory))
})

test_that("osrm_which quiet parameter suppresses output", {
  skip_if_not_installed("processx")
  skip_on_cran()
  skip_if(Sys.which("osrm-routed") == "", "osrm-routed not available")

  expect_silent(osrm_which(quiet = TRUE))
})

test_that("osrm_which non-quiet shows messages", {
  skip_if_not_installed("processx")
  skip_on_cran()
  skip_if(Sys.which("osrm-routed") == "", "osrm-routed not available")

  expect_message(
    osrm_which(quiet = FALSE),
    "OSRM installation directory"
  )
})

test_that("osrm_which errors when osrm-routed not found", {
  # This test works by temporarily setting an option to a non-existent path
  orig_opt <- getOption("osrm.routed.exec")
  on.exit(options(osrm.routed.exec = orig_opt))

  options(osrm.routed.exec = "definitely-not-a-real-osrm-executable-xyz123")

  expect_error(
    osrm_which(),
    "Cannot find '.*definitely-not-a-real-osrm-executable-xyz123'"
  )
})

test_that("osrm_which respects osrm.routed.exec option", {
  skip_if_not_installed("processx")

  orig_opt <- getOption("osrm.routed.exec")
  on.exit(options(osrm.routed.exec = orig_opt))

  # Set to a non-existent executable - should error
  options(osrm.routed.exec = "/custom/path/osrm-routed-fake")

  expect_error(
    osrm_which(),
    "Cannot find '.*osrm-routed-fake'"
  )
})

test_that("resolve_osrm_bin and osrm_find_profile prefer osrm.routed.exec over PATH", {
  dir_path <- withr::local_tempdir()
  dir_opt <- withr::local_tempdir()

  ext <- if (.Platform$OS.type == "windows") ".exe" else ""
  tools <- c("osrm-routed", "osrm-extract", "osrm-partition", "osrm-customize")
  tool_names <- paste0(tools, ext)

  create_stub_install <- function(dir) {
    tool_bins <- file.path(dir, tool_names)
    profile_dir <- file.path(dir, "profiles")
    profile_file <- file.path(profile_dir, "car.lua")

    dir.create(profile_dir, recursive = TRUE, showWarnings = FALSE)
    file.create(c(tool_bins, profile_file))
    if (.Platform$OS.type == "unix") {
      Sys.chmod(tool_bins, mode = "0755")
    }
  }

  create_stub_install(dir_path)
  create_stub_install(dir_opt)

  old_path <- Sys.getenv("PATH")
  new_path <- if (nzchar(old_path)) {
    paste(dir_path, old_path, sep = .Platform$path.sep)
  } else {
    dir_path
  }
  withr::local_envvar(list(PATH = new_path))
  withr::local_options(list(
    osrm.routed.exec = file.path(dir_opt, paste0("osrm-routed", ext))
  ))

  norm_path <- function(path) {
    out <- normalizePath(path, mustWork = TRUE, winslash = "/")
    if (.Platform$OS.type == "windows") tolower(out) else out
  }

  for (i in seq_along(tools)) {
    expect_equal(
      norm_path(resolve_osrm_bin(tools[[i]])),
      norm_path(file.path(dir_opt, tool_names[[i]]))
    )
  }
  expect_equal(
    norm_path(osrm_find_profile("car.lua")),
    norm_path(file.path(dir_opt, "profiles", "car.lua"))
  )
})
