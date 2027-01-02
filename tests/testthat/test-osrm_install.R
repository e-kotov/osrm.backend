# Tests for osrm_install.R - comprehensive coverage

# Test platform detection ----
test_that("get_platform_info detects Windows x86-64 machines", {
  fake_sys_info <- c(
    sysname = "Windows",
    machine = "x86-64"
  )

  platform <- get_platform_info(sys_info = fake_sys_info)

  expect_identical(platform, list(os = "win32", arch = "x64"))
})

test_that("get_platform_info detects Linux x86_64", {
  fake_sys_info <- c(
    sysname = "Linux",
    machine = "x86_64"
  )

  platform <- get_platform_info(sys_info = fake_sys_info)
  expect_identical(platform, list(os = "linux", arch = "x64"))
})

test_that("get_platform_info detects macOS arm64", {
  fake_sys_info <- c(
    sysname = "Darwin",
    machine = "arm64"
  )

  platform <- get_platform_info(sys_info = fake_sys_info)
  expect_identical(platform, list(os = "darwin", arch = "arm64"))
})

test_that("get_platform_info detects macOS x86_64", {
  fake_sys_info <- c(
    sysname = "Darwin",
    machine = "x86_64"
  )

  platform <- get_platform_info(sys_info = fake_sys_info)
  expect_identical(platform, list(os = "darwin", arch = "x64"))
})

test_that("get_platform_info handles alternative architecture names", {
  # Test amd64 -> x64
  platform <- get_platform_info(
    sys_info = c(sysname = "Linux", machine = "amd64")
  )
  expect_identical(platform$arch, "x64")

  # Test i386 -> x86
  platform <- get_platform_info(
    sys_info = c(sysname = "Linux", machine = "i386")
  )
  expect_identical(platform$arch, "x86")

  # Test i686 -> x86
  platform <- get_platform_info(
    sys_info = c(sysname = "Linux", machine = "i686")
  )
  expect_identical(platform$arch, "x86")

  # Test aarch64 -> arm64
  platform <- get_platform_info(
    sys_info = c(sysname = "Linux", machine = "aarch64")
  )
  expect_identical(platform$arch, "arm64")
})

test_that("get_platform_info respects override options", {
  # Store original options
  orig_os <- getOption("osrm.backend.override_os")
  orig_arch <- getOption("osrm.backend.override_arch")
  on.exit({
    options(osrm.backend.override_os = orig_os)
    options(osrm.backend.override_arch = orig_arch)
  })

  # Set overrides
  options(osrm.backend.override_os = "linux")
  options(osrm.backend.override_arch = "arm64")

  platform <- get_platform_info(
    sys_info = c(sysname = "Windows", machine = "x86_64")
  )

  expect_identical(platform, list(os = "linux", arch = "arm64"))
})

test_that("get_platform_info errors on unsupported platforms", {
  expect_error(
    get_platform_info(
      sys_info = c(sysname = "FreeBSD", machine = "x86_64")
    ),
    "not supported"
  )
})

test_that("get_platform_info errors on empty override options", {
  orig_os <- getOption("osrm.backend.override_os")
  on.exit(options(osrm.backend.override_os = orig_os))

  options(osrm.backend.override_os = "")
  expect_error(
    get_platform_info(),
    "must be a non-empty string"
  )
})

# Test macOS version detection ----
test_that("get_macos_release_info detects macOS Sequoia", {
  fake_sys_info <- c(
    sysname = "Darwin",
    release = "24.0.0"
  )

  info <- get_macos_release_info(fake_sys_info)

  expect_identical(info$darwin_major, 24L)
  expect_identical(info$marketing_version, "15")
  expect_identical(info$marketing_codename, "Sequoia")
  expect_true(info$meets_v6_requirement)
})

test_that("get_macos_release_info detects macOS Ventura", {
  fake_sys_info <- c(
    sysname = "Darwin",
    release = "22.6.0"
  )

  info <- get_macos_release_info(fake_sys_info)

  expect_identical(info$darwin_major, 22L)
  expect_identical(info$marketing_version, "13")
  expect_identical(info$marketing_codename, "Ventura")
  expect_false(info$meets_v6_requirement)
})

test_that("get_macos_release_info returns NA for non-Darwin systems", {
  fake_sys_info <- c(
    sysname = "Linux",
    release = "5.15.0"
  )

  info <- get_macos_release_info(fake_sys_info)

  expect_true(is.na(info$release))
  expect_true(is.na(info$darwin_major))
  expect_true(info$meets_v6_requirement) # Should be TRUE for non-macOS
})

# Test asset URL finding ----
test_that("find_asset_url prefers latest Node ABI for matching platform", {
  release_info <- list(
    tag_name = "v5.27.1",
    assets = list(
      list(
        name = "node_osrm-v5.27.1-node-v93-darwin-arm64-Release.tar.gz",
        browser_download_url = "https://example.com/node-v93"
      ),
      list(
        name = "node_osrm-v5.27.1-node-v108-darwin-arm64-Release.tar.gz",
        browser_download_url = "https://example.com/node-v108"
      )
    )
  )

  platform <- list(os = "darwin", arch = "arm64")

  selected <- find_asset_url(release_info, platform)
  expect_identical(selected, "https://example.com/node-v108")
})

test_that("find_asset_url selects asset without node version", {
  release_info <- list(
    tag_name = "v6.0.0",
    assets = list(
      list(
        name = "osrm-v6.0.0-linux-x64-Release.tar.gz",
        browser_download_url = "https://example.com/linux-x64"
      )
    )
  )

  platform <- list(os = "linux", arch = "x64")

  selected <- find_asset_url(release_info, platform)
  expect_identical(selected, "https://example.com/linux-x64")
})

test_that("find_asset_url errors when no matching asset", {
  release_info <- list(
    tag_name = "v5.27.1",
    assets = list(
      list(
        name = "node_osrm-v5.27.1-linux-x64-Release.tar.gz",
        browser_download_url = "https://example.com/linux"
      )
    )
  )

  platform <- list(os = "darwin", arch = "arm64")

  expect_error(
    find_asset_url(release_info, platform),
    "Could not find a compatible binary"
  )
})

# Test version comparison ----
test_that("version_at_least correctly compares versions", {
  expect_true(version_at_least("v26.4.1", "v6.0.0"))
  expect_true(version_at_least("v6.0.0", "v5.27.1"))
  expect_true(version_at_least("v6.0.0", "v6.0.0"))
  expect_false(version_at_least("v5.27.1", "v6.0.0"))
  expect_true(version_at_least("v6.1.0", "v6.0.0"))
})

test_that("version_at_least handles version tags without 'v'", {
  expect_true(version_at_least("6.0.0", "5.27.1"))
  expect_true(version_at_least("v6.0.0", "5.27.1"))
  expect_true(version_at_least("6.0.0", "v5.27.1"))
})

test_that("version_at_least handles invalid versions", {
  expect_false(version_at_least(NULL, "v6.0.0"))
  expect_false(version_at_least("v6.0.0", NULL))
  expect_false(version_at_least("", "v6.0.0"))
  expect_false(version_at_least("invalid", "v6.0.0"))
})

# Test release filtering ----
test_that("release_has_binaries detects binaries correctly", {
  release <- list(
    assets = list(
      list(name = "node_osrm-v5.27.1-node-v108-darwin-arm64-Release.tar.gz"),
      list(name = "node_osrm-v5.27.1-node-v108-linux-x64-Release.tar.gz")
    )
  )

  platform_darwin <- list(os = "darwin", arch = "arm64")
  platform_linux <- list(os = "linux", arch = "x64")
  platform_win <- list(os = "win32", arch = "x64")

  expect_true(release_has_binaries(release, platform_darwin))
  expect_true(release_has_binaries(release, platform_linux))
  expect_false(release_has_binaries(release, platform_win))
})

test_that("get_osrm_archive_name handles current artifact names", {
  expect_identical(
    get_osrm_archive_name(
      "v26.4.1",
      list(os = "linux", arch = "arm64")
    ),
    "osrm-v26.4.1-linux-arm64-Release.tar.gz"
  )
  expect_identical(
    get_osrm_archive_name(
      "v26.4.1",
      list(os = "win32", arch = "x64")
    ),
    "osrm-v26.4.1-win32-x64-Release.tar.gz"
  )
})

test_that("get_release_asset_sha256 reads GitHub release asset digests", {
  release <- list(
    assets = list(
      list(
        name = "osrm-v26.4.1-linux-x64-Release.tar.gz",
        digest = "sha256:BF50340B1BCFC5B2ADD49D935FFB16B6A21AD291FCE1552B9FBE20594AAC0194"
      ),
      list(
        name = "checksums.txt",
        digest = "sha256:d75508057dd93f0be0a8464d5adf93e86ebfdfde69a48e220a5f6bd1bd2e156d"
      )
    )
  )

  expect_identical(
    get_release_asset_sha256(
      release,
      "osrm-v26.4.1-linux-x64-Release.tar.gz"
    ),
    "bf50340b1bcfc5b2add49d935ffb16b6a21ad291fce1552b9fbe20594aac0194"
  )
})

test_that("get_release_asset_sha256 handles simplified asset data frames", {
  release <- list(
    assets = data.frame(
      name = c(
        "checksums.txt",
        "osrm-v26.4.1-win32-x64-Release.tar.gz"
      ),
      digest = c(
        "sha256:d75508057dd93f0be0a8464d5adf93e86ebfdfde69a48e220a5f6bd1bd2e156d",
        "sha256:26f1181b2dc20f10eb97d2fa50aa9845290d68ebffe47e7954a2e916c94ca347"
      )
    )
  )

  expect_identical(
    get_release_asset_sha256(
      release,
      "osrm-v26.4.1-win32-x64-Release.tar.gz"
    ),
    "26f1181b2dc20f10eb97d2fa50aa9845290d68ebffe47e7954a2e916c94ca347"
  )
})

test_that("get_release_asset_sha256 returns NA for missing or invalid digests", {
  expect_identical(
    get_release_asset_sha256(
      list(
        assets = list(list(
          name = "osrm-v26.4.1-linux-x64-Release.tar.gz",
          digest = "md5:bad"
        ))
      ),
      "osrm-v26.4.1-linux-x64-Release.tar.gz"
    ),
    NA_character_
  )
  expect_identical(
    get_release_asset_sha256(
      list(assets = list()),
      "osrm-v26.4.1-linux-x64-Release.tar.gz"
    ),
    NA_character_
  )
  expect_identical(
    get_release_asset_sha256(
      list(
        assets = list(
          list(name = "osrm-v26.4.1-linux-x64-Release.tar.gz"),
          list(
            digest = "sha256:bf50340b1bcfc5b2add49d935ffb16b6a21ad291fce1552b9fbe20594aac0194"
          )
        )
      ),
      "osrm-v26.4.1-linux-x64-Release.tar.gz"
    ),
    NA_character_
  )
})

# Test path helpers ----
test_that("osrm_default_install_root returns cache directory", {
  root <- osrm_default_install_root()
  expect_true(is.character(root))
  expect_true(nzchar(root))
  expect_true(grepl("osrm.backend", root, fixed = TRUE))
})

test_that("osrm_try_normalize_path handles valid paths", {
  path <- tempdir()
  normalized <- osrm_try_normalize_path(path)
  expect_true(is.character(normalized))
  expect_true(nzchar(normalized))
})

test_that("osrm_try_normalize_path handles errors gracefully", {
  path <- "/nonexistent/path/that/does/not/exist"
  normalized <- osrm_try_normalize_path(path)
  expect_identical(normalized, path)
})

test_that("osrm_is_install_dir detects valid installation", {
  # Create temporary directory with osrm-routed
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  file.create(file.path(tmp_dir, "osrm-routed"))

  expect_true(osrm_is_install_dir(tmp_dir))
})

test_that("osrm_is_install_dir returns FALSE for non-installation", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  expect_false(osrm_is_install_dir(tmp_dir))
  expect_false(osrm_is_install_dir(NULL))
  expect_false(osrm_is_install_dir(character(0)))
})

test_that("osrm_detect_installations finds valid installations", {
  # Create a mock install root
  tmp_root <- tempfile()
  dir.create(tmp_root)
  on.exit(unlink(tmp_root, recursive = TRUE))

  # Create two version directories
  v1_dir <- file.path(tmp_root, "v5.27.1")
  v2_dir <- file.path(tmp_root, "v6.0.0")
  dir.create(v1_dir)
  dir.create(v2_dir)

  file.create(file.path(v1_dir, "osrm-routed"))
  file.create(file.path(v2_dir, "osrm-routed"))

  installations <- osrm_detect_installations(tmp_root)

  expect_length(installations, 2)
  expect_true(all(grepl(
    "osrm-routed",
    list.files(installations, recursive = FALSE)
  )))
})

# Test PATH setting (without actually modifying PATH) ----
test_that("set_path_session adds directory to PATH", {
  orig_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = orig_path))

  tmp_dir <- tempdir()
  set_path_session(tmp_dir, quiet = TRUE)

  new_path <- Sys.getenv("PATH")
  path_elements <- strsplit(new_path, .Platform$path.sep)[[1]]
  first_path <- path_elements[1]

  # Normalize both paths for a robust comparison
  expected_norm <- normalizePath(tmp_dir, mustWork = FALSE)
  first_path_norm <- normalizePath(first_path, mustWork = FALSE)

  # On Windows, paths are case-insensitive
  if (.Platform$OS.type == "windows") {
    expect_equal(tolower(first_path_norm), tolower(expected_norm))
  } else {
    expect_equal(first_path_norm, expected_norm)
  }
})

test_that("set_path_session doesn't duplicate paths", {
  orig_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = orig_path))

  tmp_dir <- tempdir()
  set_path_session(tmp_dir)
  path_after_first <- Sys.getenv("PATH")

  set_path_session(tmp_dir)
  path_after_second <- Sys.getenv("PATH")

  expect_identical(path_after_first, path_after_second)
})

# Test .Rprofile manipulation ----
test_that("osrm_clear_path removes added paths from .Rprofile", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  orig_wd <- getwd()
  on.exit({
    setwd(orig_wd)
    unlink(tmp_dir, recursive = TRUE)
  })

  setwd(tmp_dir)

  # Create .Rprofile with our tag
  rprofile <- file.path(tmp_dir, ".Rprofile")
  writeLines(
    c(
      "# Some existing code",
      'Sys.setenv(PATH = paste("/some/path", Sys.getenv("PATH"), sep = ":")) #added-by-r-pkg-osrm.backend',
      "# More code"
    ),
    rprofile
  )

  result <- osrm_clear_path(quiet = TRUE)

  expect_true(result)
  lines <- readLines(rprofile)
  expect_false(any(grepl("#added-by-r-pkg-osrm.backend", lines, fixed = TRUE)))
  expect_true(any(grepl("Some existing code", lines, fixed = TRUE)))
})

test_that("osrm_clear_path handles missing .Rprofile", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  orig_wd <- getwd()
  on.exit({
    setwd(orig_wd)
    unlink(tmp_dir, recursive = TRUE)
  })

  setwd(tmp_dir)

  result <- osrm_clear_path(quiet = TRUE)
  expect_false(result)
})

test_that("osrm_clear_path handles .Rprofile without our tags", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  orig_wd <- getwd()
  on.exit({
    setwd(orig_wd)
    unlink(tmp_dir, recursive = TRUE)
  })

  setwd(tmp_dir)

  rprofile <- file.path(tmp_dir, ".Rprofile")
  writeLines("# Some code", rprofile)

  result <- osrm_clear_path(quiet = TRUE)
  expect_false(result)
})

# Test set_path_project ----
# Test set_path_project ----
test_that("set_path_project creates .Rprofile if missing", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  orig_wd <- getwd()
  on.exit({
    setwd(orig_wd)
    unlink(tmp_dir, recursive = TRUE)
  })

  setwd(tmp_dir)

  set_path_project(tempdir(), quiet = TRUE)

  rprofile <- file.path(tmp_dir, ".Rprofile")
  expect_true(file.exists(rprofile))
  lines <- readLines(rprofile)
  expect_true(any(grepl("#added-by-r-pkg-osrm.backend", lines, fixed = TRUE)))
})

test_that("set_path_project doesn't duplicate entries", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  orig_wd <- getwd()
  on.exit({
    setwd(orig_wd)
    unlink(tmp_dir, recursive = TRUE)
  })

  setwd(tmp_dir)

  set_path_project(tempdir(), quiet = TRUE)
  set_path_project(tempdir(), quiet = TRUE)

  rprofile <- file.path(tmp_dir, ".Rprofile")
  lines <- readLines(rprofile)
  count <- sum(grepl("#added-by-r-pkg-osrm.backend", lines, fixed = TRUE))
  expect_identical(count, 1L)
})

# Test handle_path_setting dispatcher ----
test_that("handle_path_setting calls correct function", {
  orig_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = orig_path))

  tmp_dir <- tempdir()

  # Test "session"
  handle_path_setting("session", tmp_dir, quiet = TRUE)
  new_path <- Sys.getenv("PATH")
  path_elements <- strsplit(new_path, .Platform$path.sep)[[1]]
  first_path <- path_elements[1]

  # Normalize for comparison
  expected_norm <- normalizePath(tmp_dir, mustWork = FALSE)
  first_path_norm <- normalizePath(first_path, mustWork = FALSE)

  if (.Platform$OS.type == "windows") {
    expect_equal(tolower(first_path_norm), tolower(expected_norm))
  } else {
    expect_equal(first_path_norm, expected_norm)
  }

  # Test "none" - should not error
  expect_silent(handle_path_setting(
    "none",
    tmp_dir,
    quiet = TRUE
  ))
})

# Test runtime installation helpers ----
test_that("maybe_install_windows_v6_runtime only runs on Windows", {
  platform_linux <- list(os = "linux", arch = "x64")
  expect_silent(
    maybe_install_windows_v6_runtime(
      "v6.0.0",
      platform_linux,
      tempdir()
    )
  )
})

test_that("maybe_install_linux_v6_runtime only runs on Linux for v6+", {
  platform_darwin <- list(os = "darwin", arch = "arm64")
  expect_silent(
    maybe_install_linux_v6_runtime(
      "v6.0.0",
      platform_darwin,
      tempdir()
    )
  )

  platform_linux <- list(os = "linux", arch = "x64")
  expect_silent(
    maybe_install_linux_v6_runtime(
      "v5.27.1",
      platform_linux,
      tempdir()
    )
  )
})

write_synthetic_elf <- function(
  path,
  needed_libs = character(),
  class = 2L,
  endian = "little",
  after_null_libs = character(),
  past_size_libs = character(),
  strtab_type = 3,
  terminate_dynstr = TRUE,
  bad_needed_offset = NULL,
  zero_shnum = FALSE,
  dyn_size_override = NULL,
  include_dt_null = TRUE
) {
  little <- identical(endian, "little")
  pack_uint <- function(val, nbytes) {
    bytes <- raw(nbytes)
    rem <- as.numeric(val)
    for (i in seq_len(nbytes)) {
      bytes[i] <- as.raw(rem %% 256)
      rem <- floor(rem / 256)
    }
    if (little) bytes else rev(bytes)
  }

  hdr_size <- if (class == 2L) 64L else 52L
  sh_size_each <- if (class == 2L) 64L else 40L
  field_bytes <- if (class == 2L) 8L else 4L
  off_pos <- if (class == 2L) 24L else 16L
  size_pos <- if (class == 2L) 32L else 20L
  link_pos <- if (class == 2L) 40L else 24L

  make_sh <- function(sh_type, sh_offset = 0, sh_size = 0, sh_link = 0) {
    sh <- raw(sh_size_each)
    sh[5L:8L] <- pack_uint(sh_type, 4L)
    sh[(off_pos + 1L):(off_pos + field_bytes)] <- pack_uint(
      sh_offset,
      field_bytes
    )
    sh[(size_pos + 1L):(size_pos + field_bytes)] <- pack_uint(
      sh_size,
      field_bytes
    )
    sh[(link_pos + 1L):(link_pos + 4L)] <- pack_uint(sh_link, 4L)
    sh
  }

  if (isTRUE(zero_shnum)) {
    body <- raw(0)
    sh_table <- raw(0)
    shnum <- 0L
  } else if (is.null(needed_libs)) {
    body <- raw(0)
    sh_table <- make_sh(0)
    shnum <- 1L
  } else {
    dynstr <- as.raw(0x00)
    add_str <- function(s) {
      off <- length(dynstr)
      dynstr <<- c(dynstr, charToRaw(s), as.raw(0x00))
      off
    }
    offsets <- vapply(needed_libs, add_str, numeric(1), USE.NAMES = FALSE)
    after_offsets <- vapply(
      after_null_libs,
      add_str,
      numeric(1),
      USE.NAMES = FALSE
    )
    past_offsets <- vapply(
      past_size_libs,
      add_str,
      numeric(1),
      USE.NAMES = FALSE
    )
    if (!isTRUE(terminate_dynstr) && length(dynstr) > 1L) {
      dynstr <- dynstr[-length(dynstr)]
    }

    # Include a tag with bit 31 set (0x80000001) before DT_NEEDED entries to
    # confirm unsigned integer decoding handles high-bit tags properly.
    dyn_entries <- list(
      c(pack_uint(2147483649, field_bytes), pack_uint(0, field_bytes))
    )
    for (off in offsets) {
      dyn_entries[[length(dyn_entries) + 1L]] <- c(
        pack_uint(1, field_bytes),
        pack_uint(off, field_bytes)
      )
    }
    if (!is.null(bad_needed_offset)) {
      dyn_entries[[length(dyn_entries) + 1L]] <- c(
        pack_uint(1, field_bytes),
        pack_uint(bad_needed_offset, field_bytes)
      )
    }
    if (isTRUE(include_dt_null) && !length(past_offsets)) {
      dyn_entries[[length(dyn_entries) + 1L]] <- c(
        pack_uint(0, field_bytes),
        pack_uint(0, field_bytes)
      )
    }
    for (off in after_offsets) {
      dyn_entries[[length(dyn_entries) + 1L]] <- c(
        pack_uint(1, field_bytes),
        pack_uint(off, field_bytes)
      )
    }
    dyn_bytes <- unlist(dyn_entries, use.names = FALSE)
    declared_dyn_size <- if (is.null(dyn_size_override)) {
      length(dyn_bytes)
    } else {
      dyn_size_override
    }

    extra_dyn <- raw(0)
    if (length(past_offsets)) {
      extra_entries <- lapply(past_offsets, function(off) {
        c(pack_uint(1, field_bytes), pack_uint(off, field_bytes))
      })
      extra_entries[[length(extra_entries) + 1L]] <- c(
        pack_uint(0, field_bytes),
        pack_uint(0, field_bytes)
      )
      extra_dyn <- unlist(extra_entries, use.names = FALSE)
    }

    dynstr_off <- hdr_size
    dyn_off <- dynstr_off + length(dynstr)
    body <- c(dynstr, dyn_bytes, extra_dyn)
    sh_table <- c(
      make_sh(0),
      make_sh(
        6,
        sh_offset = dyn_off,
        sh_size = declared_dyn_size,
        sh_link = 2
      ),
      make_sh(
        strtab_type,
        sh_offset = dynstr_off,
        sh_size = length(dynstr),
        sh_link = 0
      )
    )
    shnum <- 3L
  }

  shoff <- if (shnum == 0L) 0 else hdr_size + length(body)
  hdr <- raw(hdr_size)
  hdr[1L:4L] <- as.raw(c(0x7f, 0x45, 0x4c, 0x46))
  hdr[5L] <- as.raw(class)
  hdr[6L] <- as.raw(if (little) 1L else 2L)
  hdr[7L] <- as.raw(1L)

  if (class == 2L) {
    hdr[41L:48L] <- pack_uint(shoff, 8L)
    hdr[59L:60L] <- pack_uint(sh_size_each, 2L)
    hdr[61L:62L] <- pack_uint(shnum, 2L)
  } else {
    hdr[33L:36L] <- pack_uint(shoff, 4L)
    hdr[47L:48L] <- pack_uint(sh_size_each, 2L)
    hdr[49L:50L] <- pack_uint(shnum, 2L)
  }

  con <- file(path, "wb")
  on.exit(close(con), add = TRUE)
  writeBin(c(hdr, body, sh_table), con)
  invisible(path)
}

test_that("read_elf_needed_libs parses ELF variants and rejects invalid files", {
  tmp_dir <- withr::local_tempdir()

  elf64_tbb <- write_synthetic_elf(
    file.path(tmp_dir, "elf64_tbb"),
    c("libtbb.so.12", "libc.so.6"),
    class = 2L,
    endian = "little"
  )
  expect_equal(read_elf_needed_libs(elf64_tbb), c("libtbb.so.12", "libc.so.6"))

  elf64_notbb <- write_synthetic_elf(
    file.path(tmp_dir, "elf64_notbb"),
    c("libm.so.6", "libstdc++.so.6", "libc.so.6"),
    class = 2L,
    endian = "little"
  )
  expect_equal(
    read_elf_needed_libs(elf64_notbb),
    c("libm.so.6", "libstdc++.so.6", "libc.so.6")
  )

  elf64_static <- write_synthetic_elf(
    file.path(tmp_dir, "elf64_static"),
    needed_libs = NULL,
    class = 2L,
    endian = "little"
  )
  expect_equal(read_elf_needed_libs(elf64_static), character(0))

  elf32_le <- write_synthetic_elf(
    file.path(tmp_dir, "elf32_le"),
    c("libtbbmalloc.so.2", "libc.so.6"),
    class = 1L,
    endian = "little"
  )
  expect_equal(
    read_elf_needed_libs(elf32_le),
    c("libtbbmalloc.so.2", "libc.so.6")
  )

  elf32_be <- write_synthetic_elf(
    file.path(tmp_dir, "elf32_be"),
    c("libtbb.so.12", "libc.so.6"),
    class = 1L,
    endian = "big"
  )
  expect_equal(read_elf_needed_libs(elf32_be), c("libtbb.so.12", "libc.so.6"))

  elf64_be <- write_synthetic_elf(
    file.path(tmp_dir, "elf64_be"),
    c("libtbb.so.12", "libc.so.6"),
    class = 2L,
    endian = "big"
  )
  expect_equal(read_elf_needed_libs(elf64_be), c("libtbb.so.12", "libc.so.6"))

  # Entries after DT_NULL must be ignored
  elf64_after_null <- write_synthetic_elf(
    file.path(tmp_dir, "elf64_after_null"),
    needed_libs = c("libc.so.6"),
    after_null_libs = c("libtbb.so.12")
  )
  expect_equal(read_elf_needed_libs(elf64_after_null), "libc.so.6")

  # Entries past sh_size must not be read, and a declared dynamic section
  # lacking DT_NULL within sh_size must return NULL (checks exact section size
  # on ELF32 & ELF64).
  elf64_past_size <- write_synthetic_elf(
    file.path(tmp_dir, "elf64_past_size"),
    needed_libs = c("libc.so.6"),
    past_size_libs = c("libtbb.so.12"),
    class = 2L
  )
  expect_null(read_elf_needed_libs(elf64_past_size))

  elf32_past_size <- write_synthetic_elf(
    file.path(tmp_dir, "elf32_past_size"),
    needed_libs = c("libc.so.6"),
    past_size_libs = c("libtbb.so.12"),
    class = 1L
  )
  expect_null(read_elf_needed_libs(elf32_past_size))

  # Incomplete dynamic sections (size 0, non-multiple size, missing DT_NULL)
  elf_zero_dyn_size <- write_synthetic_elf(
    file.path(tmp_dir, "elf_zero_dyn_size"),
    needed_libs = c("libtbb.so.12"),
    dyn_size_override = 0
  )
  expect_null(read_elf_needed_libs(elf_zero_dyn_size))

  elf_misaligned_dyn_size <- write_synthetic_elf(
    file.path(tmp_dir, "elf_misaligned_dyn_size"),
    needed_libs = c("libtbb.so.12"),
    dyn_size_override = 1
  )
  expect_null(read_elf_needed_libs(elf_misaligned_dyn_size))

  elf_no_dt_null <- write_synthetic_elf(
    file.path(tmp_dir, "elf_no_dt_null"),
    needed_libs = c("libc.so.6"),
    include_dt_null = FALSE
  )
  expect_null(read_elf_needed_libs(elf_no_dt_null))

  # Malformed / truncated / stripped ELF files must return NULL (conservative fallback)
  elf_bad_offset <- write_synthetic_elf(
    file.path(tmp_dir, "elf_bad_offset"),
    needed_libs = c("libc.so.6"),
    bad_needed_offset = 9999
  )
  expect_null(read_elf_needed_libs(elf_bad_offset))

  elf_unterminated <- write_synthetic_elf(
    file.path(tmp_dir, "elf_unterminated"),
    needed_libs = c("libc.so.6"),
    terminate_dynstr = FALSE
  )
  expect_null(read_elf_needed_libs(elf_unterminated))

  elf_wrong_strtab <- write_synthetic_elf(
    file.path(tmp_dir, "elf_wrong_strtab"),
    needed_libs = c("libc.so.6"),
    strtab_type = 1
  )
  expect_null(read_elf_needed_libs(elf_wrong_strtab))

  elf_oversized_dyn <- write_synthetic_elf(
    file.path(tmp_dir, "elf_oversized_dyn"),
    needed_libs = c("libc.so.6"),
    dyn_size_override = 10000
  )
  expect_null(read_elf_needed_libs(elf_oversized_dyn))

  elf_zero_shnum <- write_synthetic_elf(
    file.path(tmp_dir, "elf_zero_shnum"),
    zero_shnum = TRUE
  )
  expect_null(read_elf_needed_libs(elf_zero_shnum))

  trunc_path <- file.path(tmp_dir, "elf_truncated")
  raw_valid <- readBin(elf64_tbb, "raw", n = file.info(elf64_tbb)$size)
  writeBin(raw_valid[seq_len(length(raw_valid) - 10L)], trunc_path)
  expect_null(read_elf_needed_libs(trunc_path))

  not_elf <- file.path(tmp_dir, "not_elf.txt")
  writeLines("not an elf binary", not_elf)
  expect_null(read_elf_needed_libs(not_elf))
  expect_null(read_elf_needed_libs(file.path(tmp_dir, "does_not_exist")))
})

test_that("linux_binaries_need_tbb classifies binary directories correctly", {
  tbb_dir <- withr::local_tempdir()
  write_synthetic_elf(file.path(tbb_dir, "osrm-routed"), c("libtbb.so.12"))
  expect_true(linux_binaries_need_tbb(tbb_dir))

  notbb_dir <- withr::local_tempdir()
  write_synthetic_elf(file.path(notbb_dir, "osrm-routed"), c("libc.so.6"))
  write_synthetic_elf(file.path(notbb_dir, "osrm-extract"), c("libm.so.6"))
  expect_false(linux_binaries_need_tbb(notbb_dir))

  static_dir <- withr::local_tempdir()
  write_synthetic_elf(file.path(static_dir, "osrm-routed"), needed_libs = NULL)
  expect_false(linux_binaries_need_tbb(static_dir))

  mixed_dir <- withr::local_tempdir()
  write_synthetic_elf(file.path(mixed_dir, "osrm-routed"), c("libc.so.6"))
  write_synthetic_elf(file.path(mixed_dir, "osrm-extract"), c("libtbb.so.12"))
  expect_true(linux_binaries_need_tbb(mixed_dir))

  empty_dir <- withr::local_tempdir()
  expect_identical(linux_binaries_need_tbb(empty_dir), NA)

  invalid_dir <- withr::local_tempdir()
  writeLines("not an elf", file.path(invalid_dir, "osrm-routed"))
  expect_identical(linux_binaries_need_tbb(invalid_dir), NA)

  malformed_elf_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(malformed_elf_dir, "osrm-routed"),
    needed_libs = c("libc.so.6"),
    bad_needed_offset = 9999
  )
  expect_identical(linux_binaries_need_tbb(malformed_elf_dir), NA)

  incomplete_dyn_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(incomplete_dyn_dir, "osrm-routed"),
    needed_libs = c("libtbb.so.12"),
    dyn_size_override = 1
  )
  expect_identical(linux_binaries_need_tbb(incomplete_dyn_dir), NA)

  bundled_lib_tbb_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(bundled_lib_tbb_dir, "osrm-routed"),
    c("libosrm.so.6", "libc.so.6")
  )
  write_synthetic_elf(
    file.path(bundled_lib_tbb_dir, "libosrm.so.6"),
    c("libtbb.so.12", "libc.so.6")
  )
  expect_true(linux_binaries_need_tbb(bundled_lib_tbb_dir))

  bundled_lib_notbb_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(bundled_lib_notbb_dir, "osrm-routed"),
    c("libosrm.so.6", "libc.so.6")
  )
  write_synthetic_elf(
    file.path(bundled_lib_notbb_dir, "libosrm.so.6"),
    c("libc.so.6")
  )
  expect_false(linux_binaries_need_tbb(bundled_lib_notbb_dir))

  bundled_lib_invalid_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(bundled_lib_invalid_dir, "osrm-routed"),
    c("libc.so.6")
  )
  writeLines(
    "not an elf",
    file.path(bundled_lib_invalid_dir, "libosrm.so.6")
  )
  expect_identical(linux_binaries_need_tbb(bundled_lib_invalid_dir), NA)
})

test_that("maybe_install_linux_v6_runtime skips TBB fetch when binaries do not link libtbb", {
  withr::local_options(
    list(osrm.backend.repository = "Project-OSRM/osrm-backend")
  )

  calls <- 0L
  testthat::local_mocked_bindings(
    ensure_linux_tbb_runtime = function(dest_dir, platform, quiet = FALSE) {
      calls <<- calls + 1L
      invisible(dest_dir)
    }
  )

  static_tbb_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(static_tbb_dir, "osrm-routed"),
    c("libm.so.6", "libstdc++.so.6", "libc.so.6")
  )
  maybe_install_linux_v6_runtime(
    "v26.10.0",
    list(os = "linux", arch = "arm64"),
    static_tbb_dir
  )
  maybe_install_linux_v6_runtime(
    "v26.10.0",
    list(os = "linux", arch = "x64"),
    static_tbb_dir
  )
  expect_equal(calls, 0L)

  dyn_tbb_dir <- withr::local_tempdir()
  write_synthetic_elf(
    file.path(dyn_tbb_dir, "osrm-routed"),
    c("libtbb.so.12", "libc.so.6")
  )
  maybe_install_linux_v6_runtime(
    "v6.0.0",
    list(os = "linux", arch = "x64"),
    dyn_tbb_dir
  )
  expect_equal(calls, 1L)

  empty_dir <- withr::local_tempdir()
  maybe_install_linux_v6_runtime(
    "v26.10.0",
    list(os = "linux", arch = "x64"),
    empty_dir
  )
  expect_equal(calls, 2L)
})

test_that("maybe_install_macos_v6_runtime only runs on macOS for v6+", {
  platform_linux <- list(os = "linux", arch = "x64")
  expect_silent(
    maybe_install_macos_v6_runtime(
      "v6.0.0",
      platform_linux,
      tempdir()
    )
  )

  platform_darwin <- list(os = "darwin", arch = "arm64")
  expect_silent(
    maybe_install_macos_v6_runtime(
      "v5.27.1",
      platform_darwin,
      tempdir()
    )
  )
})

# More edge cases for macOS detection
test_that("get_macos_release_info handles edge cases", {
  # Invalid release format
  info <- get_macos_release_info(
    c(sysname = "Darwin", release = "invalid")
  )
  expect_true(is.na(info$darwin_major))

  # Empty release
  info <- get_macos_release_info(
    c(sysname = "Darwin", release = "")
  )
  expect_true(is.na(info$darwin_major))

  # NULL sys_info
  info <- get_macos_release_info(NULL)
  expect_true(is.na(info$release))
})

# Test edge cases for platform detection
test_that("get_platform_info handles NULL and empty inputs", {
  expect_error(
    get_platform_info(sys_info = NULL),
    "not supported"
  )

  expect_error(
    get_platform_info(
      sys_info = c(sysname = "Linux", machine = "")
    ),
    "not supported"
  )
})

# Test get_platform_info with empty arch override
test_that("get_platform_info errors on empty arch override", {
  orig_arch <- getOption("osrm.backend.override_arch")
  on.exit(options(osrm.backend.override_arch = orig_arch))

  options(osrm.backend.override_arch = "")
  expect_error(
    get_platform_info(),
    "must be a non-empty string"
  )
})

# Test osrm_detect_installations with empty root
test_that("osrm_detect_installations handles non-existent root", {
  fake_root <- "/path/that/definitely/does/not/exist/anywhere"
  installations <- osrm_detect_installations(fake_root)
  expect_length(installations, 0)
})

# Test osrm_detect_installations with files (not directories)
test_that("osrm_detect_installations ignores files", {
  tmp_root <- tempfile()
  dir.create(tmp_root)
  on.exit(unlink(tmp_root, recursive = TRUE))

  # Create a file, not a directory
  file.create(file.path(tmp_root, "not-a-dir"))

  installations <- osrm_detect_installations(tmp_root)
  expect_length(installations, 0)
})

# Test osrm_is_install_dir with Windows executable
test_that("osrm_is_install_dir detects Windows installation", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  file.create(file.path(tmp_dir, "osrm-routed.exe"))

  expect_true(osrm_is_install_dir(tmp_dir))
})

# Test PATH management when switching between versions ----
test_that("set_path_session removes old cached versions and prioritizes new version", {
  orig_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = orig_path))

  # Use the actual cache root to match production behavior
  cache_root <- osrm_default_install_root()

  # Create two version directories in the cache
  v6_dir <- file.path(cache_root, "test_v6.0.0")
  v5_dir <- file.path(cache_root, "test_v5.27.1")
  dir.create(v6_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(v5_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(
    {
      unlink(v6_dir, recursive = TRUE)
      unlink(v5_dir, recursive = TRUE)
    },
    add = TRUE
  )

  # Create a system installation directory (outside cache)
  system_dir <- tempfile()
  dir.create(system_dir)
  on.exit(unlink(system_dir, recursive = TRUE), add = TRUE)

  # Add system installation to PATH first
  Sys.setenv(PATH = paste(system_dir, orig_path, sep = .Platform$path.sep))

  # Step 1: Add v6.0.0 to PATH
  set_path_session(v6_dir, quiet = TRUE)
  path_with_v6 <- Sys.getenv("PATH")
  path_elements <- strsplit(path_with_v6, .Platform$path.sep)[[1]]
  normalized_paths <- normalizePath(path_elements, mustWork = FALSE)
  v6_normalized <- normalizePath(v6_dir, mustWork = FALSE)

  # v6.0.0 should be first in PATH
  expect_identical(normalized_paths[1], v6_normalized)
  # System installation should still be in PATH
  expect_true(normalizePath(system_dir, mustWork = FALSE) %in% normalized_paths)

  # Step 2: Add v5.27.1 to PATH (simulating a version switch)
  set_path_session(v5_dir, quiet = TRUE)
  path_with_v5 <- Sys.getenv("PATH")
  path_elements <- strsplit(path_with_v5, .Platform$path.sep)[[1]]
  normalized_paths <- normalizePath(path_elements, mustWork = FALSE)
  v5_normalized <- normalizePath(v5_dir, mustWork = FALSE)

  # v5.27.1 should now be first in PATH
  expect_identical(normalized_paths[1], v5_normalized)
  # v6.0.0 should have been REMOVED (it's a cached version)
  expect_false(v6_normalized %in% normalized_paths)
  # System installation should still be in PATH
  expect_true(normalizePath(system_dir, mustWork = FALSE) %in% normalized_paths)
})

test_that("set_path_session preserves system installations when adding cached version", {
  orig_path <- Sys.getenv("PATH")
  on.exit(Sys.setenv(PATH = orig_path))

  # Use the actual cache root
  cache_root <- osrm_default_install_root()

  # Create cached version directory
  v6_dir <- file.path(cache_root, "test_v6.0.0_preserve")
  dir.create(v6_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(v6_dir, recursive = TRUE), add = TRUE)

  # Create multiple system installation directories
  homebrew_dir <- "/usr/local/bin" # Common homebrew location
  custom_dir <- tempfile()
  dir.create(custom_dir)
  on.exit(unlink(custom_dir, recursive = TRUE), add = TRUE)

  # Set up PATH with system installations
  Sys.setenv(
    PATH = paste(
      c(homebrew_dir, custom_dir, orig_path),
      collapse = .Platform$path.sep
    )
  )

  # Add cached version to PATH
  set_path_session(v6_dir, quiet = TRUE)
  new_path <- Sys.getenv("PATH")
  path_elements <- strsplit(new_path, .Platform$path.sep)[[1]]
  normalized_paths <- normalizePath(path_elements, mustWork = FALSE)

  # Cached version should be first
  expect_identical(
    normalized_paths[1],
    normalizePath(v6_dir, mustWork = FALSE)
  )

  # System installations should still be present
  expect_true(homebrew_dir %in% path_elements)
  expect_true(normalizePath(custom_dir, mustWork = FALSE) %in% normalized_paths)
})

test_that("set_path_project replaces old cached version with new one", {
  tmp_dir <- tempfile()
  dir.create(tmp_dir)
  orig_wd <- getwd()
  on.exit({
    setwd(orig_wd)
    unlink(tmp_dir, recursive = TRUE)
  })

  setwd(tmp_dir)

  # Create mock cache directories
  tmp_cache <- tempfile()
  dir.create(tmp_cache, recursive = TRUE)
  on.exit(unlink(tmp_cache, recursive = TRUE), add = TRUE)

  v6_dir <- file.path(tmp_cache, "v6.0.0")
  v5_dir <- file.path(tmp_cache, "v5.27.1")
  dir.create(v6_dir)
  dir.create(v5_dir)

  # Add v6.0.0 to .Rprofile
  set_path_project(v6_dir, quiet = TRUE)

  rprofile <- file.path(tmp_dir, ".Rprofile")
  lines <- readLines(rprofile)
  # Use forward slashes to match what set_path_project writes to .Rprofile
  expect_true(any(grepl(
    normalizePath(v6_dir, mustWork = FALSE, winslash = "/"),
    lines,
    fixed = TRUE
  )))

  # Now add v5.27.1 - it should replace v6.0.0
  set_path_project(v5_dir, quiet = TRUE)

  lines <- readLines(rprofile)
  # v5.27.1 should be in .Rprofile
  expect_true(any(grepl(
    normalizePath(v5_dir, mustWork = FALSE, winslash = "/"),
    lines,
    fixed = TRUE
  )))
  # v6.0.0 should NOT be in .Rprofile anymore
  expect_false(any(grepl(
    normalizePath(v6_dir, mustWork = FALSE, winslash = "/"),
    lines,
    fixed = TRUE
  )))
  # Should only have one osrm.backend line
  count <- sum(grepl("#added-by-r-pkg-osrm.backend", lines, fixed = TRUE))
  expect_identical(count, 1L)
})

# Integration tests with mocking would go here if we had a mocking framework
# For now, the actual osrm_install function is tested in the setup-osrm.R

# Test version validation logic ----
test_that("osrm_install handles check_tested correctly", {
  dummy_dest <- tempfile()
  dir.create(dummy_dest)
  on.exit(unlink(dummy_dest, recursive = TRUE))

  # Set up a dummy existing installation so osrm_install returns before downloading
  dir.create(file.path(dummy_dest, "profiles"), showWarnings = FALSE)
  bin_name <- if (.Platform$OS.type == "windows") "osrm-routed.exe" else "osrm-routed"
  file.create(file.path(dummy_dest, bin_name))

  testthat::local_mocked_bindings(
    osrm_check_available_versions = function(...) "v5.27.1"
  )

  # Test 1: check_tested = TRUE emits validation-status message
  expect_message(
    osrm_install(
      version = "v5.27.1",
      dest_dir = dummy_dest,
      check_tested = TRUE,
      force = FALSE,
      path_action = "none",
      quiet = FALSE
    ),
    "Validated OSRM versions"
  )

  # Test 2: check_tested = FALSE suppresses the validation-status message
  expect_no_message(
    osrm_install(
      version = "v5.27.1",
      dest_dir = dummy_dest,
      check_tested = FALSE,
      force = FALSE,
      path_action = "none",
      quiet = FALSE
    ),
    message = "Validated OSRM versions"
  )

  # Test 3: quiet = TRUE suppresses all messages
  expect_silent(
    osrm_install(
      version = "v5.27.1",
      dest_dir = dummy_dest,
      check_tested = TRUE,
      force = FALSE,
      path_action = "none",
      quiet = TRUE
    )
  )
})

test_that("osrm_install manual installation options work", {
  dummy_dest <- tempfile()
  dir.create(dummy_dest)
  on.exit(unlink(dummy_dest, recursive = TRUE))

  # Test missing file_path with default version fails locally before any network/platform lookup
  expect_error(
    osrm_install(
      dest_dir = dummy_dest,
      file_path = "nonexistent_file_path.tar.gz",
      quiet = TRUE
    ),
    "Provided file_path does not exist"
  )

  # Confirm destination directory is not created when file_path is missing
  nonexistent_dest <- file.path(tempfile(), "uncreated_dir")
  expect_false(dir.exists(nonexistent_dest))
  expect_error(
    osrm_install(
      dest_dir = nonexistent_dest,
      file_path = "nonexistent_file_path.tar.gz",
      quiet = TRUE
    ),
    "Provided file_path does not exist"
  )
  expect_false(dir.exists(nonexistent_dest))

  # Test scalar/format validation
  expect_error(
    osrm_install(
      dest_dir = dummy_dest,
      file_path = "",
      quiet = TRUE
    ),
    "non-empty character string"
  )

  expect_error(
    osrm_install(
      dest_dir = dummy_dest,
      download_url = "not-a-valid-url",
      quiet = TRUE
    ),
    "non-empty valid HTTP or HTTPS URL"
  )

  # Test rejection of simultaneous file_path and download_url
  expect_error(
    osrm_install(
      dest_dir = dummy_dest,
      file_path = "some_file.tar.gz",
      download_url = "https://example.com/fake.tar.gz",
      quiet = TRUE
    ),
    "either 'file_path' or 'download_url'"
  )

  # Test proving manual-install validation does not call version/API helpers
  testthat::local_mocked_bindings(
    osrm_check_latest_version = function(...) stop("Should not call osrm_check_latest_version"),
    osrm_check_available_versions = function(...) stop("Should not call osrm_check_available_versions"),
    get_all_releases = function(...) stop("Should not call get_all_releases"),
    get_release_by_tag = function(...) stop("Should not call get_release_by_tag")
  )
  expect_error(
    osrm_install(
      dest_dir = dummy_dest,
      file_path = "nonexistent_file_path.tar.gz",
      quiet = TRUE
    ),
    "Provided file_path does not exist"
  )

  # Test download_url error handling using mocked package-owned transfer helper
  testthat::local_mocked_bindings(
    download_archive_file = function(url, dest_file, ...) {
      stop("Failed to download file: simulated network failure", call. = FALSE)
    }
  )
  expect_error(
    osrm_install(
      dest_dir = dummy_dest,
      download_url = "https://example.com/fake.tar.gz",
      quiet = TRUE
    ),
    "Failed to download file"
  )
})

test_that("github API response classification and retry helpers work correctly", {
  # 1. Transient status classification
  resp_429 <- httr2::response(status_code = 429)
  resp_503 <- httr2::response(status_code = 503)
  resp_200 <- httr2::response(status_code = 200)
  resp_403_rate <- httr2::response(
    status_code = 403,
    headers = list("x-ratelimit-remaining" = "0")
  )
  resp_403_ord <- httr2::response(
    status_code = 403,
    headers = list("x-ratelimit-remaining" = "50")
  )
  resp_403_retry_short <- httr2::response(
    status_code = 403,
    headers = list("x-ratelimit-remaining" = "50", "retry-after" = "5")
  )
  resp_403_retry_long <- httr2::response(
    status_code = 403,
    headers = list("x-ratelimit-remaining" = "50", "retry-after" = "60")
  )

  expect_true(github_response_is_transient(resp_429))
  expect_true(github_response_is_transient(resp_503))
  expect_false(github_response_is_transient(resp_200))
  # Primary rate limit 403 is NOT transient (must not retry)
  expect_false(github_response_is_transient(resp_403_rate))
  # Ordinary 403 without Retry-After is NOT transient (must not retry)
  expect_false(github_response_is_transient(resp_403_ord))
  # 403 with short Retry-After <= 15 is transient
  expect_true(github_response_is_transient(resp_403_retry_short))
  # 403 with long Retry-After > 15 is NOT transient
  expect_false(github_response_is_transient(resp_403_retry_long))

  # 2. Retry-After header extraction
  expect_equal(github_response_retry_after(resp_403_retry_short), 5)
  expect_true(is.na(github_response_retry_after(resp_403_ord)))

  # 3. Error formatting
  cnd_rate <- structure(
    list(
      message = "HTTP 403 Forbidden.",
      resp = httr2::response(
        status_code = 403,
        headers = list(
          "x-ratelimit-remaining" = "0",
          "x-ratelimit-reset" = "1893456000"
        )
      )
    ),
    class = c("httr2_http_403", "httr2_http", "error", "condition")
  )
  cnd_ord <- structure(
    list(
      message = "HTTP 403 Forbidden.",
      resp = httr2::response(
        status_code = 403,
        headers = list(
          "x-ratelimit-remaining" = "50",
          "content-type" = "application/json"
        ),
        body = charToRaw('{"message": "Resource protected"}')
      )
    ),
    class = c("httr2_http_403", "httr2_http", "error", "condition")
  )
  cnd_429 <- structure(
    list(
      message = "HTTP 429 Too Many Requests.",
      resp = resp_429
    ),
    class = c("httr2_http_429", "httr2_http", "error", "condition")
  )
  cnd_503 <- structure(
    list(
      message = "HTTP 503 Service Unavailable.",
      resp = resp_503
    ),
    class = c("httr2_http_503", "httr2_http", "error", "condition")
  )
  cnd_trans <- structure(
    list(message = "Connection timeout"),
    class = c("simpleError", "error", "condition")
  )

  err_rate <- format_github_api_error(cnd_rate)
  expect_match(err_rate, "rate limit exceeded")
  expect_match(err_rate, "GITHUB_PAT")
  expect_match(err_rate, "2030-01-01")

  err_ord <- format_github_api_error(cnd_ord)
  expect_match(err_ord, "HTTP 403")
  expect_match(err_ord, "Resource protected")
  expect_match(err_ord, "GITHUB_PAT")

  expect_match(format_github_api_error(cnd_429), "HTTP 429")
  expect_match(format_github_api_error(cnd_503), "HTTP 503")
  expect_match(format_github_api_error(cnd_trans), "Connection timeout")

  # 4. github_api_request_with_retries error paths via mocked execute_github_request
  testthat::local_mocked_bindings(
    execute_github_request = function(req) {
      stop("Simulated DNS resolution failure", call. = FALSE)
    }
  )
  expect_error(
    github_api_request_with_retries("https://api.github.com/test", error_message = "Test API failed: "),
    "Test API failed: Simulated DNS resolution failure"
  )

  testthat::local_mocked_bindings(
    execute_github_request = function(req) {
      stop(cnd_rate)
    }
  )
  expect_error(
    github_api_request_with_retries("https://api.github.com/test"),
    "rate limit exceeded"
  )
})
