# R/osrm_server_registry.R  -- registry with tools::R_user_dir() and jsonlite JSON persistence

# Package-private state --------------------------------------------------------

.osrm_state <- new.env(parent = emptyenv())
.osrm_state$registry <- list() # id -> list(id, pid, port, prefix, algorithm, started_at, proc?)
.osrm_state$session_id <- NULL # Unique ID for this R session

# Small helpers ---------------------------------------------------------------

`%||%` <- function(a, b) {
  if (is.null(a) || (is.character(a) && length(a) == 1 && !nzchar(a))) b else a
}

.osrm_registry_dir <- function() {
  # CI/override first
  opt <- getOption("osrm.server.state_dir")
  if (!is.null(opt) && nzchar(opt)) {
    return(opt)
  }

  env <- Sys.getenv("OSRM_BACKEND_STATE_DIR", unset = "")
  if (nzchar(env)) {
    return(env)
  }

  # Non-interactive: tempdir() is safest to avoid collisions on CI
  if (!interactive()) {
    return(tempdir())
  }

  # Interactive: stable per-user cache dir (base R)
  tools::R_user_dir("osrm.backend", which = "cache")
}

.osrm_registry_path <- function() {
  # If session ID isn't set (shouldn't happen if loaded), generate one
  if (is.null(.osrm_state$session_id)) {
    .osrm_state$session_id <- sprintf(
      "session-%s-%s-%s", 
      Sys.getpid(), 
      format(Sys.time(), "%Y%m%d%H%M%OS3"),
      paste0(sample(c(0:9, letters), 6, replace = TRUE), collapse = "")
    )
  }
  file.path(.osrm_registry_dir(), paste0(.osrm_state$session_id, ".json"))
}

# Persistence (atomic JSON via jsonlite) --------------------------------------

.osrm_registry_save <- function() {
  dir <- .osrm_registry_dir()
  if (!dir.exists(dir)) {
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  }

  fn <- .osrm_registry_path()
  tmp <- paste0(fn, ".tmp")

  # Strip non-serializable fields (processx::process) before writing
  reg <- .osrm_state$registry
  reg_serializable <- lapply(reg, function(x) {
    x$proc <- NULL
    x
  })

  # Write JSON atomically
  jsonlite::write_json(reg_serializable, tmp, auto_unbox = TRUE, pretty = TRUE)
  ok <- suppressWarnings(file.rename(tmp, fn))
  if (!ok) {
    suppressWarnings(file.copy(tmp, fn, overwrite = TRUE))
    unlink(tmp, force = TRUE)
  }
}

.osrm_registry_load <- function() {
  fn <- .osrm_registry_path()
  if (!file.exists(fn)) {
    .osrm_state$registry <- list()
    return(invisible(NULL))
  }
  reg <- .osrm_read_registry_file(fn)
  .osrm_state$registry <- reg
  .osrm_cleanup_orphans() # Clean up dead processes in *this* session's registry
  invisible(NULL)
}

.osrm_read_registry_file <- function(fn) {
  reg <- try(jsonlite::read_json(fn, simplifyVector = TRUE), silent = TRUE)
  if (inherits(reg, "try-error") || !is.list(reg)) {
    return(list())
  }
  # Ensure list with names = ids when possible
  if (!is.null(names(reg)) && all(nzchar(names(reg)))) {
    return(reg)
  } else {
    idx <- vapply(
      reg,
      function(e) is.list(e) && length(e$id) == 1 && nzchar(e$id),
      logical(1)
    )
    if (any(idx)) {
      return(stats::setNames(
        reg[idx],
        vapply(reg[idx], `[[`, "", "id")
      ))
    }
  }
  list()
}

# Cross-session Management ----------------------------------------------------

# Scan all registry files in the cache dir to find servers from other sessions
.osrm_registry_scan_others <- function() {
  dir <- .osrm_registry_dir()
  if (!dir.exists(dir)) return(list())
  
  files <- list.files(dir, pattern = "^session-.*\\.json$", full.names = TRUE)
  current_fn <- .osrm_registry_path()
  
  # Exclude current session
  files <- setdiff(files, current_fn)
  
  all_external <- list()
  
  for (f in files) {
    reg <- .osrm_read_registry_file(f)
    if (length(reg)) {
      # Filter for alive processes only
      alive_reg <- list()
      has_alive <- FALSE
      for (entry in reg) {
        if (!is.null(entry$pid) && .osrm_pid_is_running(entry$pid, require_osrm = TRUE)) {
          # Mark as external from registry
          entry$is_external_registry <- TRUE 
          alive_reg[[entry$id]] <- entry
          has_alive <- TRUE
        }
      }
      if (has_alive) {
        all_external <- c(all_external, alive_reg)
        # If the owner R session is dead, we can safely prune the file on disk
        if (has_alive && length(alive_reg) < length(reg)) {
          owner_pid <- as.integer(sub("^session-([0-9]+)-.*", "\\1", basename(f)))
          if (!is.na(owner_pid) && !.osrm_pid_is_running(owner_pid)) {
            # Strip the temporary flag before saving
            save_reg <- lapply(alive_reg, function(x) {
              x$is_external_registry <- NULL
              x
            })
            # Atomic write to prevent race conditions
            tmp_f <- paste0(f, ".tmp-", Sys.getpid())
            try({
              jsonlite::write_json(save_reg, tmp_f, auto_unbox = TRUE, pretty = TRUE)
              file.rename(tmp_f, f)
            }, silent = TRUE)
            if (file.exists(tmp_f)) unlink(tmp_f)
          }
        }
      } else {
        # File contains only dead processes -> garbage collect it
        try(unlink(f), silent = TRUE)
      }
    } else {
      # Empty file -> garbage collect
      try(unlink(f), silent = TRUE)
    }
  }
  
  all_external
}

# Process utilities (ps optional) ---------------------------------------------

.osrm_has_ps <- function() {
  requireNamespace("ps", quietly = TRUE)
}

.osrm_pid_is_running <- function(pid, require_osrm = FALSE) {
  pid <- suppressWarnings(as.integer(pid))
  if (is.na(pid) || pid <= 0) {
    return(FALSE)
  }

  if (.osrm_has_ps()) {
    h <- try(ps::ps_handle(pid), silent = TRUE)
    if (inherits(h, "try-error")) {
      return(FALSE)
    }
    running <- tryCatch(ps::ps_is_running(h), error = function(...) FALSE)
    if (!isTRUE(running)) {
      return(FALSE)
    }
    if (isTRUE(require_osrm)) {
      pname <- tryCatch(ps::ps_name(h), error = function(...) NA_character_)
      if (is.character(pname) && length(pname) == 1L && !is.na(pname) && nzchar(pname)) {
        return(grepl("osrm-routed", pname, ignore.case = TRUE))
      }
      cmd <- tryCatch(ps::ps_cmdline(h), error = function(...) character())
      if (length(cmd) > 0L && nzchar(cmd[1])) {
        return(grepl("osrm-routed", basename(cmd[1]), ignore.case = TRUE))
      }
      return(FALSE)
    }
    return(TRUE)
  }

  # Without ps: best-effort
  if (.Platform$OS.type == "unix" && file.exists("/proc")) {
    if (!dir.exists(file.path("/proc", pid))) {
      return(FALSE)
    }
    if (isTRUE(require_osrm)) {
      comm <- tryCatch(
        readLines(file.path("/proc", pid, "comm"), n = 1L, warn = FALSE),
        error = function(...) character()
      )
      if (length(comm) == 1L && nzchar(comm)) {
        return(grepl("osrm-routed", comm, ignore.case = TRUE))
      }
      return(FALSE)
    }
    return(TRUE)
  }
  # Conservative fallback (can't reliably check): assume TRUE
  TRUE
}

.osrm_kill_pid <- function(pid) {
  pid <- suppressWarnings(as.integer(pid))
  if (is.na(pid) || pid <= 0) {
    return(invisible(FALSE))
  }

  if (.osrm_has_ps()) {
    h <- try(ps::ps_handle(pid), silent = TRUE)
    if (!inherits(h, "try-error")) {
      if (tryCatch(ps::ps_is_running(h), error = function(...) FALSE)) {
        try(ps::ps_kill(h), silent = TRUE)
      }
    }
    return(invisible(TRUE))
  }

  if (.Platform$OS.type == "unix") {
    # SIGTERM-equivalent; OSRM should exit promptly
    try(tools::pskill(pid), silent = TRUE)
  } else {
    tk <- Sys.which("taskkill")
    if (nzchar(tk)) {
      system2(tk, c("/PID", pid, "/F"), stdout = FALSE, stderr = FALSE)
    }
  }
  invisible(TRUE)
}

.osrm_prune_dead_entries <- function() {
  reg <- .osrm_state$registry
  if (!length(reg)) {
    return(FALSE)
  }

  dead_ids <- character(0)
  for (nm in names(reg)) {
    e <- reg[[nm]]
    alive <- FALSE
    if (!is.null(e$proc) && inherits(e$proc, "process")) {
      alive <- tryCatch(e$proc$is_alive(), error = function(...) FALSE)
    } else if (!is.null(e$pid)) {
      alive <- .osrm_pid_is_running(e$pid, require_osrm = TRUE)
    }
    if (!alive) dead_ids <- c(dead_ids, nm)
  }

  if (length(dead_ids)) {
    for (id in dead_ids) {
      reg[[id]] <- NULL
    }
    .osrm_state$registry <- reg
    return(TRUE)
  }
  FALSE
}

.osrm_cleanup_orphans <- function() {
  if (.osrm_prune_dead_entries()) {
    .osrm_registry_save()
  }
  invisible(NULL)
}

# Registration API used by osrm_start_server() --------------------------------

.osrm_register <- function(proc, port, prefix, algorithm, log = NULL, input_osm = NULL, profile = NULL, center = NULL) {
  .osrm_prune_dead_entries()
  ts <- format(Sys.time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC", usetz = FALSE)
  pid <- tryCatch(
    if (!is.null(proc)) proc$get_pid() else NA_integer_,
    error = function(...) NA_integer_
  )
  prt <- suppressWarnings(as.integer(port))
  if (is.na(prt)) {
    prt <- NA_integer_
  }

  id <- sprintf(
    "osrm-%s-%s",
    if (!is.na(prt)) prt else "na",
    if (!is.na(pid)) pid else "na"
  )

  # Validate center is numeric length 2 or NA
  center_val <- if (!is.null(center) && length(center) == 2 && all(is.numeric(center))) {
    as.numeric(center)
  } else {
    c(NA_real_, NA_real_)
  }

  .osrm_state$registry[[id]] <- list(
    id = id,
    pid = pid,
    port = prt,
    prefix = as.character(prefix %||% ""),
    algorithm = as.character(algorithm %||% ""),
    started_at = ts,
    log = as.character(log %||% ""),
    input_osm = as.character(input_osm %||% ""),
    profile = as.character(profile %||% ""),
    center_lon = center_val[1],
    center_lat = center_val[2],
    proc = proc
  )

  .osrm_registry_save()
  id
}

.osrm_deregister <- function(id) {
  if (length(.osrm_state$registry)) {
    .osrm_state$registry[[id]] <- NULL
    .osrm_registry_save()
  }
  invisible(NULL)
}

# Internal stop-all for unload -------------------------------------------------

.osrm_stop_all_internal <- function() {
  reg <- .osrm_state$registry
  if (!length(reg)) {
    # Even if our registry is empty, we should check if we left a file on disk
    # and clean it up on unload if it's empty
    if (!is.null(.osrm_state$session_id)) {
      path <- .osrm_registry_path()
      if (file.exists(path)) try(unlink(path), silent = TRUE)
    }
    return(invisible(NULL))
  }

  for (e in reg) {
    if (!is.null(e$proc) && inherits(e$proc, "process")) {
      if (tryCatch(e$proc$is_alive(), error = function(...) FALSE)) {
        try(e$proc$kill(), silent = TRUE)
        try(e$proc$wait(500), silent = TRUE)
      }
    } else if (!is.null(e$pid)) {
      if (.osrm_pid_is_running(e$pid, require_osrm = TRUE)) .osrm_kill_pid(e$pid)
    }
  }
  .osrm_state$registry <- list()
  
  # On unload, try to remove the registry file completely
  if (!is.null(.osrm_state$session_id)) {
    path <- .osrm_registry_path()
    if (file.exists(path)) try(unlink(path), silent = TRUE)
  }
  invisible(NULL)
}

# Lifecycle hooks -------------------------------------------------------------

.onLoad <- function(libname, pkgname) {
  # Initialize session ID
  .osrm_state$session_id <- sprintf(
    "session-%s-%s-%s", 
    Sys.getpid(), 
    format(Sys.time(), "%Y%m%d%H%M%OS3"),
    paste0(sample(c(0:9, letters), 6, replace = TRUE), collapse = "")
  )
  .osrm_registry_load()
}

.onUnload <- function(libpath) {
  stop_on_unload <- getOption(
    "osrm.server.stop_on_unload",
    default = !interactive()
  )
  if (isTRUE(stop_on_unload)) {
    try(.osrm_stop_all_internal(), silent = TRUE)
  } else {
    # If not stopping, verify if registry file is empty and clean up if so
    if (length(.osrm_state$registry) == 0 && !is.null(.osrm_state$session_id)) {
      path <- .osrm_registry_path()
      if (file.exists(path)) try(unlink(path), silent = TRUE)
    }
  }
}

#' Retrieve the OSRM Profile for a Running Server
#'
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Attempts to determine the profile (e.g., "car", "bike", "foot") used by an OSRM server.
#' It follows a priority list:
#' 1. Checks the active server registry for the given port or ID.
#' 2. Checks for a `dataset.meta.json` file in the directory of the graph file.
#' 3. Checks the graph filename for hints (e.g. `berlin-car.osrm`).
#' 4. Falls back to `getOption("osrm.profile")`.
#'
#' @param input_osrm Optional. Can be an OSRM job process (an `osrm_server`
#'   object inheriting from `processx::process`), a path string, or NULL.
#' @param port Optional integer. The port of the server.
#' @return A character string representing the profile name (default "car").
#' @export
#' @examples
#' \dontrun{
#' osrm_get_server_profile(port = 5000)
#' }
osrm_get_server_profile <- function(input_osrm = NULL, port = NULL) {
  # 1. Check Registry (if port is known or input_osrm is process)
  reg_profile <- NULL
  
  if (inherits(input_osrm, "process")) {
    # It's an OSRM job process
    pid <- tryCatch(input_osrm$get_pid(), error = function(e) NA)
    if (!is.na(pid)) {
      reg <- .osrm_state$registry
      match <- Filter(function(x) identical(x$pid, pid), reg)
      if (length(match) > 0 && nzchar(match[[1]]$profile)) {
        return(match[[1]]$profile)
      }
    }
  } else if (!is.null(port)) {
    # Check by port
    prt <- as.integer(port)
    reg <- .osrm_state$registry
    # Find active server on this port
    match <- Filter(function(x) identical(x$port, prt), reg)
    if (length(match) > 0) {
      # Use the most recently started one
      last <- match[[length(match)]]
      if (nzchar(last$profile)) return(last$profile)
      
      # If registry entry exists but has no profile, maybe we can look up its path?
      # (Implementation detail: 'prefix' in registry stores the path)
      if (nzchar(last$prefix)) input_osrm <- last$prefix
    }
  }

  # 2. Check Metadata File (if we have a path)
  path <- NULL
  if (is.character(input_osrm) && length(input_osrm) == 1) {
    path <- input_osrm
  }
  
  if (!is.null(path)) {
    # Check dataset.meta.json
    meta_path <- file.path(dirname(path), "dataset.meta.json")
    if (file.exists(meta_path)) {
      meta <- tryCatch(jsonlite::read_json(meta_path), error = function(e) NULL)
      if (!is.null(meta) && !is.null(meta$profile) && nzchar(meta$profile)) {
        return(meta$profile)
      }
    }
    
    # 3. Heuristic: Check filename (e.g. "berlin-car.osrm")
    base <- basename(path)
    if (grepl("car", base, ignore.case = TRUE)) return("car")
    if (grepl("bike|bicycle", base, ignore.case = TRUE)) return("bike")
    if (grepl("foot|walk", base, ignore.case = TRUE)) return("foot")
  }

  # 4. Fallback
  getOption("osrm.profile", default = "car")
}
