skip_if_no_osrm <- function() {
  testthat::skip_on_cran()

  if (isTRUE(getOption("osrm.backend.skip_osrm_tests", FALSE))) {
    reason <- getOption("osrm.backend.install_error", "OSRM backend binaries are unavailable")
    testthat::skip(reason)
  }
}

local_isolated_server_state <- function(
  session_id = "test-session",
  registry = list(),
  envir = parent.frame()
) {
  state_env <- asNamespace("osrm.backend")$.osrm_state
  orig_registry <- state_env$registry
  orig_session_id <- state_env$session_id

  state_dir <- tempfile("osrm-state-")
  dir.create(state_dir, recursive = TRUE, showWarnings = FALSE)
  old_opt <- options(osrm.server.state_dir = state_dir)

  withr::defer(
    {
      state_env$registry <- orig_registry
      state_env$session_id <- orig_session_id
      options(old_opt)
      unlink(state_dir, recursive = TRUE)
    },
    envir = envir
  )

  state_env$registry <- registry
  state_env$session_id <- session_id
  invisible(state_dir)
}
