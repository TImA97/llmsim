# Energy consumption tracking via the Python `codecarbon` package
# (accessed through `reticulate`).
#
# All functions here are internal (`._` prefix). Energy tracking is optional
# and degrades gracefully: if `reticulate` or `codecarbon` is unavailable,
# `llm_simulation()` warns and continues with `energy_kwh_share = NA`.
#
# Energy is measured per block of calls: a block ends at a checkpoint save,
# at a model change and at the end of the run. The measured blocks are
# stored in `metadata$energy_blocks`, and each call gets a duration-weighted
# estimate of its block's consumption in the `energy_kwh_share` column.
#
# Design note: codecarbon measures *local hardware* power draw. It is
# meaningful for local inference (Ollama, vLLM, LM Studio, any
# openai_compatible server on local hardware). For commercial providers the
# inference runs on remote servers, so codecarbon would only capture the
# negligible overhead of the R process. Hence the `track_energy` argument
# defaults to `"auto"` (track only when inference is local) while still
# allowing `"on"` to force tracking regardless.

#' Cache of the codecarbon availability check
#'
#' Holds the result of the check, so codecarbon is imported at most once per
#' session.
#'
#' @format An environment.
#'
#' @noRd
._emissions_cache <- new.env(parent = emptyenv())

#' Resolve the codecarbon tracker class, tolerating version differences
#'
#' The modern name (codecarbon >= 1.x, incl. 3.x) is `EmissionsTracker`;
#' `CarbonTracker` is kept as a legacy fallback. Attribute access on a Python
#' module throws (AttributeError) when the name is absent, so names are
#' probed with `tryCatch()` and `[[` rather than `!is.null(cc$name)`, which
#' would raise and never reach the fallback.
#'
#' @param cc The imported codecarbon Python module.
#'
#' @return The tracker class, or `NULL` if neither name is present.
#'
#' @noRd
._emissions_tracker_class <- function(cc) {
  get_cls <- function(name) tryCatch(cc[[name]], error = function(e) NULL)
  cls <- get_cls("EmissionsTracker")
  if (!is.null(cls)) return(cls)
  cls <- get_cls("CarbonTracker")
  if (!is.null(cls)) return(cls)
  NULL
}

#' Check whether codecarbon is usable for energy tracking
#'
#' Returns FALSE when `reticulate` is missing, the Python `codecarbon` package
#' cannot be imported, or the `LLMSIM_DISABLE_ENERGY` environment variable is
#' set to `true`, `1` or `yes` (the test suite uses this to avoid spinning up
#' a Python interpreter).
#' The result is cached for the session.
#'
#' @return Logical scalar: TRUE if energy tracking can be performed.
#'
#' @noRd
._emissions_available <- function() {
  if (tolower(Sys.getenv("LLMSIM_DISABLE_ENERGY")) %in% c("true", "1", "yes")) {
    return(FALSE)
  }
  if (!is.null(._emissions_cache$available)) {
    return(._emissions_cache$available)
  }

  ok <- FALSE
  if (requireNamespace("reticulate", quietly = TRUE)) {
    ok <- tryCatch({
      cc <- reticulate::import("codecarbon")
      !is.null(._emissions_tracker_class(cc))
    }, error = function(e) FALSE)
  }
  ._emissions_cache$available <- ok
  ok
}

#' Determine whether a provider + host_url combination targets local
#' inference hardware.
#'
#' Used by the default `track_energy = "auto"` behavior: energy tracking is
#' only meaningful for local inference, because codecarbon measures local
#' hardware power draw.
#'
#' @param provider Character scalar provider name.
#' @param host_url Character scalar endpoint URL (may be NULL).
#'
#' @return Logical scalar: TRUE if the call targets local hardware.
#'
#' @noRd
._is_local_inference <- function(provider, host_url) {
  p <- tolower(as.character(provider))

  # Explicitly commercial / remote providers
  remote <- c("openai", "anthropic", "google_gemini", "google", "gemini",
              "groq", "openrouter", "together", "together_ai", "fireworks",
              "cohere", "mistral", "replicate", "azure", "bedrock", "vertex")
  if (p %in% remote) return(FALSE)

  # Explicitly local inference servers
  local <- c("ollama", "lmstudio")
  if (p %in% local) return(TRUE)

  # openai_compatible can target either local servers (vLLM, llama.cpp,
  # LM Studio) or remote hosted endpoints, so its locality is decided from
  # the host_url rather than assumed. Unknown providers fall through the same way.
  ._is_local_host(host_url)
}

#' Heuristic check whether a host URL points at localhost / a private network
#'
#' @param host_url Character scalar URL (may be NULL or NA).
#'
#' @return Logical scalar: TRUE if the host is confirmed local, FALSE if it
#'   is remote or cannot be determined (NULL/empty).
#'
#' @noRd
._is_local_host <- function(host_url) {
  if (is.null(host_url) || is.na(host_url) || !nzchar(as.character(host_url))) {
    # No host to inspect: locality cannot be confirmed, so report FALSE
    # rather than assume local (avoids measuring misleading client-side
    # overhead).
    return(FALSE)
  }
  url <- tolower(trimws(as.character(host_url)))
  host <- sub("^https?://", "", url)
  host <- sub("/.*$", "", host)
  # Strip the port; IPv6 hosts are written in brackets, e.g. [::1]:11434
  host <- if (startsWith(host, "[")) sub("\\].*$", "]", host) else sub(":.*$", "", host)
  if (host %in% c("localhost", "127.0.0.1", "0.0.0.0", "[::1]")) return(TRUE)
  if (grepl("^10\\.", host)) return(TRUE)
  if (grepl("^192\\.168\\.", host)) return(TRUE)
  if (grepl("^172\\.(1[6-9]|2[0-9]|3[01])\\.", host)) return(TRUE)
  FALSE
}

#' Create a codecarbon emissions tracker
#'
#' Configured with `save_to_file = FALSE` so codecarbon does NOT write its
#' default `emissions.csv` / `emissions_base_<uuid>.csv` into the working
#' directory. Only the in-memory `energy_consumed` value is read, so the
#' on-disk CSV would be a stray file in the user's working directory. (The
#' CSV sink is the only output handler on by default; the API / logger /
#' Prometheus sinks stay off.) codecarbon's console logging is switched off
#' as well (`log_level = "critical"` and the `codecarbon` Python logger), so
#' a run does not print codecarbon status messages; problems with tracking
#' are reported by llmsim itself (see [llm_simulation()]).
#'
#' @return An R handle to a codecarbon tracker object.
#'
#' @noRd
._create_emissions_tracker <- function() {
  cc <- reticulate::import("codecarbon")
  cls <- ._emissions_tracker_class(cc)
  if (is.null(cls)) {
    stop("codecarbon tracker class not found", call. = FALSE)
  }
  ._silence_codecarbon_logger()
  # Defaults measure all active hardware (CPU + GPU), as needed for local
  # inference. save_to_file = FALSE keeps codecarbon from dropping a CSV in
  # the working directory. Older codecarbon builds lack some of these
  # arguments, so simpler constructors are tried in turn.
  tryCatch(
    cls(save_to_file = FALSE, log_level = "critical"),
    error = function(e) tryCatch(
      cls(save_to_file = FALSE),
      error = function(e) cls()
    )
  )
}

#' Silence codecarbon's console logging
#'
#' codecarbon reports hardware detection and every energy measurement
#' through Python's `logging` module. Raising the level of its logger to
#' CRITICAL hides these messages, including those emitted outside a
#' tracker's own `log_level` setting.
#'
#' @return Invisibly `NULL`.
#'
#' @noRd
._silence_codecarbon_logger <- function() {
  tryCatch({
    logging <- reticulate::import("logging")
    logging$getLogger("codecarbon")$setLevel(logging$CRITICAL)
  }, error = function(e) NULL)
  invisible(NULL)
}

#' Start a codecarbon emissions tracker
#'
#' @param tracker An emissions tracker handle.
#'
#' @return The tracker handle (invisibly).
#'
#' @noRd
._start_emissions_tracker <- function(tracker) {
  tracker$start()
  invisible(tracker)
}

#' Stop a codecarbon emissions tracker (safe: never throws)
#'
#' @param tracker An emissions tracker handle (or NULL).
#'
#' @return Invisibly NULL.
#'
#' @noRd
._stop_emissions_tracker <- function(tracker) {
  if (is.null(tracker)) return(invisible(NULL))
  tryCatch(suppressWarnings(tracker$stop()), error = function(e) NULL)
  invisible(NULL)
}

#' Start measuring the energy of a block of calls
#'
#' Starts a codecarbon task. Energy is measured per block of consecutive
#' calls rather than per call, because each start/stop of a codecarbon task
#' takes about a second (see [llm_simulation()], `track_energy`).
#'
#' @param tracker An emissions tracker handle, or `NULL`.
#' @param id Integer block number, used in the task name.
#'
#' @return The task name, or `NULL` if no tracker is given or the task could
#'   not be started.
#'
#' @noRd
._start_energy_block <- function(tracker, id) {
  if (is.null(tracker)) return(NULL)
  task <- paste0("llmsim_block_", id)
  tryCatch({
    tracker$start_task(task)
    task
  }, error = function(e) NULL)
}

#' Stop measuring a block of calls
#'
#' @param tracker An emissions tracker handle, or `NULL`.
#' @param task Task name returned by `._start_energy_block()`, or `NULL`.
#'
#' @return Energy consumed during the block in kWh, or `NA` if it could not
#'   be measured. Never throws.
#'
#' @noRd
._stop_energy_block <- function(tracker, task) {
  if (is.null(tracker) || is.null(task)) return(NA_real_)
  ed <- tryCatch(suppressWarnings(tracker$stop_task(task)), error = function(e) NULL)
  ._extract_energy_kwh(ed)
}

#' Split the energy of a block among its calls
#'
#' Each call's share is proportional to its duration. Calls without a
#' duration (failed requests) get no share; if no call has a duration, the
#' energy is split equally. The shares add up to the block's energy.
#'
#' @param kwh Energy of the block in kWh (may be `NA`).
#' @param durations Numeric vector of call durations in milliseconds.
#'
#' @return Numeric vector of the same length as `durations`.
#'
#' @noRd
._split_block_energy <- function(kwh, durations) {
  n <- length(durations)
  if (n == 0) return(numeric(0))
  if (is.na(kwh)) return(rep(NA_real_, n))
  w <- suppressWarnings(as.numeric(durations))
  w[is.na(w) | w < 0] <- 0
  if (sum(w) == 0) w <- rep(1, n)
  kwh * w / sum(w)
}

#' Extract energy (kWh) from a codecarbon emissions data object
#'
#' @param ed A codecarbon emissions data object (from `stop()` / `stop_task()`),
#'   or NULL.
#'
#' @return Numeric scalar (kWh), or NA if unavailable.
#'
#' @noRd
._extract_energy_kwh <- function(ed) {
  if (is.null(ed)) return(NA_real_)
  x <- tryCatch(ed$energy_consumed, error = function(e) NULL)
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 1 && is.finite(x)) x else NA_real_
}
