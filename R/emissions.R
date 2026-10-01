# Energy consumption tracking via the Python `codecarbon` package
# (accessed through `reticulate`). See package_todo.md section 4.5.
#
# All functions here are internal (`._` prefix). Energy tracking is optional
# and degrades gracefully: if `reticulate` or `codecarbon` is unavailable,
# `llm_simulation()` warns and continues with `energy_kwh = NA`.
#
# Design note: codecarbon measures *local hardware* power draw. It is
# meaningful for local inference (Ollama, vLLM, LM Studio, any
# openai_compatible server on local hardware). For commercial providers the
# inference runs on remote servers, so codecarbon would only capture the
# negligible overhead of the R process. Hence the `track_energy` argument
# defaults to `"auto"` (track only when inference is local) while still
# allowing `"on"` to force tracking regardless.

# Cached availability result, so we import codecarbon at most once per session.
._emissions_cache <- new.env(parent = emptyenv())

# Resolve the codecarbon tracker class, tolerating version differences.
# The modern name (codecarbon >= 1.x, incl. 3.x) is `EmissionsTracker`;
# `CarbonTracker` is kept as a legacy fallback. Attribute access on a Python
# module *throws* (AttributeError) when the name is absent, so we probe with
# tryCatch + `[[` rather than `!is.null(cc$name)` (which would raise and never
# reach the fallback). Returns NULL if neither name is present.
# @noRd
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
#' set (the test suite uses this to avoid spinning up a Python interpreter).
#' The result is cached for the session.
#'
#' @return Logical scalar: TRUE if energy tracking can be performed.
#'
#' @keywords internal
._emissions_available <- function() {
  if (identical(Sys.getenv("LLMSIM_DISABLE_ENERGY"), "true")) {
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
#' @keywords internal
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

#' Heuristic: does a host URL point at localhost / a private network?
#'
#' @param host_url Character scalar URL (may be NULL or NA).
#'
#' @return Logical scalar: TRUE if the host is confirmed local, FALSE if it
#'   is remote or cannot be determined (NULL/empty).
#'
#' @keywords internal
._is_local_host <- function(host_url) {
  if (is.null(host_url) || is.na(host_url) || !nzchar(as.character(host_url))) {
    # No host to inspect: we cannot confirm locality, so report FALSE rather
    # than assume local (avoids measuring misleading client-side overhead).
    return(FALSE)
  }
  url <- tolower(trimws(as.character(host_url)))
  host <- sub("^https?://", "", url)
  host <- sub("/.*$", "", host)
  host <- sub(":.*$", "", host)
  if (host %in% c("localhost", "127.0.0.1", "0.0.0.0", "[::1]")) return(TRUE)
  if (grepl("^10\\.", host)) return(TRUE)
  if (grepl("^192\\.168\\.", host)) return(TRUE)
  if (grepl("^172\\.(1[6-9]|2[0-9]|3[01])\\.", host)) return(TRUE)
  FALSE
}

#' Resolve the `track_energy` argument to a boolean "should we track?"
#'
#' @param track_energy Character scalar: `"auto"` (default), `"on"`, or
#'   `"off"`.
#' @param provider Character scalar provider name.
#' @param host_url Character scalar endpoint URL (may be NULL).
#'
#' @return Logical scalar.
#'
#' @keywords internal
._resolve_track_energy <- function(track_energy, provider, host_url) {
  te <- tolower(trimws(as.character(track_energy)))
  if (te %in% c("on", "true", "yes")) return(TRUE)
  if (te %in% c("off", "false", "no")) return(FALSE)
  # "auto" (or anything unrecognized): track only for local inference
  ._is_local_inference(provider, host_url)
}

#' Create a codecarbon emissions tracker
#'
#' Configured with `save_to_file = FALSE` so codecarbon does NOT write its
#' default `emissions.csv` / `emissions_base_<uuid>.csv` into the working
#' directory. We only read the in-memory `energy_consumed` value, so the
#' on-disk CSV would be a stray artifact left behind for llmsim users. (The
#' CSV sink is the only output handler on by default; the API / logger /
#' Prometheus sinks stay off.)
#'
#' @return An R handle to a codecarbon tracker object.
#'
#' @keywords internal
._create_emissions_tracker <- function() {
  cc <- reticulate::import("codecarbon")
  cls <- ._emissions_tracker_class(cc)
  if (is.null(cls)) {
    stop("codecarbon tracker class not found", call. = FALSE)
  }
  # Defaults measure all active hardware (CPU + GPU), which is what we want
  # for local inference. save_to_file = FALSE keeps codecarbon from dropping
  # a CSV in the CWD; fall back to the bare constructor for codecarbon builds
  # that predate that parameter.
  tryCatch(
    cls(save_to_file = FALSE),
    error = function(e) cls()
  )
}

#' Start a codecarbon emissions tracker
#'
#' @param tracker An emissions tracker handle.
#'
#' @return The tracker handle (invisibly).
#'
#' @keywords internal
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
#' @keywords internal
._stop_emissions_tracker <- function(tracker) {
  if (is.null(tracker)) return(invisible(NULL))
  tryCatch(suppressWarnings(tracker$stop()), error = function(e) NULL)
  invisible(NULL)
}

#' Measure the energy consumed by a single LLM call using a codecarbon task
#'
#' Wraps `fn()` (the dispatch call) with a codecarbon `start_task` /
#' `stop_task` pair so that `stop_task()` returns the energy consumed (kWh)
#' during that call's window. If `tracker` is NULL the call is made directly
#' and energy is NA.
#'
#' @param tracker An emissions tracker handle, or NULL.
#' @param fn A function taking no arguments that performs the LLM call and
#'   returns its result.
#'
#' @return A list with `result` (the return value of `fn()`) and
#'   `energy_kwh` (numeric, NA if not measured).
#'
#' @keywords internal
._measure_call_energy <- function(tracker, fn) {
  if (is.null(tracker)) {
    return(list(result = fn(), energy_kwh = NA_real_))
  }

  task_name <- "llmsim_call"
  tracker$start_task(task_name)

  result <- NULL
  ok <- FALSE
  err <- NULL
  tryCatch({
    result <- fn()
    ok <- TRUE
  }, error = function(e) {
    err <<- e
  })

  ed <- tryCatch(suppressWarnings(tracker$stop_task(task_name)), error = function(e) NULL)
  energy_kwh <- ._extract_energy_kwh(ed)

  if (!ok) stop(err)

  list(result = result, energy_kwh = energy_kwh)
}

#' Extract energy (kWh) from a codecarbon emissions data object
#'
#' @param ed A codecarbon emissions data object (from `stop()` / `stop_task()`),
#'   or NULL.
#'
#' @return Numeric scalar (kWh), or NA if unavailable.
#'
#' @keywords internal
._extract_energy_kwh <- function(ed) {
  if (is.null(ed)) return(NA_real_)
  x <- tryCatch(ed$energy_consumed, error = function(e) NULL)
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 1 && is.finite(x)) x else NA_real_
}
