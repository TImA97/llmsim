#' Warn on ... arguments that look like typos of llm_simulation() parameters
#'
#' `llm_simulation()` accepts `...` so that provider-specific options can be
#' forwarded to `ellmer`. A mistyped `llm_simulation()` argument (e.g.
#' `n_iter` instead of `iterations`) would otherwise be silently swallowed by
#' `...`. This helper warns when a named `...` argument is a close edit
#' (Levenshtein distance <= 2) of a real parameter name.
#'
#' @param dots The `list(...)` of extra arguments.
#' @param known_params Character vector of real parameter names.
#'
#' @keywords internal
._check_dots <- function(dots, known_params) {
  dot_names <- names(dots)
  if (is.null(dot_names)) {
    return(invisible(NULL))  # positional ... -> pass through untouched
  }
  dot_names <- dot_names[!is.na(dot_names) & dot_names != ""]
  for (dn in dot_names) {
    if (dn %in% known_params) next
    dists <- vapply(
      known_params,
      function(kp) as.integer(utils::adist(dn, kp, fixed = TRUE)),
      integer(1)
    )
    best <- which.min(dists)
    if (dists[best] > 0 && dists[best] <= 2L) {
      warning(sprintf(
        "'%s' is not an argument of llm_simulation() but closely matches '%s'. ",
        dn, known_params[best]
      ), "Did you mean '", known_params[best], "'?", call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Run an LLM simulation study
#'
#' Accept a [create_design()] object describing what to run, along with
#' simulation parameters controlling how the run is executed. The
#' function expands the design into a full condition grid (including
#' iterations), then iterates over every model x condition x item x
#' iteration combination, calling the LLM backend and collecting
#' structured ratings.
#'
#' @param design A sim_design object created by [create_design()].
#'   It describes the prompt template, stimuli items, models, system
#'   prompts, and experimental factors.
#' @param iterations Integer >= 1. Number of iterations per condition x item
#'   combination. Increasing `iterations` allows estimating convergence and
#'   reducing variance across runs.
#' @param provider Character scalar identifying the LLM backend. Common values:
#'   `"ollama"`, `"openai"`, `"anthropic"`, `"google_gemini"`, `"groq"`,
#'   `"openrouter"`, and `"lmstudio"`.
#'
#'   **OpenAI-compatible servers (vLLM, custom endpoints, academic cloud services):**
#'   If your server is not a named provider but exposes an OpenAI-compatible API
#'   (i.e., it has a `/v1/chat/completions` endpoint), set `provider = "openai_compatible"`
#'   and point `host_url` to your server base URL. This works with vLLM,
#'   LM Studio, SGLang, any OpenAI proxy, and custom deployments. Example:
#'   `provider = "openai_compatible", host_url = "http://your_url/v1"`.
#'   The `"lmstudio"` provider is a convenience alias that maps to `"openai_compatible"`
#'   internally and automatically appends `/v1` to the host URL if missing.
#'
#'   Any provider name recognized by `ellmer::chat()` is accepted.
#' @param host_url Character scalar specifying the endpoint URL for the
#'   provider, or `NULL` (default). For `"ollama"`, `NULL` resolves to
#'   `"http://localhost:11434"`; for `"lmstudio"` it resolves to
#'   `"http://localhost:1234"` (LM Studio's default port). For
#'   `"openai_compatible"` servers a URL is required: it should point to
#'   the base of the OpenAI-compatible API (e.g., `"http://your_url/v1"`).
#'   For cloud providers (`"openai"`, `"anthropic"`, ...) leave as `NULL`
#'   to let `ellmer` use its built-in default endpoint.
#' @param response_schema An ellmer `type_object` that defines the expected
#'   structure of the LLM response. For example,
#'   `type_object(rating = type_integer("Rating"))` instructs the LLM to
#'   return a single integer rating. If `NULL`, defaults to
#'   `type_object(rating = type_integer("Rating"))`.
#' @param seeds Optional numeric vector of pre-generated seeds, one per
#'   LLM call. The required length is
#'   `nrow(design$design) * iterations`.
#'   If `NULL`, seeds are drawn uniformly from the integer range `1` to
#'   `1e9` without replacement.
#'   The full seed array is stored in the results metadata for reproducibility.
#' @param checkpoint_dir Optional directory path for saving intermediate
#'   results during the simulation. When set, the function periodically
#'   writes partial results to disk so that an interrupted or crashed run
#'   can be resumed without re-running completed calls. If `NULL` (default),
#'   no checkpointing occurs -- suitable for short runs.
#' @param checkpoint_interval Integer >= 1. Number of inner-loop iterations
#'   between checkpoint saves. Default `50`.
#' @param cleanup_on_success Logical. When `TRUE` (default), the checkpoint
#'   directory is removed after a successful simulation completion. When
#'   `FALSE`, the checkpoint is retained for audit purposes.
#' @param max_retries Integer. Maximum number of retry attempts per LLM call
#'   before giving up. Only transient errors (timeouts, rate limits, server
#'   errors) are retried. Non-retryable errors (auth failures, invalid model)
#'   fail immediately. Default `3`.
#' @param backoff_base Numeric. Base delay in seconds for exponential backoff
#'   between retries. Subsequent delays double each attempt, capped at
#'   `backoff_max`. Default `30`.
#' @param backoff_max Numeric. Maximum backoff delay in seconds. Default `60`.
#' @param max_text_length Integer. Factor levels whose text exceeds this
#'   character count will be replaced with short IDs (e.g. `example_1`)
#'   in the result data frame to keep checkpoints lean. The text <-> ID
#'   mapping is stored in the result metadata. Set to `NULL` (or `0`) to
#'   disable slimming. Default `20`.
#' @param verbose Logical. If `TRUE` (default), show a progress bar during
#'   the simulation and print informational messages. Set to `FALSE` for
#'   silent execution.
#' @param show_errors Logical. If `TRUE`, print a message for each LLM call
#'   that fails. Default `FALSE` — failures are silently recorded in
#'   `failure_reason` and can be inspected after the run.
#' @param ellmer_params Optional named list of additional parameters passed
#'   to `ellmer::params()` for each LLM call (e.g., `max_tokens`, `top_p`,
#'   `stop`). A single unnamed list applies to all models. A named list
#'   dispatches per-model: each name must match a model in the design.
#'   `seed` is always controlled by per-call seed generation and cannot
#'   be set here. `temperature` may be set here (globally or per model)
#'   and is validated to lie in `[0, 2]`.
#'   Default `NULL`.
#' @param delay Numeric >= 0. Seconds to sleep between successive LLM
#'   calls, across all models. Useful for avoiding rate limits on
#'   local or cloud providers. Default `0` (no delay).
#' @param track_energy Character scalar controlling per-call energy
#'   consumption tracking (via the Python `codecarbon` package, accessed
#'   through `reticulate`):
#'   - `"auto"` (default): track only when inference is local (e.g.
#'     `provider` is `"ollama"`, `"lmstudio"`, `"openai_compatible"`, or
#'     `host_url` points at localhost / a private network). Skipped for
#'     commercial providers, where inference runs on remote servers.
#'   - `"on"`: always track, even for commercial providers (only the
#'     local hardware overhead is measured).
#'   - `"off"`: never track.
#'   When tracking is active each result row gains an `energy_kwh` column
#'   (kWh consumed by that call's window). Tracking degrades gracefully:
#'   if `reticulate` or `codecarbon` is unavailable, a warning is emitted
#'   and `energy_kwh` is `NA`.
#' @param strip_items Logical. When `TRUE`, the returned \code{sim_result}
#'   does not store the verbatim item-text vector: \code{call_args$items} is
#'   set to \code{NULL} (the key is retained) and the item count is recorded
#'   in \code{metadata$n_items}. Use this when the stimuli are confidential or
#'   copyrighted and must not persist in a saved result, \code{.rds}, or
#'   [repro_pack()] bundle. The integer \code{item_id} index is unaffected, so
#'   [join_criterion()] with \code{by = "item_id"} still works; analyses that
#'   need the text (default \code{join_criterion()}, [extend_simulation()],
#'   [replicate_simulation()]) must supply the items separately (both accept
#'   an \code{items} argument). For a result you already have, use
#'   [remove_items()]. Default \code{FALSE} (items are stored, as before).
#'
#'   Checkpoint interaction: the checkpoint created during the run (see
#'   \code{checkpoint_dir}) still contains the items, so \code{continue_simulation()}
#'   from that checkpoint works, and the setting itself is stored in the
#'   checkpoint's call arguments — a resumed result keeps the redaction.
#'
#'   Hash invariant: \code{call_args_hash} is computed over the full
#'   (with-items) call arguments, so it identifies the \emph{run}, not the
#'   stored (redacted) object. Recomputing the hash from a redacted result's
#'   metadata will not reproduce it — do not treat a mismatch this way as an
#'   error.
#' @param ... Additional arguments passed to `ellmer::chat()`.
#'   Use these to supply provider-specific options like API keys,
#'   headers, or extra request body parameters.
#'
#' @return A \code{sim_result} S3 object containing a \code{data} element
#'   (data frame with one row per LLM call including columns:
#'   `model`, `system_prompt`, `item_id`, `iteration`, `temperature`,
#'   `condition_id`, `number_of_retries`, `iteration_start_time`, `duration_ms`,
#'   `tokens_in`, `tokens_out`, `cost_usd`, `failure_reason`,
#'   `seed`, `energy_kwh`, plus dynamic columns from `response_schema`) and a \code{metadata}
#'   element with the original call, call arguments, call argument hash,
#'   condition grid, seeds, timing, environment, and factor slimming mappings.
#'
#' @section Prompt Templates:
#' Prompt templates use `{{placeholder}}` syntax. The reserved placeholder
#' `item` is filled from the `items` argument in the design. All other
#' placeholders must have a matching entry in `factors`.
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = c("llama3", "mistral"),
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c("formal", "informal"))
#' )
#' result <- llm_simulation(design, iterations = 2, provider = "ollama")
#' }
#'
#' @export
llm_simulation <- function(design,
                           iterations,
                           provider = "ollama",
                           host_url = NULL,
                           response_schema = NULL,
                           seeds = NULL,
                           checkpoint_dir = NULL,
                           checkpoint_interval = 50,
                           cleanup_on_success = TRUE,
                           max_retries = 3,
                           backoff_base = 30,
                           backoff_max = 60,
                           max_text_length = 20,
                           verbose = TRUE,
                           show_errors = FALSE,
                           ellmer_params = NULL,
                           delay = 0,
                           track_energy = "auto",
                           strip_items = FALSE,
                           ...) {

  # Validate design object
  if (!inherits(design, "sim_design")) {
    stop("design must be a sim_design object created by create_design().", call. = FALSE)
  }

  # Validate max_text_length: NULL (or 0) disables factor-level slimming,
  # otherwise it must be a single non-negative integer (integer-valued
  # doubles like 20 are accepted; assertInt enforces length 1).
  if (!is.null(max_text_length)) {
    checkmate::assertInt(max_text_length, lower = 0,
                         .var.name = "max_text_length")
  }

  # Entry validation for run-control arguments. Without these, invalid
  # values (e.g. checkpoint_interval = NULL, max_retries = -1) fail
  # mid-run with cryptic errors or are silently accepted.
  checkmate::assertInt(checkpoint_interval, lower = 1,
                       .var.name = "checkpoint_interval")
  checkmate::assertInt(max_retries, lower = 0,
                       .var.name = "max_retries")
  checkmate::assertNumeric(backoff_base, len = 1, lower = 0,
                           .var.name = "backoff_base")
  checkmate::assertNumeric(backoff_max, len = 1, lower = 0,
                           .var.name = "backoff_max")
  checkmate::assertLogical(cleanup_on_success, len = 1,
                           .var.name = "cleanup_on_success")
  checkmate::assertLogical(verbose, len = 1, .var.name = "verbose")
  checkmate::assertLogical(show_errors, len = 1, .var.name = "show_errors")
  checkmate::assertChoice(track_energy, c("auto", "on", "off"),
                          .var.name = "track_energy")
  checkmate::assertLogical(strip_items, len = 1,
                           .var.name = "strip_items")

  # Guard against typos of llm_simulation() arguments being swallowed by ...
  dots <- list(...)
  known_params <- setdiff(names(formals(llm_simulation)), "...")
  ._check_dots(dots, known_params)

  # Extract design parameters
  prompt      <- design$metadata$prompt
  items       <- design$metadata$items
  factors     <- design$metadata$factors
  factor_labels <- design$metadata$factor_labels

  # Input validation (includes ellmer_params)
  ._validate_simulation_inputs(prompt, items, factors,
                               design$metadata$models, provider,
                               host_url, design$metadata$system_prompt,
                               iterations,
                               response_schema, seeds, ellmer_params,
                               delay)

  # Resolve a NULL host_url. For local inference providers (ollama,
  # lmstudio) it defaults to the standard localhost endpoint (ollama on
  # port 11434, LM Studio on its default port 1234). For
  # commercial providers it stays NULL so ellmer uses its built-in
  # default endpoint. openai_compatible requires an explicit URL.
  if (is.null(host_url)) {
    if (tolower(provider) == "ollama") {
      host_url <- "http://localhost:11434"
    } else if (tolower(provider) == "lmstudio") {
      host_url <- "http://localhost:1234"
    } else if (tolower(provider) == "openai_compatible") {
      stop("host_url is required when provider is 'openai_compatible'.\n",
           "Pass the base URL of your OpenAI-compatible server, e.g.\n",
           "  host_url = 'http://localhost:1234/v1'.", call. = FALSE)
    }
  }

  # Default to single-integer rating schema if user does not supply one
  if (is.null(response_schema)) {
    warning("No response schema specified -- defaulting to a single integer rating")
    response_schema <- ellmer::type_object(
      rating = ellmer::type_integer("Rating")
    )
  }

  # Capture call arguments for checkpoint validation on resume
  call_args <- list(
    prompt          = prompt,
    items           = items,
    factors         = factors,
    models          = design$metadata$models,
    provider        = provider,
    host_url        = host_url,
    system_prompt   = design$metadata$system_prompt,
    iterations          = iterations,
    response_schema = response_schema,
    seeds           = seeds,
    max_text_length = max_text_length,
    max_retries     = max_retries,
    backoff_base    = backoff_base,
    backoff_max     = backoff_max,
    ellmer_params   = ellmer_params,
    delay           = delay,
    track_energy    = track_energy,
    strip_items     = strip_items
  )

  # Hash of call args -- stored in checkpoint for resume validation.
  # track_energy is excluded: it does not affect the LLM calls themselves
  # (only measurement), and excluding it keeps the hash backward-compatible
  # with checkpoints created before track_energy was tracked.
  # strip_items is excluded the same way: it only affects what is stored in
  # the returned result, not the calls themselves, so old checkpoints
  # (without the field) stay resumable.
  call_args_for_hash <- call_args
  call_args_for_hash$track_energy <- NULL
  call_args_for_hash$strip_items <- NULL
  call_args_for_hash$response_schema <- ._describe_response_schema(call_args_for_hash$response_schema)
  call_args_hash <- digest::digest(call_args_for_hash)

  # Build full task grid from design base + iterations
  base_grid <- design$design
  tasks <- ._extend_grid_with_iterations(base_grid, iterations)
  total_calls <- nrow(tasks)

  # Check for existing checkpoint
  resuming <- FALSE
  if (!is.null(checkpoint_dir)) {
    checkpoint <- ._load_checkpoint(checkpoint_dir, call_args_hash)
    if (!is.null(checkpoint)) {
      resuming <- TRUE
      if (verbose) {
        message("Resuming from checkpoint at call ", checkpoint$seed_idx,
                " (", nrow(checkpoint$results), " completed calls)")
      }
    }
  }

  # Seeds + result buffer
  if (resuming) {
    all_seeds <- checkpoint$seed_array
    seed_idx <- checkpoint$seed_idx
    result_count <- nrow(checkpoint$results)
  } else {
    all_seeds <- ._generate_seeds(total_calls, seeds)
    seed_idx <- 1
    result_count <- 0
  }

  checkpoint_counter <- 0

  sim_start_time <- Sys.time()

  # Optional per-call energy consumption tracking (codecarbon via reticulate).
  # "auto" (default) tracks only for local inference; "on" forces tracking;
  # "off" disables. Degrades gracefully when reticulate/codecarbon is missing.
  # We only *warn* about unavailability when the user explicitly requested it
  # (track_energy = "on"); when the "auto" default resolves to tracking but the
  # dependency is absent, we silently skip so it does not noise up every local
  # run / test.
  tracker <- NULL
  energy_explicit <- tolower(trimws(as.character(track_energy))) %in% c("on", "true", "yes")
  do_energy <- ._resolve_track_energy(track_energy, provider, host_url)
  if (do_energy) {
    if (._emissions_available()) {
      tracker <- tryCatch(
        ._start_emissions_tracker(._create_emissions_tracker()),
        error = function(e) NULL
      )
      if (is.null(tracker)) {
        if (energy_explicit) {
          warning("Energy tracking requested, but codecarbon failed to start. Continuing without energy tracking.",
                  call. = FALSE)
        }
      } else {
        on.exit(._stop_emissions_tracker(tracker), add = TRUE)
        if (!._is_local_inference(provider, host_url)) {
          message("Energy tracking is enabled, but provider '", provider,
                  "' targets remote inference; codecarbon only measures local hardware overhead.",
                  call. = FALSE)
        }
      }
    } else if (energy_explicit) {
      warning("Energy tracking requested, but the 'reticulate' or 'codecarbon' package is unavailable. Continuing without energy tracking.",
              call. = FALSE)
    }
  }

  # Run simulation loop (wrapped for error-time checkpoint save)
  result_df <- ._run_simulation_loop(
    tasks = tasks,
    items = items,
    prompt = prompt,
    provider = provider,
    host_url = host_url,
    response_schema = response_schema,
    all_seeds = all_seeds,
    seed_idx = seed_idx,
    result_count = result_count,
    resume_results = if (resuming) checkpoint$results else NULL,
    checkpoint_counter = checkpoint_counter,
    checkpoint_dir = checkpoint_dir,
    checkpoint_interval = checkpoint_interval,
    cleanup_on_success = cleanup_on_success,
    call_args_hash = call_args_hash,
    call_args = call_args,
    max_retries = max_retries,
    backoff_base = backoff_base,
    backoff_max = backoff_max,
    ellmer_params = ellmer_params,
    delay = delay,
    verbose = verbose,
    show_errors = show_errors,
    tracker = tracker,
    ...
  )

  # Defensive probe: if energy tracking was active and at least one call
  # actually ran, but no per-call energy was recorded, warn. This surfaces a
  # codecarbon version whose per-task API (start_task/stop_task) does not
  # expose energy, which would otherwise silently yield all-NA energy_kwh.
  if (!is.null(tracker) && "energy_kwh" %in% names(result_df) && nrow(result_df) > 0L &&
      any(is.finite(result_df[["duration_ms"]])) &&
      all(is.na(result_df[["energy_kwh"]]))) {
    warning(
      "Energy tracking was active, but no per-call energy was recorded ",
      "(all energy_kwh values are NA). Your installed codecarbon version may ",
      "not expose per-task energy via stop_task(). Check the codecarbon API, ",
      "or set track_energy = 'off' to disable tracking.",
      call. = FALSE
    )
  }

  # Slim long factor levels to short IDs
  slim_out <- ._slim_factor_levels(result_df, factors, factor_labels, max_text_length)

  sim_end_time <- Sys.time()

  rownames(slim_out$result_df) <- 1:nrow(tasks)
  result <- ._build_simulation_result(
    data            = slim_out$result_df,
    call_args       = call_args,
    call_args_hash = call_args_hash,
    full_call       = match.call(),
    condition_grid  = tasks,
    seeds           = all_seeds,
    factor_mappings = slim_out$factor_mappings,
    start_time      = sim_start_time,
    end_time        = sim_end_time
  )

  # Optionally redact the item-text vector from the result's metadata. This
  # runs after the call_args_hash above (computed over the full with-items
  # arguments), so the stored hash is the true run identity.
  if (strip_items) {
    result <- ._strip_result(result)
  }

  result
}

#' Apply inter-call delay
#'
#' Internal wrapper around [Sys.sleep()] that allows mocking in tests.
#'
#' @param seconds Numeric >= 0. Seconds to sleep.
#'
#' @keywords internal
._apply_delay <- function(seconds) {
  if (seconds > 0) Sys.sleep(seconds)
}

# ------------------------------------------------------------------
# Inner simulation loop -- wrapped for error-time checkpoint save
# ------------------------------------------------------------------

._run_simulation_loop <- function(tasks, items, prompt, provider, host_url,
                                  response_schema, all_seeds, seed_idx,
                                  result_count,
                                  resume_results = NULL,
                                  checkpoint_counter,
                                  checkpoint_dir, checkpoint_interval,
                                  cleanup_on_success, call_args_hash,
                                  call_args,
                                  max_retries, backoff_base, backoff_max,
                                  ellmer_params,
                                  delay,
                                  verbose,
                                  show_errors,
                                  tracker = NULL,
                                  ...) {

  total_calls <- nrow(tasks)

  # Pre-allocated result list -- bind_rows only at checkpoint time & end
  all_results <- vector("list", total_calls)

  # When resuming, pre-fill completed results from the checkpoint so that
  # periodic saves and the final bind_rows include previously finished calls.
  if (!is.null(resume_results) && result_count > 0L) {
    all_results[seq_len(result_count)] <- split(
      resume_results, seq_len(result_count)
    )
  }

  calls_per_model <- total_calls / length(unique(tasks$model))
  total_models <- length(unique(tasks$model))
  model_order <- unique(tasks$model)

  current_model <- NULL
  call_in_model <- 0
  completed_calls <- 0
  model_elapsed_start <- Sys.time()

  # Progress bar created lazily at first model transition
  pb <- NULL

  # The error handler below references the loop index `t` to save a
  # checkpoint. Initialize it (to the next call to be run) so that an
  # error raised before the first loop iteration has started cannot make
  # the handler itself fail with "object 't' not found", masking the
  # original error and losing the checkpoint save.
  t <- result_count + 1L

  withCallingHandlers(
    {
      for (t in seq_len(total_calls)) {
        if (t < seed_idx) next

        # Model transition?
        if (is.null(current_model) || tasks$model[t] != current_model) {
          current_model <- tasks$model[t]
          m_idx <- which(model_order == current_model)

          # Compute completed calls for this model (resume case)
          model_start <- (m_idx - 1) * calls_per_model
          model_end <- m_idx * calls_per_model
          completed_calls <- max(0, min(seed_idx - 1, model_end) - model_start)

          if (verbose) {
            cat(sprintf("\nModel %d/%d: %s\n",
                        m_idx, total_models, current_model))
            if (is.null(pb)) {
              pb <- utils::txtProgressBar(
                max = calls_per_model, initial = 0,
                style = 3, width = 50
              )
            }
            utils::setTxtProgressBar(pb, completed_calls)
          }

          call_in_model <- 0
          model_elapsed_start <- Sys.time()
        }

        call_in_model <- call_in_model + 1
        task <- tasks[t, ]
        item <- items[task$item_id]

        filled_prompt <- ._fill_placeholders(prompt, task, item)

        row_df <- ._run_single_call(
          condition = task,
          item_id   = task$item_id,
          filled_prompt = filled_prompt,
          response_schema = response_schema,
          seed = all_seeds[t],
          provider = provider,
          host_url = host_url,
          max_retries = max_retries,
          backoff_base = backoff_base,
          backoff_max = backoff_max,
          ellmer_params = ellmer_params,
          show_errors = show_errors,
          tracker = tracker,
          ...
        )

        result_count <- result_count + 1
        all_results[[result_count]] <- row_df

        # Inter-call delay (0 by default, i.e. no-op)
        ._apply_delay(delay)

        # Update per-model progress bar
        if (verbose) {
          elapsed <- as.numeric(difftime(Sys.time(), model_elapsed_start, units = "secs"))
          remaining <- calls_per_model - completed_calls - call_in_model
          total_model_calls <- completed_calls + call_in_model
          eta <- if (total_model_calls > 1) {
            elapsed / total_model_calls * remaining
          } else {
            NA
          }
          eta_label <- if (is.na(eta)) "" else sprintf(" (~%.0fs remaining)", eta)
          pct <- 100 * (completed_calls + call_in_model) / calls_per_model
          utils::setTxtProgressBar(
            pb, completed_calls + call_in_model,
            sprintf("%s: %.1f%%%s", current_model, pct, eta_label)
          )
        }

        # Periodic checkpoint save
        checkpoint_counter <- checkpoint_counter + 1
        if (checkpoint_counter >= checkpoint_interval) {
          result_df <- dplyr::bind_rows(all_results[1:result_count])
          ._save_checkpoint(result_df, all_seeds,
                           t + 1, call_args_hash, checkpoint_dir, call_args)
          checkpoint_counter <- 0
        }
      }

      # Close progress bar once at the end
      if (verbose && !is.null(pb)) {
        utils::setTxtProgressBar(pb, calls_per_model)
        close(pb)
      }
    },
    error = function(e) {
      if (!is.null(pb)) {
        utils::setTxtProgressBar(pb, calls_per_model)
        close(pb)
      }
      result_df <- dplyr::bind_rows(all_results[1:result_count])
      ._save_checkpoint(result_df, all_seeds,
                       t, call_args_hash, checkpoint_dir, call_args)
    }
  )

  result_df <- dplyr::bind_rows(all_results)

  # Final save only when checkpoint is being retained
  if (!cleanup_on_success && !is.null(checkpoint_dir)) {
    ._save_checkpoint(result_df, all_seeds,
                     total_calls + 1, call_args_hash, checkpoint_dir, call_args)
  }

  # Clean up checkpoint on success
  if (cleanup_on_success && !is.null(checkpoint_dir) && dir.exists(checkpoint_dir)) {
    unlink(checkpoint_dir, recursive = TRUE)
  }

  return(result_df)
}

# ------------------------------------------------------------------
# Single LLM call -- returns a one-row data frame
# ------------------------------------------------------------------

._run_single_call <- function(condition, item_id, filled_prompt,
                              response_schema, seed, provider, host_url,
                              max_retries, backoff_base, backoff_max,
                              ellmer_params,
                              show_errors,
                              tracker = NULL,
                              ...) {

  call_start <- Sys.time()

  # Resolve per-model ellmer_params.
  # Per-model params are a list of lists (values are lists). Global params
  # are a flat list (values are scalars/vectors, not lists).
  # Use any(vapply(...)) to be order-independent (mirrors validation above).
  if (!is.null(ellmer_params) &&
      !is.null(names(ellmer_params)) && all(nzchar(names(ellmer_params))) &&
      any(vapply(ellmer_params, is.list, logical(1)))) {
    resolved_params <- ellmer_params[[condition$model]]
  } else {
    resolved_params <- ellmer_params
  }

  chat_handle <- ._create_chat_handle(
    provider = provider,
    model    = condition$model,
    host_url = host_url,
    system_prompt = condition$system_prompt,
    seed = seed,
    ellmer_params = resolved_params,
    ...
  )

  measured <- ._measure_call_energy(tracker, function() {
    ._dispatch_with_retry(chat_handle, filled_prompt, response_schema,
                          max_retries, backoff_base, backoff_max)
  })
  energy_kwh <- measured$energy_kwh
  llm_result <- measured$result

  if (show_errors && !is.na(llm_result$metadata$failure_reason)) {
    message(sprintf("[ERROR] model=%s, item_id=%d, iteration=%d: %s",
                    condition$model,
                    condition$item_id,
                    condition$iteration,
                    llm_result$metadata$failure_reason))
  }

  temperature_val <- if (is.list(resolved_params) &&
                         "temperature" %in% names(resolved_params)) {
    resolved_params[["temperature"]]
  } else {
    NA_real_
  }

  base_row <- data.frame(
    temperature          = temperature_val,
    iteration_start_time = call_start,
    duration_ms          = llm_result$metadata$duration_ms,
    tokens_in            = llm_result$metadata$tokens_in,
    tokens_out           = llm_result$metadata$tokens_out,
    cost_usd             = llm_result$metadata$cost_usd,
    failure_reason       = llm_result$metadata$failure_reason,
    number_of_retries    = llm_result$metadata$number_of_retries,
    seed                 = seed,
    energy_kwh           = energy_kwh,
    stringsAsFactors = FALSE
  )

  schema_fields <- ._extract_schema_fields(llm_result$parsed, response_schema)
  cbind(condition, base_row, schema_fields)
}


#' Generate seeds for LLM calls
#'
#' Creates a numeric vector of unique seeds, one per LLM call.
#'
#' @param n The total number of seeds required.
#' @param seeds Optional pre-generated seeds. If `NULL`, seeds are drawn
#'   uniformly from the integer range `1` to `1e9` without replacement.
#'
#' @return A numeric vector of length `n`.
#'
#' @keywords internal
._generate_seeds <- function(n, seeds = NULL) {
  if (is.null(seeds)) {
    # sample.int() samples directly from the range without materializing
    # the full 1:1e9 vector (a ~4 GB allocation).
    sample.int(1e9, size = n, replace = FALSE)
  } else {
    checkmate::assertNumeric(seeds, len = n, any.missing = FALSE)
    seeds
  }
}
#' Replace long factor levels with short IDs to slim result rows
#'
#' Uses the pre-generated factor labels from the design metadata as the
#' authoritative source for IDs. For factors that exceed \code{max_text_length}
#' characters, short IDs (e.g. \code{example_1}) are used.
#'
#' @param result_df The results data frame from the simulation loop.
#' @param factors The named list of experimental factors passed to
#'   \code{llm_simulation()}.
#' @param factor_labels Named list of pre-generated factor labels from
#'   \code{sim_design$metadata$factor_labels}.
#' @param max_text_length Integer. Factor levels whose unique values exceed
#'   this character count will be ID'd. Set to \code{NULL} (or \code{0}) to
#'   disable.
#'
#' @return A list with \code{result_df} (the slimmed data frame) and
#'   \code{factor_mappings} (named list of data frames with `id` and `level` columns
#'   for every factor in the intersection of factors and result_df columns).
#'
#' @keywords internal
._slim_factor_levels <- function(result_df, factors, factor_labels, max_text_length = 20) {
  if (is.null(max_text_length) || max_text_length <= 0 || nrow(result_df) == 0) {
    return(list(result_df = result_df, factor_mappings = list()))
  }

  mappings <- list()

  for (fac_name in intersect(names(factors), names(result_df))) {
    # Use the original factor-level order (same order as factor_labels) rather
    # than unique(result_df[...]) whose order depends on row appearance.
    levels <- as.character(factors[[fac_name]])
    ids <- factor_labels[[fac_name]]

    needs_slim <- any(nchar(levels, type = "chars") > max_text_length)
    if (!needs_slim) {
      ids <- as.character(levels)
    }

    result_df[[fac_name]] <- ids[match(result_df[[fac_name]], levels)]

    mappings[[fac_name]] <- data.frame(id = ids, level = as.character(levels),
                                       stringsAsFactors = FALSE)
  }

  list(result_df = result_df, factor_mappings = mappings)
}

#' Extract schema fields from an LLM response
#'
#' Dynamically builds a one-row data frame with columns matching the
#' response schema, populated from the parsed LLM response.
#'
#' @param parsed A list of parsed response fields, or `NULL` on failure.
#' @param response_schema An ellmer `type_object` defining the expected
#'   response structure.
#'
#' @return A one-row data frame with columns matching the schema fields.
#'
#' @keywords internal
._extract_schema_fields <- function(parsed, response_schema = NULL) {
  if (is.null(parsed)) {
    if (!is.null(response_schema)) {
      field_names <- names(response_schema@properties)
      fields <- matrix(NA, nrow = 1, ncol = length(field_names))
      colnames(fields) <- field_names
      return(as.data.frame(fields, stringsAsFactors = FALSE))
    }
    return(data.frame(stringsAsFactors = FALSE))
  }

  # chat_structured with type_object returns a list or one-row data.frame
  if (is.data.frame(parsed)) {
    one_row <- parsed[1, , drop = FALSE]
    if (nrow(parsed) > 1) {
      warning("LLM output consists of more than one row in a data frame - only the first row is used")
    }
  } else if (is.list(parsed)) {
    one_row <- as.data.frame(as.list(parsed), stringsAsFactors = FALSE)
  } else {
    # Scalar fallback
    one_row <- data.frame(response = as.character(parsed), stringsAsFactors = FALSE)
  }

  # Ensure all columns are simple vectors (flatten any list-columns)
  for (col in names(one_row)) {
    val <- one_row[[col]]
    if (is.list(val)) {
      one_row[[col]] <- sapply(val, function(x) {
        if (is.data.frame(x)) paste(unlist(x), collapse = "; ")
        else as.character(x)
      })
    }
  }

  as.data.frame(one_row, stringsAsFactors = FALSE)
}

#' @importFrom stats complete.cases
NULL

utils::globalVariables(
  c(".data", "across", "all_of", "cur_data", "desc",
    "n", "n_na", "na_rate", "sd",
    "cor", "correlation", "cor_lb", "cor_ub",
    "cor_mcse_ci_lb", "cor_mcse_ci_ub",
    "cor_lb_mean", "cor_ub_mean",
    "mae", "rmse", "n_iter", "item_id", "item_text",
    "dimension", "levels")
)
