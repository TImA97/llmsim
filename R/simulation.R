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

#' Replace the values of `...` arguments in a stored call
#'
#' Arguments passed through `...` are forwarded to `ellmer::chat()` and often
#' carry credentials (API keys, auth headers). The stored call keeps their
#' names but replaces each value with the string `"<not stored>"`, so a saved
#' result or reproducibility bundle never contains them.
#'
#' @param call A call object, as returned by [match.call()].
#' @param known_params Character vector of the function's named parameters.
#'
#' @return The modified call.
#'
#' @keywords internal
._redact_dots_in_call <- function(call, known_params) {
  arg_names <- names(call)
  if (is.null(arg_names)) return(call)
  for (i in seq_along(call)[-1]) {
    if (!(arg_names[i] %in% known_params)) {
      call[[i]] <- "<not stored>"
    }
  }
  call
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
#' @param provider The service that runs the models, e.g. `"ollama"`,
#'   `"lmstudio"`, `"openai"`, `"anthropic"`, `"google_gemini"`, `"groq"` or
#'   `"openrouter"`. Any provider name known to `ellmer::chat()` works.
#'   Default `"ollama"`.
#'
#'   **Your own server.** If you run models on a server that offers the
#'   OpenAI interface (vLLM, SGLang, a university service, ...), use
#'   `provider = "openai_compatible"` together with the server's address in
#'   `host_url`, e.g. `host_url = "http://my-server:8000/v1"`. For LM Studio,
#'   `provider = "lmstudio"` does the same and adds the `/v1` for you.
#'
#'   **Models from different providers in one design.** Put the provider in
#'   front of the model name, separated by `/`:
#'   `models = c("ollama/llama3.1:8b", "openai/gpt-4.1-nano")`. A model
#'   without such a prefix uses `provider`.
#'
#'   **Model names that contain a `/`.** OpenRouter, LM Studio and similar
#'   services name models after their maker, e.g. `"openai/gpt-oss-20b"`.
#'   If `provider` is one of these services (`"openrouter"`, `"lmstudio"`,
#'   `"openai_compatible"`, `"vllm"`, ...), such names are used as they are:
#'   `"openai/gpt-oss-20b"` then means "this model on your LM Studio", not
#'   "a model at OpenAI". To combine such a service with other providers,
#'   add the service name in front:
#'   `models = c("ollama/llama3.1:8b", "openrouter/openai/gpt-4o-mini")`.
#' @param host_url Endpoint URL of the provider, or `NULL` (default) to use
#'   the provider's standard endpoint: `OLLAMA_BASE_URL` or
#'   `"http://localhost:11434"` for `"ollama"`, `"http://localhost:1234"` for
#'   `"lmstudio"`, and ellmer's built-in endpoint for cloud providers.
#'   `"openai_compatible"` servers require a URL pointing to the base of the
#'   API (e.g., `"http://your_url/v1"`).
#'
#'   A single URL applies to all models that use `provider`. Models whose
#'   name carries a different provider prefix (e.g. `"openai/gpt-4.1-nano"`
#'   in an Ollama design) use that provider's own endpoint. To give models
#'   different URLs, pass a vector named by model, e.g.
#'   `c("ollama/llama3.1:8b" = "http://gpu-server:11434",
#'   "lmstudio/qwen/qwen3-8b" = "http://localhost:1234")`; models not listed
#'   use their provider's standard endpoint. The endpoint used for each model
#'   is stored in `result$metadata$endpoints`, together with the model
#'   digest, parameter size and quantization reported by Ollama servers.
#' @param response_schema An ellmer `type_object` that defines the expected
#'   structure of the LLM response. For example,
#'   `type_object(rating = type_integer("Rating"))` instructs the LLM to
#'   return a single integer rating. Each field becomes a result column of
#'   the declared type (integer, double, logical, or character for strings
#'   and enums). Array and object fields are stored as JSON text. A value
#'   that cannot be converted to its declared type is stored as `NA` and
#'   explained in `failure_reason`. Field names must not repeat a built-in
#'   result column or a factor name. If `NULL`, defaults to
#'   `type_object(rating = type_integer("Rating"))` with a warning.
#' @param seeds Optional vector of whole-number seeds, one per LLM call
#'   (`nrow(design$design) * iterations`, in the order of the condition grid).
#'   If `NULL`, seeds are drawn from `1` to `1e9` without replacement using
#'   R's random number generator, so calling [set.seed()] beforehand makes
#'   them reproducible. The seeds used are always stored in
#'   `result$metadata$seeds`; pass them back via `seeds` (or use
#'   `replicate_simulation(seeds = "same")`) to repeat a run.
#'
#'   A seed makes sampling repeatable only where the provider supports it
#'   (e.g. Ollama, OpenAI-compatible servers, Gemini). Providers that ignore
#'   seeds (e.g. OpenAI, Anthropic) get no seed, their rows have `seed = NA`,
#'   and a warning is given. Even with a seed, outputs can differ across
#'   hardware, software versions and model updates.
#' @param checkpoint_dir Optional directory path for saving intermediate
#'   results during the simulation. When set, partial results are written
#'   to `checkpoint.rds` in this directory every `checkpoint_interval` calls,
#'   and also when the run stops because of an error or a user interrupt
#'   (Ctrl-C / Esc). An interrupted run can then be resumed with
#'   [continue_simulation()], or by calling `llm_simulation()` again with the
#'   same arguments. Use a stable path (not `tempfile()`), so the checkpoint
#'   survives a crashed R session. If `NULL` (default), no checkpointing
#'   occurs -- suitable for short runs only.
#' @param checkpoint_interval Integer >= 1. Number of LLM calls between
#'   checkpoint saves. Default `50`.
#' @param cleanup_on_success Logical. When `TRUE` (default), the checkpoint
#'   file is deleted once the simulation has completed and its result has
#'   been built; the directory is removed too if nothing else is in it.
#'   When `FALSE`, the checkpoint is kept for audit purposes.
#' @param max_retries Integer. Maximum number of retry attempts per LLM call
#'   before giving up. Only transient errors are retried: rate limits
#'   (HTTP 429), timeouts, server errors (HTTP 5xx), overloaded servers and
#'   failed connections. Other errors (e.g. invalid API key, unknown model,
#'   bad request) fail immediately. The number of retries is recorded in
#'   `number_of_retries`. Default `3`.
#' @param backoff_base Numeric. Delay in seconds before the first retry;
#'   each further retry waits twice as long, up to `backoff_max`. Default `5`
#'   (i.e. 5, 10, 20 seconds).
#' @param backoff_max Numeric. Maximum delay between retries in seconds.
#'   Default `60`.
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
#' @param ellmer_params Optional named list of parameters passed to
#'   `ellmer::params()` for each LLM call, e.g. `list(temperature = 0.7,
#'   max_tokens = 200)`. Valid names are the arguments of
#'   [ellmer::params()] (`temperature`, `top_p`, `top_k`, `max_tokens`,
#'   `stop_sequences`, `reasoning_effort`, ...). Other names are sent to the
#'   provider as extra request fields; a name that looks like a typo of a
#'   standard one (e.g. `tempreature`) gives a warning. `temperature` must
#'   be a number. To set parameters per model, add an
#'   entry named exactly like the model whose value is a list:
#'   `list(temperature = 0.7, "llama3.1:8b" = list(temperature = 0.2))`.
#'   Entries that are not lists apply to all models; a model's own entry
#'   overrides them. `seed` is always set per call (see `seeds`) and cannot
#'   be set here. `temperature` must be a single number and is recorded in
#'   the `temperature` result column (`NA` when not set). Default `NULL`.
#' @param delay Numeric >= 0. Seconds to sleep between successive LLM
#'   calls, across all models. Useful for avoiding rate limits on
#'   local or cloud providers. Default `0` (no delay).
#' @param track_energy Character scalar controlling energy consumption
#'   tracking (via the Python `codecarbon` package, accessed through
#'   `reticulate`):
#'   - `"auto"` (default): track only when inference is local (e.g.
#'     `provider` is `"ollama"`, `"lmstudio"`, `"openai_compatible"`, or
#'     `host_url` points at localhost / a private network). Skipped for
#'     commercial providers, where inference runs on remote servers.
#'   - `"on"`: always track, even for commercial providers (only the
#'     local hardware overhead is measured).
#'   - `"off"`: never track.
#'
#'   Energy is measured in blocks of consecutive calls, because codecarbon
#'   needs about 1.5 seconds to measure one block (plus a few seconds to
#'   start and stop). A block ends at each checkpoint save (every
#'   `checkpoint_interval` calls, also without `checkpoint_dir`), when the
#'   next call uses another model (with `call_order = "grid"` or
#'   `"random_within_model"`), and when the run ends or stops; blocks at a
#'   model change can therefore be shorter. The measured
#'   blocks are stored in `result$metadata$energy_blocks` (model, calls
#'   covered, seconds, `energy_kwh`); these are the actual measurements. The
#'   result column `energy_kwh_share` gives each call a share of its block's
#'   energy in proportion to the call's duration. These shares are estimates,
#'   not measurements of single calls: they add up to the measured blocks, so
#'   totals per model are exact, while values per condition, item or call
#'   within a model are approximate. With `call_order = "random"` a block
#'   can contain several models (model `"mixed"`), so per-model totals are
#'   approximate too. Use `track_energy = "off"` when energy is not needed.
#'   Tracking degrades gracefully: if `reticulate` or `codecarbon` is
#'   unavailable, a warning is emitted and the shares are `NA`.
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
#'   [remove_items()]. Default \code{FALSE} (items are stored).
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
#' @param call_order Order in which the LLM calls are run:
#'   - `"grid"` (default): condition-grid order. Models run one after
#'     another, and all iterations of a condition run back to back.
#'   - `"random_within_model"`: models run one after another, but the calls
#'     of each model are shuffled. Recommended for local backends (Ollama,
#'     LM Studio), where switching models is slow.
#'   - `"random"`: all calls are shuffled. Recommended for cloud APIs.
#'
#'   Shuffling prevents slow changes during a run (server load, rate
#'   limiting, provider-side model updates) from lining up with particular
#'   conditions. The order is derived from the seeds, so it is reproducible
#'   and a resumed run continues in the same order. Results are always
#'   returned in grid order; the run order is stored in
#'   `result$metadata$run_order` and the start time of each call in
#'   `iteration_start_time`.
#' @param ... Additional arguments passed to `ellmer::chat()`.
#'   Use these to supply provider-specific options like API keys,
#'   headers, or extra request body parameters.
#'
#' @return A \code{sim_result} S3 object containing a \code{data} element
#'   (data frame with one row per LLM call including columns:
#'   `model`, `system_prompt`, `item_id`, `iteration`, `temperature`,
#'   `condition_id`, `number_of_retries`, `iteration_start_time`, `duration_ms`,
#'   `tokens_in`, `tokens_out`, `cost_usd`, `failure_reason`, `raw_response`,
#'   `seed`, `energy_kwh_share`, plus dynamic columns from `response_schema`).
#'   `failure_reason` is `NA` for successful calls; for failed or invalid
#'   calls it holds the error message and `raw_response` the model's answer
#'   as returned (`NA` when the request itself failed, at most 10,000
#'   characters). The \code{metadata} element holds the call (with `...`
#'   values removed), call arguments, call argument hash, condition grid,
#'   seeds, run order, model endpoints, measured energy blocks, timing, versions, and factor
#'   slimming mappings.
#'
#' @section Prompt Templates:
#' Prompt templates use `{{placeholder}}` syntax. The reserved placeholder
#' `item` is filled from the `items` argument in the design. All other
#' placeholders must have a matching entry in `factors`.
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = c("llama3.1:8b", "mistral"),
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c("formal", "casual"))
#' )
#' result <- llm_simulation(design, iterations = 2, provider = "ollama",
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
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
                           backoff_base = 5,
                           backoff_max = 60,
                           max_text_length = 20,
                           verbose = TRUE,
                           show_errors = FALSE,
                           ellmer_params = NULL,
                           delay = 0,
                           track_energy = "auto",
                           strip_items = FALSE,
                           call_order = "grid",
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
  checkmate::assertChoice(call_order, c("grid", "random_within_model", "random"),
                          .var.name = "call_order")

  # Guard against typos of llm_simulation() arguments being swallowed by ...
  dots <- list(...)
  # These ellmer::chat() arguments are set by llm_simulation() itself
  managed <- intersect(names(dots), c("params", "system_prompt", "base_url",
                                      "model", "name"))
  if (length(managed) > 0) {
    stop("Argument(s) ", paste(managed, collapse = ", "), " cannot be passed through ",
         "...: llmsim sets them itself (use ellmer_params, the design's ",
         "system_prompt, host_url and models).", call. = FALSE)
  }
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

  # A NULL host_url for a local provider (ollama, lmstudio) is resolved to
  # its standard endpoint here, so the URL actually used is stored with the
  # call arguments. Cloud providers keep NULL (ellmer's built-in endpoint).
  if (is.null(host_url)) {
    if (tolower(provider) == "openai_compatible") {
      stop("host_url is required when provider is 'openai_compatible'.\n",
           "Pass the base URL of your OpenAI-compatible server, e.g.\n",
           "  host_url = 'http://localhost:1234/v1'.", call. = FALSE)
    }
    host_url <- ._default_host_url(provider)
  }

  # Provider, model name and endpoint of every model in the design
  endpoints <- ._model_endpoints(design$metadata$models, provider, host_url)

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
    strip_items     = strip_items,
    call_order      = call_order
  )
  # Non-secret options passed through ... (e.g. api_args) can change the
  # model's output, so they are stored and included in the hash.
  chat_args <- ._storable_chat_args(dots)
  if (!is.null(chat_args)) call_args$chat_args <- chat_args

  call_args_hash <- ._hash_call_args(call_args)

  # Build full task grid from design base + iterations. The grid must be the
  # one create_design() built from the stored arguments; an edited grid
  # could not be rebuilt when resuming or replicating the run.
  base_grid <- design$design
  expected_grid <- ._build_condition_grid(items, design$metadata$models,
                                          design$metadata$system_prompt, factors)
  if (!isTRUE(all.equal(base_grid, expected_grid, check.attributes = FALSE))) {
    stop("design$design does not match the design's prompt, items, models, ",
         "system prompts and factors. Create a new design with create_design() ",
         "instead of editing the condition grid.", call. = FALSE)
  }
  tasks <- ._extend_grid_with_iterations(base_grid, iterations)
  total_calls <- nrow(tasks)

  if (!is.null(seeds) && length(seeds) != total_calls) {
    stop("seeds must contain one seed per LLM call: expected ", total_calls,
         " (", nrow(base_grid), " design rows x ", iterations,
         " iterations), got ", length(seeds), ".", call. = FALSE)
  }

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
    if (length(all_seeds) != total_calls) {
      stop("The checkpoint in '", checkpoint_dir, "' holds ", length(all_seeds),
           " seeds for a run of ", total_calls, " calls.", call. = FALSE)
    }
    seed_idx <- checkpoint$seed_idx
    result_count <- nrow(checkpoint$results)
  } else {
    all_seeds <- ._generate_seeds(total_calls, seeds)
    seed_idx <- 1
    result_count <- 0
  }

  # Order in which the calls are run. Results are always returned in grid
  # order; the run order is derived from the seeds, so a resumed run
  # continues in the same order.
  run_order <- ._call_order(tasks, all_seeds, call_order)

  checkpoint_counter <- 0

  # Exact model versions where the server reports them (Ollama)
  endpoints <- ._add_model_info(endpoints)

  # A resumed run keeps the start time of the original run.
  sim_start_time <- if (resuming && !is.null(checkpoint[["call_args"]][["started_at"]])) {
    checkpoint[["call_args"]][["started_at"]]
  } else {
    Sys.time()
  }
  call_args$started_at <- sim_start_time

  # Optional per-call energy tracking (codecarbon via reticulate). "auto"
  # tracks when at least one model runs locally, "on" always tracks, "off"
  # never does. A missing or failing codecarbon only triggers a warning when
  # tracking was requested explicitly (track_energy = "on"); under "auto"
  # the run continues without tracking.
  tracker <- NULL
  energy_explicit <- track_energy == "on"
  any_local <- any(mapply(._is_local_inference, endpoints$provider,
                          endpoints$base_url))
  do_energy <- track_energy == "on" || (track_energy == "auto" && any_local)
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
        if (!any_local) {
          message("Energy tracking is enabled, but provider '", provider,
                  "' targets remote inference; codecarbon only measures local hardware overhead.")
        }
      }
    } else if (energy_explicit) {
      warning("Energy tracking requested, but the 'reticulate' or 'codecarbon' package is unavailable. Continuing without energy tracking.",
              call. = FALSE)
    }
  }

  # Run simulation loop (wrapped for error-time checkpoint save)
  result_df <- ._run_simulation_loop(
    tasks = tasks[run_order, , drop = FALSE],
    seed_order = run_order,
    per_model_progress = call_order != "random",
    items = items,
    prompt = prompt,
    provider = provider,
    host_url = host_url,
    response_schema = response_schema,
    all_seeds = all_seeds,
    seed_idx = seed_idx,
    result_count = result_count,
    resume_results = if (resuming) checkpoint$results else NULL,
    resume_energy_blocks = if (resuming) checkpoint[["energy_blocks"]] else NULL,
    checkpoint_counter = checkpoint_counter,
    checkpoint_dir = checkpoint_dir,
    checkpoint_interval = checkpoint_interval,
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

  energy_blocks <- attr(result_df, "energy_blocks")
  attr(result_df, "energy_blocks") <- NULL

  # Defensive probe: if energy tracking was active and at least one call
  # actually ran, but no block energy was recorded, warn. This surfaces a
  # codecarbon version whose task API (start_task/stop_task) does not
  # expose energy, which would otherwise silently yield all-NA energy values.
  if (!is.null(tracker) && nrow(result_df) > 0L &&
      any(is.finite(result_df[["duration_ms"]])) &&
      all(is.na(result_df[["energy_kwh_share"]]))) {
    warning(
      "Energy tracking was active, but no energy was recorded ",
      "(all energy_kwh_share values are NA). Your installed codecarbon version may ",
      "not expose task energy via stop_task(). Check the codecarbon API, ",
      "or set track_energy = 'off' to disable tracking.",
      call. = FALSE
    )
  }

  if (nrow(result_df) == total_calls) {
    result_df <- result_df[order(run_order), , drop = FALSE]
  }

  ._warn_failed_calls(result_df)

  unseeded <- unique(result_df$model[is.na(result_df$seed)])
  if (length(unseeded) > 0) {
    warning("The provider of model(s) ", paste(unseeded, collapse = ", "),
            " does not support seeds, so these calls were not seeded ",
            "(their seed column is NA). Their outputs cannot be reproduced ",
            "by seed.", call. = FALSE)
  }

  if (nrow(result_df) != total_calls) {
    stop("The simulation produced ", nrow(result_df), " result rows for ",
         total_calls, " calls.",
         if (!is.null(checkpoint_dir))
           paste0(" The checkpoint in '", checkpoint_dir, "' has been kept."),
         call. = FALSE)
  }

  # Slim long factor levels to short IDs
  slim_out <- ._slim_factor_levels(result_df, factors, factor_labels, max_text_length)

  sim_end_time <- Sys.time()

  rownames(slim_out$result_df) <- seq_len(total_calls)
  result <- ._build_simulation_result(
    data            = slim_out$result_df,
    call_args       = call_args,
    call_args_hash = call_args_hash,
    full_call       = ._redact_dots_in_call(match.call(), known_params),
    condition_grid  = tasks,
    seeds           = all_seeds,
    factor_mappings = slim_out$factor_mappings,
    start_time      = sim_start_time,
    end_time        = sim_end_time,
    endpoints       = endpoints,
    run_order       = run_order,
    energy_blocks   = energy_blocks
  )

  # Optionally redact the item-text vector from the result's metadata. This
  # runs after the call_args_hash above (computed over the full with-items
  # arguments), so the stored hash is the true run identity.
  if (strip_items) {
    result <- ._strip_result(result)
  }

  # The checkpoint is only removed once the complete result exists in memory.
  if (cleanup_on_success && !is.null(checkpoint_dir)) {
    ._remove_checkpoint(checkpoint_dir)
  }

  result
}

#' Select the `...` arguments that may be stored with a result
#'
#' Arguments whose name suggests a credential (API key, token, password,
#' auth header, ...) are left out; all other named arguments are kept.
#'
#' @param dots The `list(...)` passed to [llm_simulation()].
#'
#' @return A named list, or `NULL` if nothing is kept.
#'
#' @keywords internal
._storable_chat_args <- function(dots) {
  nm <- names(dots)
  if (length(dots) == 0 || is.null(nm)) return(NULL)
  secret <- grepl("key|token|secret|password|credential|header|auth", nm,
                  ignore.case = TRUE)
  keep <- dots[nzchar(nm) & !secret]
  if (length(keep) == 0) return(NULL)
  # Options such as api_args can hold credentials in nested elements
  drop_secrets <- function(x) {
    if (!is.list(x) || is.null(names(x))) return(x)
    x <- x[!grepl("key|token|secret|password|credential|header|auth", names(x),
                  ignore.case = TRUE)]
    lapply(x, drop_secrets)
  }
  keep <- lapply(keep, drop_secrets)
  # Sorted by name, so the order in which options are given does not
  # change the checkpoint hash
  keep[order(names(keep))]
}

#' Combine stored and newly supplied `...` arguments
#'
#' @param stored Named list of stored arguments (`call_args$chat_args`), or
#'   `NULL`.
#' @param supplied Named list of arguments supplied now; these take
#'   precedence over stored values of the same name.
#'
#' @return A list.
#'
#' @keywords internal
._merge_chat_args <- function(stored, supplied) {
  if (is.null(stored)) return(supplied)
  c(stored[setdiff(names(stored), names(supplied))], supplied)
}

#' Warn when LLM calls failed
#'
#' Failed calls are kept in the result (with `NA` responses), so a run can
#' finish "successfully" with many failures. This warning reports how many
#' calls failed and the most common reasons.
#'
#' @param result_df Result data frame with a `failure_reason` column.
#'
#' @return `invisible(NULL)`.
#'
#' @keywords internal
._warn_failed_calls <- function(result_df) {
  reasons <- result_df$failure_reason[!is.na(result_df$failure_reason)]
  if (length(reasons) == 0) return(invisible(NULL))
  # First line of each message, shortened, so similar errors group together
  short <- substr(sub("\n.*$", "", reasons), 1, 120)
  top <- sort(table(short), decreasing = TRUE)[seq_len(min(3, length(unique(short))))]
  warning(length(reasons), " of ", nrow(result_df), " LLM calls failed or ",
          "returned invalid values. Most common reasons:\n",
          paste0("  - ", names(top), " (", as.integer(top), "x)", collapse = "\n"),
          "\nSee the failure_reason column for details.", call. = FALSE)
}

#' Hash the call arguments that determine which LLM calls are made
#'
#' The hash is stored in each checkpoint, and a run only resumes from a
#' checkpoint whose hash matches. Settings that only affect pacing or what
#' is stored afterwards (`delay`, `max_text_length`, `track_energy`,
#' `strip_items`) and the run's start time are left out, so they can differ
#' when resuming. The
#' response schema is hashed through its plain-list description.
#'
#' @param call_args Named list of call arguments, as built by
#'   [llm_simulation()].
#'
#' @return Character scalar hash.
#'
#' @keywords internal
._hash_call_args <- function(call_args) {
  hashed <- call_args
  hashed[c("delay", "max_text_length", "track_energy", "strip_items",
           "started_at")] <- NULL
  # The default order is hashed like a missing value, so checkpoints
  # without a call_order entry still match.
  if (identical(hashed$call_order, "grid")) hashed$call_order <- NULL
  hashed$response_schema <- ._describe_response_schema(hashed$response_schema)
  # 10 and 10L describe the same run
  for (nm in c("iterations", "max_retries")) {
    if (is.numeric(hashed[[nm]])) hashed[[nm]] <- as.integer(hashed[[nm]])
  }
  for (nm in c("seeds", "backoff_base", "backoff_max")) {
    if (is.numeric(hashed[[nm]])) hashed[[nm]] <- as.numeric(hashed[[nm]])
  }
  digest::digest(hashed)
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

#' Draw the progress line
#'
#' Redraws the whole line (bar, percentage and remaining time) from its
#' start, so the remaining-time text replaces the previous one instead of
#' being appended to it.
#'
#' @param done Number of completed calls.
#' @param total Number of calls in the progress group.
#' @param remaining Estimated seconds left, or `NA`.
#' @param width Width of the bar in characters.
#'
#' @keywords internal
._draw_progress <- function(done, total, remaining = NA_real_, width = 50) {
  share <- if (total > 0) min(done / total, 1) else 1
  filled <- round(width * share)
  eta <- if (is.na(remaining) || done >= total) "" else
    paste0("~", ._format_duration(remaining), " left")
  # The fixed-width ETA field overwrites a longer previous text
  cat(sprintf("\r  |%s%s| %3d%% %-14s", strrep("=", filled), strrep(" ", width - filled),
              round(100 * share), eta))
  utils::flush.console()
  invisible(NULL)
}

#' Format a number of seconds as a short duration
#'
#' @param seconds Numeric scalar.
#'
#' @return Character scalar such as `"45s"`, `"12m"` or `"3.5h"`.
#'
#' @keywords internal
._format_duration <- function(seconds) {
  if (seconds < 90) {
    sprintf("%.0fs", seconds)
  } else if (seconds < 5400) {
    sprintf("%.0fm", seconds / 60)
  } else {
    sprintf("%.1fh", seconds / 3600)
  }
}

#' Determine the order in which the calls of a simulation are run
#'
#' `"grid"` runs the calls in condition-grid order (models one after
#' another; within a model, all iterations of a condition back to back).
#' `"random_within_model"` keeps models one after another but shuffles the
#' calls within each model. `"random"` shuffles all calls. Shuffling spreads
#' slow changes over time (server load, rate limiting, model updates) evenly
#' across conditions instead of confounding them with condition order.
#'
#' The shuffle uses a random number stream derived from the seeds, so the
#' same seeds always give the same order, and the user's random number
#' state is left unchanged.
#'
#' @param tasks Condition grid with one row per call.
#' @param seeds Seeds in grid order.
#' @param call_order One of `"grid"`, `"random_within_model"`, `"random"`.
#'
#' @return Integer vector: grid positions in run order.
#'
#' @keywords internal
._call_order <- function(tasks, seeds, call_order = "grid") {
  n <- nrow(tasks)
  if (call_order == "grid" || n < 2) return(seq_len(n))

  ._with_local_seed(sum(as.numeric(seeds)) %% .Machine$integer.max, {
    if (call_order == "random") {
      sample.int(n)
    } else {
      # Model blocks keep the grid's model order; calls within each block
      # are shuffled.
      model_seq <- unique(tasks$model)
      unlist(lapply(model_seq, function(m) {
        idx <- which(tasks$model == m)
        idx[sample.int(length(idx))]
      }), use.names = FALSE)
    }
  })
}

#' Evaluate an expression with a temporary random seed
#'
#' Sets the seed, evaluates `expr`, and restores the previous random number
#' state afterwards.
#'
#' @param seed Integer seed.
#' @param expr Expression to evaluate.
#'
#' @return The value of `expr`.
#'
#' @keywords internal
._with_local_seed <- function(seed, expr) {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = globalenv())
  on.exit({
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  set.seed(seed)
  expr
}

#' Run all LLM calls of a simulation
#'
#' Runs the calls in the order of the rows of `tasks`, skipping those
#' already completed in a checkpoint (`seed_idx`), and returns one result
#' row per call in that order. Checkpoints are written every
#' `checkpoint_interval` calls, on error or interrupt, and at the end.
#'
#' @param tasks Condition grid in run order.
#' @param seed_order Integer vector: for each row of `tasks`, its position
#'   in `all_seeds` (the grid position of the call).
#' @param per_model_progress Logical: show one progress bar per model (calls
#'   of a model run consecutively) instead of one bar for all calls.
#' @param all_seeds Seeds in grid order; stored unchanged in checkpoints.
#' @param seed_idx Position in `tasks` of the first call still to run.
#' @param result_count Number of calls already completed.
#' @param resume_results Data frame of completed calls from a checkpoint.
#' @inheritParams llm_simulation
#'
#' @return A data frame with one row per call, in run order.
#'
#' @keywords internal
._run_simulation_loop <- function(tasks, items, prompt, provider, host_url,
                                  response_schema, all_seeds, seed_idx,
                                  result_count,
                                  resume_results = NULL,
                                  checkpoint_counter,
                                  checkpoint_dir, checkpoint_interval,
                                  call_args_hash,
                                  call_args,
                                  max_retries, backoff_base, backoff_max,
                                  ellmer_params,
                                  delay,
                                  verbose,
                                  show_errors,
                                  tracker = NULL,
                                  seed_order = seq_len(nrow(tasks)),
                                  per_model_progress = TRUE,
                                  resume_energy_blocks = NULL,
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

  # Completed results bound into one data frame so far. Periodic checkpoints
  # only bind the rows added since the previous save.
  bound_df <- NULL
  bound_n <- 0L
  completed_results <- function() {
    if (result_count > bound_n) {
      bound_df <<- dplyr::bind_rows(bound_df,
                                    all_results[(bound_n + 1):result_count])
      bound_n <<- result_count
    }
    if (is.null(bound_df)) data.frame() else bound_df
  }

  # Energy is measured per block of consecutive calls (one codecarbon task
  # per block). A block ends at each checkpoint save, when the next call
  # belongs to another model (if each model's calls run as one block), and
  # when the run ends or stops. Its energy is then split among its calls by
  # duration (energy_kwh_share), and the measured block is recorded in
  # energy_blocks. Blocks always end before rows are saved or bound, so
  # saved rows carry their final share.
  energy_blocks <- resume_energy_blocks
  block_task <- NULL
  block_first <- NA_integer_
  block_start_time <- NULL
  block_id <- if (is.null(energy_blocks)) 0L else max(c(0L, energy_blocks$block))

  close_block <- function() {
    if (is.null(block_task)) return(invisible(NULL))
    kwh <- ._stop_energy_block(tracker, block_task)
    block_task <<- NULL
    if (result_count < block_first) return(invisible(NULL))
    idx <- block_first:result_count
    durations <- vapply(all_results[idx],
                        function(r) suppressWarnings(as.numeric(r$duration_ms)),
                        numeric(1))
    shares <- ._split_block_energy(kwh, durations)
    for (k in seq_along(idx)) {
      all_results[[idx[k]]]$energy_kwh_share <<- shares[k]
    }
    models <- unique(vapply(all_results[idx], function(r) as.character(r$model),
                            character(1)))
    energy_blocks <<- rbind(energy_blocks, data.frame(
      block      = block_id,
      model      = if (length(models) == 1) models else "mixed",
      first_call = block_first,
      last_call  = result_count,
      n_calls    = length(idx),
      seconds    = as.numeric(difftime(Sys.time(), block_start_time, units = "secs")),
      energy_kwh = kwh,
      stringsAsFactors = FALSE
    ))
    invisible(NULL)
  }

  # Progress is shown per model when each model's calls run as one block,
  # otherwise as a single bar over all calls.
  progress_group <- if (per_model_progress) tasks$model else rep("all calls", total_calls)
  group_names <- unique(progress_group)
  group_sizes <- table(progress_group)[group_names]
  current_group <- NULL
  group_done <- 0
  group_done_at_start <- 0
  group_start_time <- Sys.time()
  # pb is the size of the progress group while a bar is shown, else NULL
  pb <- NULL

  close_progress <- function() {
    if (!is.null(pb)) {
      cat("\n")
      pb <<- NULL
    }
  }

  # On an error or a user interrupt (Ctrl-C / Esc), save every completed
  # call before the condition propagates. The checkpoint position is derived
  # from the number of stored results (not the loop index), so a call whose
  # result was already stored is not run a second time on resume.
  save_on_abort <- function(cond) {
    close_progress()
    tryCatch(close_block(), error = function(e) NULL)
    if (is.null(checkpoint_dir)) return(invisible(NULL))
    saved <- tryCatch({
      ._save_checkpoint(completed_results(), all_seeds, result_count + 1,
                        call_args_hash, checkpoint_dir, call_args,
                        energy_blocks = energy_blocks)
      TRUE
    }, error = function(e) {
      warning("Could not save checkpoint: ", conditionMessage(e), call. = FALSE)
      FALSE
    })
    if (saved) {
      message("\n", result_count, " of ", total_calls,
              " calls saved to checkpoint '", checkpoint_dir, "'. ",
              "Resume with continue_simulation(\"", checkpoint_dir, "\").")
    }
  }

  withCallingHandlers(
    {
      for (t in seq_len(total_calls)) {
        if (t < seed_idx) next

        # Start a new progress bar when the progress group changes
        if (verbose && !identical(progress_group[t], current_group)) {
          close_progress()
          current_group <- progress_group[t]
          g_idx <- match(current_group, group_names)
          # Calls of this group already completed (when resuming)
          group_done <- sum(progress_group[seq_len(t - 1)] == current_group)
          group_done_at_start <- group_done
          group_start_time <- Sys.time()
          if (per_model_progress) {
            cat(sprintf("\nModel %d/%d: %s\n", g_idx, length(group_names),
                        current_group))
          }
          pb <- group_sizes[[g_idx]]
          ._draw_progress(group_done, pb)
        }

        if (!is.null(tracker) && is.null(block_task)) {
          block_id <- block_id + 1L
          block_task <- ._start_energy_block(tracker, block_id)
          block_first <- result_count + 1L
          block_start_time <- Sys.time()
        }

        task <- tasks[t, ]
        item <- items[task$item_id]

        filled_prompt <- ._fill_placeholders(prompt, task, item)

        row_df <- ._run_single_call(
          condition = task,
          item_id   = task$item_id,
          filled_prompt = filled_prompt,
          response_schema = response_schema,
          seed = all_seeds[seed_order[t]],
          provider = provider,
          host_url = host_url,
          max_retries = max_retries,
          backoff_base = backoff_base,
          backoff_max = backoff_max,
          ellmer_params = ellmer_params,
          show_errors = show_errors,
          retry_setup = t > seed_idx,
          ...
        )

        result_count <- result_count + 1
        all_results[[result_count]] <- row_df

        # Inter-call delay (0 by default, i.e. no-op)
        ._apply_delay(delay)

        if (verbose) {
          group_done <- group_done + 1
          # Remaining time, estimated from the calls run in this session
          run_now <- group_done - group_done_at_start
          remaining <- if (run_now > 1) {
            elapsed <- as.numeric(difftime(Sys.time(), group_start_time, units = "secs"))
            elapsed / run_now * (pb - group_done)
          } else {
            NA_real_
          }
          ._draw_progress(group_done, pb, remaining)
        }

        # Periodic checkpoint save; the energy block ends before it
        checkpoint_counter <- checkpoint_counter + 1
        save_now <- checkpoint_counter >= checkpoint_interval
        model_changes <- per_model_progress && t < total_calls &&
          tasks$model[t + 1] != tasks$model[t]
        if (save_now || model_changes || t == total_calls) close_block()
        if (save_now) {
          ._save_checkpoint(completed_results(), all_seeds,
                           result_count + 1, call_args_hash, checkpoint_dir, call_args,
                           energy_blocks = energy_blocks)
          checkpoint_counter <- 0
        }
      }

      close_progress()
    },
    error = save_on_abort,
    interrupt = save_on_abort
  )

  close_block()
  result_df <- completed_results()

  # The final checkpoint always holds the complete result. It is removed by
  # llm_simulation() once the sim_result has been built successfully (when
  # cleanup_on_success = TRUE).
  if (!is.null(checkpoint_dir)) {
    ._save_checkpoint(result_df, all_seeds,
                      total_calls + 1, call_args_hash, checkpoint_dir, call_args,
                      energy_blocks = energy_blocks)
  }

  attr(result_df, "energy_blocks") <- energy_blocks
  result_df
}

# ------------------------------------------------------------------
# Single LLM call -- returns a one-row data frame
# ------------------------------------------------------------------

._run_single_call <- function(condition, item_id, filled_prompt,
                              response_schema, seed, provider, host_url,
                              max_retries, backoff_base, backoff_max,
                              ellmer_params,
                              show_errors,
                              retry_setup = FALSE,
                              ...) {

  call_start <- Sys.time()

  resolved_params <- ._model_params(ellmer_params, condition$model)

  create_chat <- function() {
    ._create_chat_handle(
      provider = provider,
      model    = condition$model,
      host_url = host_url,
      system_prompt = condition$system_prompt,
      seed = seed,
      ellmer_params = resolved_params,
      ...
    )
  }
  # Creating a chat can contact the server (e.g. Ollama checks that the
  # model is installed). Once calls have succeeded in this session, a
  # failure here is most likely temporary (server restarting), so it is
  # retried; before that it points to a configuration error and stops the
  # run right away.
  chat_handle <- if (retry_setup) {
    ._retry_on_error(create_chat, max_retries, backoff_base, backoff_max)
  } else {
    create_chat()
  }

  llm_result <- ._dispatch_with_retry(chat_handle, filled_prompt, response_schema,
                                      max_retries, backoff_base, backoff_max)

  # Values that do not match their declared schema type are stored as NA
  # and reported in failure_reason.
  schema_fields <- ._extract_schema_fields(llm_result$parsed, response_schema)
  problems <- attr(schema_fields, "problems")
  attr(schema_fields, "problems") <- NULL
  failure_reason <- llm_result$metadata$failure_reason
  if (length(problems) > 0) {
    failure_reason <- paste(c(if (!is.na(failure_reason)) failure_reason, problems),
                            collapse = "; ")
  }
  # The model's raw answer is kept only for failed or invalid calls, where it
  # shows what the model actually returned (capped to keep results small).
  raw_response <- llm_result$metadata$raw_response
  raw_response <- if (is.na(failure_reason) || is.null(raw_response)) {
    NA_character_
  } else {
    substr(as.character(raw_response), 1, 10000)
  }

  if (show_errors && !is.na(failure_reason)) {
    message(sprintf("[ERROR] model=%s, item_id=%d, iteration=%d: %s",
                    condition$model,
                    condition$item_id,
                    condition$iteration,
                    failure_reason))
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
    failure_reason       = as.character(failure_reason),
    raw_response         = raw_response,
    number_of_retries    = llm_result$metadata$number_of_retries,
    seed                 = if (isFALSE(attr(chat_handle, "seed_applied"))) NA_real_ else seed,
    # Filled in by the simulation loop when the call's energy block ends
    energy_kwh_share     = NA_real_,
    stringsAsFactors = FALSE
  )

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

    # Factors with short levels keep their values (and type, e.g. numeric);
    # their mapping simply lists each level as its own ID.
    needs_slim <- any(nchar(levels, type = "chars") > max_text_length)
    if (needs_slim) {
      result_df[[fac_name]] <- ids[match(result_df[[fac_name]], levels)]
    } else {
      ids <- levels
    }

    mappings[[fac_name]] <- data.frame(id = ids, level = levels,
                                       stringsAsFactors = FALSE)
  }

  list(result_df = result_df, factor_mappings = mappings)
}

#' Extract schema fields from an LLM response
#'
#' Builds a one-row data frame with one column per field of the response
#' schema, so that every LLM call contributes exactly one result row and
#' every column keeps the same type across rows:
#' - scalar fields are converted to the type declared in the schema
#'   (`type_integer()` -> integer, `type_number()` -> double,
#'   `type_boolean()` -> logical, `type_string()` / `type_enum()` -> character);
#' - missing fields (failed call, or an optional field the model left out)
#'   become `NA` of the declared type;
#' - array and object fields are stored as a JSON string, e.g. `["a","b"]`.
#'
#' A value that cannot be converted to its declared type (e.g. `"seven"` for
#' an integer field) is stored as `NA`, and a description of the problem is
#' attached as the `"problems"` attribute so the caller can record it in
#' `failure_reason`.
#'
#' @param parsed A list of parsed response fields, or `NULL` on failure.
#' @param response_schema An ellmer `type_object` defining the expected
#'   response structure.
#'
#' @return A one-row data frame with columns matching the schema fields.
#'
#' @keywords internal
._extract_schema_fields <- function(parsed, response_schema = NULL) {
  if (is.data.frame(parsed)) {
    if (nrow(parsed) > 1) {
      warning("LLM output consists of more than one row in a data frame - only the first row is used")
    }
    parsed <- if (nrow(parsed) == 0) NULL else as.list(parsed[1, , drop = FALSE])
  }

  # Without a schema there is nothing to align to; keep whatever came back.
  if (is.null(response_schema)) {
    if (is.null(parsed)) return(data.frame())
    if (!is.list(parsed)) {
      return(data.frame(response = as.character(parsed), stringsAsFactors = FALSE))
    }
    fields <- lapply(parsed, function(v) ._field_to_scalar(v, NULL)$value)
    return(as.data.frame(fields, stringsAsFactors = FALSE))
  }

  props <- response_schema@properties
  values <- vector("list", length(props))
  names(values) <- names(props)
  problems <- character(0)

  for (field in names(props)) {
    raw <- if (is.list(parsed)) parsed[[field]] else NULL
    converted <- ._field_to_scalar(raw, props[[field]])
    values[[field]] <- converted$value
    if (!is.null(converted$problem)) {
      problems <- c(problems, sprintf("Field '%s': %s", field, converted$problem))
    }
  }

  out <- as.data.frame(values, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(props)
  if (length(problems) > 0) attr(out, "problems") <- problems
  out
}

#' Convert one parsed response field to a length-one value
#'
#' @param value The parsed value for the field (may be `NULL`).
#' @param type The ellmer type declared for the field, or `NULL` if unknown.
#'
#' @return A list with `value` (length-one atomic vector) and `problem`
#'   (`NULL`, or a character description of a failed conversion).
#'
#' @keywords internal
._field_to_scalar <- function(value, type) {
  target <- ._schema_r_type(type)

  # Arrays and nested objects: keep the full content as JSON text.
  if (target == "json" ||
      (is.null(type) && (is.list(value) || length(value) > 1))) {
    if (is.null(value)) return(list(value = NA_character_, problem = NULL))
    json <- as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null",
                                          na = "null", digits = NA))
    return(list(value = json, problem = NULL))
  }

  na_value <- switch(target,
                     integer = NA_integer_, double = NA_real_,
                     logical = NA, NA_character_)
  if (is.null(value) || length(value) == 0) {
    return(list(value = na_value, problem = NULL))
  }
  # A one-element list (e.g. list(5)) holds a single value
  if (is.list(value) && length(value) == 1 && is.atomic(value[[1]])) {
    value <- value[[1]]
  }
  if (is.list(value) || length(value) > 1) {
    return(list(value = na_value,
                problem = sprintf("expected a single value, got %d values", length(value))))
  }
  if (is.na(value)) {
    return(list(value = na_value, problem = NULL))
  }

  invalid <- function(what) {
    list(value = na_value,
         problem = sprintf("could not convert '%s' to %s", as.character(value), what))
  }
  # TRUE/FALSE are not numbers, and only 0/1 count as booleans
  if (target %in% c("integer", "double") && is.logical(value)) return(invalid(target))
  if (target == "logical" && is.numeric(value) && !value %in% c(0, 1)) {
    return(invalid(target))
  }

  converted <- suppressWarnings(switch(target,
    integer   = {
      num <- as.numeric(value)
      if (!is.na(num) && num == round(num) && abs(num) <= .Machine$integer.max) {
        as.integer(num)
      } else {
        NA_integer_
      }
    },
    double    = as.numeric(value),
    logical   = as.logical(value),
    character = as.character(value),
    value
  ))
  if (is.na(converted)) return(invalid(target))

  if (inherits(type, "ellmer::TypeEnum") && !converted %in% type@values) {
    return(list(value = na_value,
                problem = sprintf("'%s' is not one of the allowed values (%s)",
                                  converted, paste(type@values, collapse = ", "))))
  }
  list(value = converted, problem = NULL)
}

#' Map an ellmer type to the R type used for its result column
#'
#' @param type An ellmer type (S7 object) or `NULL`.
#'
#' @return One of `"integer"`, `"double"`, `"logical"`, `"character"`,
#'   `"json"` (arrays and objects), or `"unknown"`.
#'
#' @keywords internal
._schema_r_type <- function(type) {
  if (is.null(type)) return("unknown")
  if (inherits(type, "ellmer::TypeBasic")) {
    return(switch(type@type,
                  integer = "integer", number = "double",
                  boolean = "logical", string = "character",
                  "unknown"))
  }
  if (inherits(type, "ellmer::TypeEnum")) return("character")
  if (inherits(type, "ellmer::TypeArray") ||
      inherits(type, "ellmer::TypeObject")) return("json")
  "unknown"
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
    "dimension", "levels", "boot_mean", "criterion", "n_items")
)
