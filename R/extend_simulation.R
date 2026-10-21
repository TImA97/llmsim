#' Extend a simulation with modified parameters
#'
#' Take an existing [llm_simulation()] result and re-run the simulation
#' with modified parameters (e.g., more items, different sampling
#' parameters, extra iterations) while preserving all original settings (provider,
#' host URL, retry configuration). The new results are combined with
#' the original via [combine_simulations()] and returned as a single
#' `sim_result` object with a `simulation_id` column distinguishing
#' the two runs.
#'
#' @param sim_result A `sim_result` object from [llm_simulation()] or
#'   a previous [extend_simulation()] call. If `sim_result` is the output
#'   of a prior `extend_simulation()`, the parameters of the most recent
#'   (extended) run are used as the base for the next extension. This
#'   means you can chain multiple `extend_simulation()` calls, each
#'   building on the previous run's settings.
#' @param prompt Optional character string with an updated prompt
#'   template. If `NULL`, the prompt from the base run is preserved.
#' @param items Optional character vector of stimuli to rate.
#'   If `NULL`, the items from the base run are preserved.
#' @param models Optional character vector of model names.
#'   If `NULL`, the models from the base run are preserved.
#' @param system_prompt Optional character vector of system prompts.
#'   If `NULL`, the system prompt(s) from the base run are preserved.
#' @param factors Optional named list of experimental factors.
#'   If `NULL`, the factors from the base run are preserved.
#' @param iterations Optional integer >= 1. Number of iterations for the
#'   extended run. If `NULL`, the `iterations` from the base run is preserved.
#' @param response_schema Optional ellmer `type_object`. If `NULL`,
#'   the response schema from the base run is preserved.
#' @param verbose Logical. If `TRUE` (default), show a progress bar
#'   during the extended simulation. Set to `FALSE` for silent execution.
#' @param ellmer_params Optional list of additional arguments passed to
#'   the ellmer chat handle. If `NULL`, the settings from the base run
#'   are preserved (per-model entries only for models still in the run).
#' @param provider,host_url Optional provider and endpoint for the new run
#'   (see [llm_simulation()]). If `NULL`, the base run's settings are kept;
#'   a per-model `host_url` then only keeps the entries of models still in
#'   the run.
#' @param strip_items Optional logical. Whether the extended run's result
#'   should have its item-text vector redacted (see [llm_simulation()]).
#'   If `NULL` (default), the base run's state is inherited: extending a
#'   redacted result keeps the combined result redacted, so item-level
#'   analyses of the combined object keep working.
#' @param checkpoint_dir Optional directory path for saving intermediate
#'   results of the *extended* run, as in [llm_simulation()]. When set, an
#'   interrupted extension can be resumed without re-running completed calls.
#' @param checkpoint_interval Integer >= 1. Number of inner-loop iterations
#'   between checkpoint saves. Default `50`.
#' @param cleanup_on_success Logical. When `TRUE` (default), the checkpoint
#'   file is deleted after a successful run (see [llm_simulation()]). When
#'   `FALSE`, the checkpoint is retained for audit purposes.
#'
#' @param ... Additional arguments passed to `ellmer::chat()` for the new
#'   run, e.g. API keys. These override stored options of the same name.
#' @details
#' The extended run inherits the provider, `host_url` (unless given), retry,
#' and backoff settings from the base run. Set `checkpoint_dir` so that an interrupted
#' extension does not lose the new results: calling [extend_simulation()]
#' again with the same arguments and the same `checkpoint_dir` resumes the
#' extended run from where it stopped.
#'
#' Non-secret `...` options of the original call (e.g. `api_args`) are
#' stored with the result and reused. Credentials (API keys, tokens, auth
#' headers) are never stored: pass them again through `...`, or set them as
#' environment variables (e.g. `OPENAI_API_KEY`), which `ellmer` reads at
#' call time.
#'
#' @return A `sim_result` object combining the original and extended
#'   results. The `data` element includes a `simulation_id` column
#'   with values `"simulation_1"`, `"simulation_2"`, etc. When the input
#'   `sim_result` is itself the product of a prior `extend_simulation()`,
#'   the previous `simulation_id` values are preserved and the new run
#'   receives the next numerical ID.
#'
#' @examples
#' \dontrun{
#' result <- llm_simulation(design, iterations = 2, provider = "ollama",
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#' extended <- extend_simulation(result, iterations = 5)
#' summary(extended)
#' }
#'
#' @export
extend_simulation <- function(sim_result,
                              prompt = NULL,
                              items = NULL,
                              models = NULL,
                              system_prompt = NULL,
                              factors = NULL,
                              iterations = NULL,
                              response_schema = NULL,
                              ellmer_params = NULL,
                              provider = NULL,
                              host_url = NULL,
                              strip_items = NULL,
                              checkpoint_dir = NULL,
                              checkpoint_interval = 50,
                              cleanup_on_success = TRUE,
                              verbose = TRUE,
                              ...) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertLogical(strip_items, len = 1, null.ok = TRUE)

  # Call arguments of the most recent run. For a combined result,
  # metadata$call_args is a list of per-run lists; its last entry is the
  # most recent run.
  raw_ca <- sim_result$metadata$call_args
  if (is.list(raw_ca[[1]])) {
    call_args <- raw_ca[[length(raw_ca)]]
  } else {
    call_args <- raw_ca
  }

  # Redaction state of the base run, detected before any items override
  base_stripped <- is.null(call_args$items)

  # Update only parameters the user explicitly provided
  if (!is.null(prompt)) call_args$prompt <- prompt
  if (!is.null(items)) call_args$items <- items
  if (!is.null(models)) call_args$models <- models
  if (!is.null(system_prompt)) call_args$system_prompt <- system_prompt
  if (!is.null(factors)) call_args$factors <- factors
  if (!is.null(response_schema)) call_args$response_schema <- response_schema
  if (!is.null(ellmer_params)) call_args$ellmer_params <- ellmer_params
  if (!is.null(provider)) call_args$provider <- provider
  if (!is.null(host_url)) call_args$host_url <- host_url

  # Stored per-model settings only keep the entries of models still in the
  # run (settings given here are used as they are)
  if (is.null(ellmer_params) && length(call_args$ellmer_params) > 0) {
    params <- call_args$ellmer_params
    per_model <- vapply(params, is.list, logical(1))
    keep <- !per_model | names(params) %in% call_args$models
    call_args$ellmer_params <- if (any(keep)) params[keep] else NULL
  }

  # A redacted base without user-supplied items is a dead end
  if (is.null(call_args$items)) {
    stop("Cannot extend: the base result's items are redacted (strip_items / remove_items).",
         " Supply the original stimuli via the items argument.", call. = FALSE)
  }

  # Redaction: inherit the base run's state unless the user overrides
  strip_items <- if (is.null(strip_items)) base_stripped else strip_items

  # iterations may also be updated
  new_iterations <- if (!is.null(iterations)) iterations else call_args$iterations

  # Reconstruct sim_design
  design <- create_design(
    prompt        = call_args$prompt,
    items         = call_args$items,
    models        = call_args$models,
    system_prompt = call_args$system_prompt,
    factors       = call_args$factors
  )

  host_url <- call_args$host_url
  if (is.null(match.call()$host_url) && !is.null(names(host_url))) {
    host_url <- host_url[names(host_url) %in% call_args$models]
    if (length(host_url) == 0) host_url <- NULL
  }

  # Run new simulation (preserve provider, host_url, retry settings)
  run_args <- list(
    design          = design,
    iterations          = new_iterations,
    provider        = call_args$provider,
    host_url        = host_url,
    response_schema = call_args$response_schema,
    seeds           = NULL,
    max_text_length = call_args$max_text_length,
    max_retries     = call_args$max_retries,
    backoff_base    = call_args$backoff_base,
    backoff_max     = call_args$backoff_max,
    ellmer_params   = call_args$ellmer_params,
    delay           = call_args$delay,
    track_energy    = if (is.null(call_args$track_energy)) "auto" else call_args$track_energy,
    call_order      = if (is.null(call_args$call_order)) "grid" else call_args$call_order,
    strip_items     = strip_items,
    checkpoint_dir    = checkpoint_dir,
    checkpoint_interval = checkpoint_interval,
    cleanup_on_success  = cleanup_on_success,
    verbose         = verbose
  )
  new_result <- do.call(llm_simulation,
                        c(run_args, ._merge_chat_args(call_args$chat_args, list(...))))

  # Determine the simulation ID for the new run. If the input already
  # has simulation_id (from a prior extend_simulation), the new run
  # gets the next numerical ID. combine_simulations preserves existing
  # simulation_id columns, so the original IDs are not overwritten.
  base_has_ids <- "simulation_id" %in% names(sim_result[["data"]])
  if (base_has_ids) {
    existing_ids <- unique(sim_result[["data"]]$simulation_id)
    # Only IDs of the form "simulation_<digits>" take part in the numeric
    # sequence; custom names (e.g. from combine_simulations(names = ...))
    # are ignored. Filter before as.integer() so non-matching names do not
    # trigger a "NAs introduced by coercion" warning. If no numeric IDs
    # exist, fall back to a count-based ID.
    matches <- existing_ids[grepl("^simulation_\\d+$", existing_ids)]
    numeric_ids <- as.integer(sub("^simulation_(\\d+)$", "\\1", matches))
    if (length(numeric_ids) > 0) {
      next_id <- max(numeric_ids) + 1L
    } else {
      next_id <- length(existing_ids) + 1L
    }
    new_id <- paste0("simulation_", next_id)
  } else {
    new_id <- "simulation_2"
  }
  new_result$data$simulation_id <- new_id

  # The new run already carries its simulation_id; only the base result
  # (when fresh) still needs one. Under combine_simulations()'s names
  # semantics, `names` applies only to inputs lacking a simulation_id.
  base_names <- if (base_has_ids) NULL else "simulation_1"

  combine_simulations(
    sim_result,
    new_result,
    force_join = TRUE,
    names = base_names
  )
}
