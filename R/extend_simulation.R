#' Add a new run to an existing result
#'
#' Runs a new simulation that reuses the settings of an existing result,
#' with the changes you ask for, and returns both runs together as one
#' result. Use this to add more items, more models, more iterations or a
#' different temperature to a study without typing the whole setup again.
#'
#' Every argument you leave at `NULL` is taken from the existing result.
#' For example, `extend_simulation(res, models = "qwen3:8b")` runs the same
#' prompt, items, factors and iterations with a new model. Settings that
#' are not arguments here (retries, waiting times, call order, energy
#' tracking, shortening of long factor levels) are always taken from the
#' existing result.
#'
#' The new run is a separate run with its own new seeds (the random starting
#' values of the models; see `seeds` in [llm_simulation()]). It does not
#' repeat or continue the calls of the existing result.
#'
#' The two runs are joined with [combine_simulations()]. The column
#' `simulation_id` tells them apart: `"simulation_1"` for the existing
#' result and `"simulation_2"` for the new run.
#'
#' **Extending several times.** You can extend an extended result again.
#' The new run then starts from the settings of the most recent run, and
#' gets the next number, e.g. `"simulation_3"`.
#'
#' @details
#' **Checkpoints.** A checkpoint is a file in which partial results are
#' saved during a run. If you set `checkpoint_dir` and the new run is
#' interrupted, call `extend_simulation()` again with the same arguments and
#' the same `checkpoint_dir`: the new run continues where it stopped
#' instead of starting over.
#'
#' **API keys and other credentials.** Credentials (API keys, tokens,
#' passwords, authentication headers) are never stored in a result. Pass
#' them again through `...`, or set them as environment variables (e.g.
#' `OPENAI_API_KEY`), which `ellmer` reads by itself. Other options you
#' passed through `...` in the original run (e.g. `api_args`) are stored
#' and reused.
#'
#' **Item numbers.** `item_id` numbers the items within each run. If the new
#' run uses different `items`, `item_id = 1` can mean a different item in
#' each run, so compare items within a run or by their text.
#'
#' @param sim_result The existing result: a `sim_result` object from
#'   [llm_simulation()], [extend_simulation()] or [combine_simulations()].
#'   For a combined result, the settings of its last run are used.
#' @param prompt Optional new prompt template (a character string with
#'   `{{item}}` and your factor placeholders). `NULL` (default) keeps the
#'   existing prompt.
#' @param items Optional character vector of items (the texts to rate) for
#'   the new run, e.g. `c("new item 1", "new item 2")`. `NULL` (default)
#'   keeps the existing items. Required if the existing result's items were
#'   removed with [remove_items()] or `strip_items = TRUE`.
#' @param models Optional character vector of model names for the new run,
#'   e.g. `c("llama3.1:8b", "qwen3:8b")`. `NULL` (default) keeps the existing
#'   models.
#' @param system_prompt Optional character vector of system prompts for the
#'   new run. `NULL` (default) keeps the existing ones.
#' @param factors Optional named list of factors for the new run, as in
#'   [create_design()], e.g. `list(style = c("formal", "casual"))`. `NULL`
#'   (default) keeps the existing factors.
#' @param iterations Optional whole number >= 1: how often each condition is
#'   repeated in the new run. `NULL` (default) keeps the existing number.
#' @param response_schema Optional description of the answer format, made
#'   with `ellmer::type_object()` (see [llm_simulation()]). `NULL` (default)
#'   keeps the existing schema. A different schema gives different columns,
#'   which are filled with `NA` where a run has no such column.
#' @param value_range Optional valid ranges for numeric answers, as a named
#'   list (see `value_range` in [llm_simulation()]). `NULL` (default) keeps
#'   the existing rule: the range of the original run together with any
#'   range applied afterwards with [apply_value_range()]. Use `list()` to
#'   check no ranges in the new run.
#' @param ellmer_params Optional named list of model settings such as
#'   temperature, e.g. `list(temperature = 0.2)` (see [llm_simulation()]).
#'   `NULL` (default) keeps the existing settings; settings for single models
#'   are kept only for models that are still in the run.
#' @param provider,host_url Optional service and server address for the new
#'   run (see [llm_simulation()]). `NULL` (default) keeps the existing ones;
#'   server addresses given per model are kept only for models that are
#'   still in the run.
#' @param strip_items Optional `TRUE` or `FALSE`: whether the item texts are
#'   left out of the new run's result (see [remove_items()]). `NULL`
#'   (default) does the same as the existing result: if its items were
#'   removed, they are removed from the new run too.
#' @param checkpoint_dir Optional folder where the new run saves its
#'   progress (see Details), e.g. `"checkpoints/extension"`. `NULL`
#'   (default) saves nothing.
#' @param checkpoint_interval Whole number >= 1: how many model calls are
#'   made between two saves. Default `50`.
#' @param cleanup_on_success `TRUE` or `FALSE`. If `TRUE` (default), the
#'   checkpoint file is deleted after the new run has finished. Use `FALSE`
#'   to keep it.
#' @param verbose `TRUE` or `FALSE`. If `TRUE` (default), a progress bar and
#'   messages are shown during the new run.
#' @param ... Further arguments passed to `ellmer::chat()` for the new run,
#'   e.g. an API key (see Details). They replace stored options of the same
#'   name.
#'
#' @return A `sim_result` object with the rows of the existing result and of
#'   the new run, told apart by the `simulation_id` column. Existing
#'   `simulation_id` values are kept.
#'
#' @examples
#' \dontrun{
#' result <- llm_simulation(design, iterations = 2, provider = "ollama",
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'
#' # Same setup, a second run with 5 iterations
#' extended <- extend_simulation(result, iterations = 5)
#' summary(extended)
#' }
#'
#' @seealso [combine_simulations()] to join results that already exist,
#'   without running anything; [continue_simulation()] to finish a run that
#'   was interrupted.
#' @export
extend_simulation <- function(sim_result,
                              prompt = NULL,
                              items = NULL,
                              models = NULL,
                              system_prompt = NULL,
                              factors = NULL,
                              iterations = NULL,
                              response_schema = NULL,
                              value_range = NULL,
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
  n_runs <- if (is.list(raw_ca[[1]])) length(raw_ca) else 1L

  # The value range in force for that run: the one set during the run plus
  # any applied afterwards with apply_value_range(), so the new calls are
  # checked like the existing ones.
  recorded_range <- ._value_range_by_run(sim_result$metadata, n_runs)[[n_runs]]
  stored_range <- ._merge_value_ranges(call_args$value_range, recorded_range)

  # Redaction state of the base run, detected before any items override
  base_stripped <- is.null(call_args$items)

  # Update only parameters the user explicitly provided
  if (!is.null(prompt)) call_args$prompt <- prompt
  if (!is.null(items)) call_args$items <- items
  if (!is.null(models)) call_args$models <- models
  if (!is.null(system_prompt)) call_args$system_prompt <- system_prompt
  if (!is.null(factors)) call_args$factors <- factors
  if (!is.null(response_schema)) call_args$response_schema <- response_schema
  if (!is.null(value_range)) {
    # list() switches the check off for the new run
    call_args$value_range <- ._validate_value_range_structure(value_range)
  } else {
    call_args$value_range <- stored_range
    # A new schema may no longer have the fields of the stored range
    missing_fields <- if (inherits(response_schema, "ellmer::TypeObject")) {
      setdiff(names(stored_range), names(response_schema@properties))
    } else {
      character()
    }
    if (length(missing_fields) > 0) {
      stop("The value_range of the existing result checks field(s) that the ",
           "new response_schema does not have: ",
           paste(missing_fields, collapse = ", "), ". Pass value_range for the ",
           "new schema, or value_range = list() to check no ranges.",
           call. = FALSE)
    }
  }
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
    value_range     = call_args$value_range,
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
