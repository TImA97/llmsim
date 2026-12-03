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
#' saved during a run. If you set a checkpoint folder and the new run is
#' interrupted, call `extend_simulation()` again with the same arguments and
#' the same `checkpoint`: the new run continues where it stopped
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
#'   which are filled with `NA` where a run has no such column. A field that
#'   keeps its name must keep its kind of value (number, `TRUE`/`FALSE` or
#'   text), and so must a factor that keeps its name; otherwise the function
#'   stops before any call is made.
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
#'   still in the run. A new `provider` without `host_url` uses that
#'   provider's default address, not the stored address of the old one.
#' @param strip_items Optional `TRUE` or `FALSE`: whether the item texts are
#'   left out of the new run's result (see [remove_items()]). `NULL`
#'   (default) does the same as the existing result: if its items were
#'   removed, they are removed from the new run too.
#' @param checkpoint Settings for saving the progress of the new run,
#'   created with [checkpoint_options()], e.g.
#'   `checkpoint_options(dir = "checkpoints/extension")` (see Details).
#'   Default `checkpoint_options()`: nothing is saved. The retry settings
#'   are taken from the original run.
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
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = "llama3.1:8b",
#'   system_prompt = "You are a helpful rater."
#' )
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
                              checkpoint = checkpoint_options(),
                              verbose = TRUE,
                              ...) {
  checkmate::assertClass(sim_result, "sim_result")
  ._check_options(checkpoint, "checkpoint_options")
  ._stop_on_replaced_args(names(list(...)))
  checkmate::assertFlag(strip_items, null.ok = TRUE)

  # Call arguments of the most recent run; ._call_args_by_run() gives one
  # argument list per run for single and combined results alike.
  run_call_args <- ._call_args_by_run(sim_result$metadata$call_args)
  call_args <- run_call_args[[length(run_call_args)]]
  n_runs <- length(run_call_args)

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
  # The stored single address belongs to the old provider (often its
  # default, filled in by llm_simulation()); a new provider would otherwise
  # send its calls, with its API key, to that address
  if (!is.null(provider) && is.null(host_url) &&
      !identical(provider, call_args$provider) && is.null(names(call_args$host_url))) {
    call_args$host_url <- NULL
  }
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

  # Reconstruct sim_design from the (possibly updated) call arguments
  design <- ._design_from_call_args(call_args)
  # Columns that change their kind of value could not be combined with the
  # existing result after the run; stop before any call is made
  ._check_extend_column_types(sim_result[["data"]], call_args)

  host_url <- call_args$host_url
  if (is.null(match.call()$host_url) && !is.null(names(host_url))) {
    host_url <- host_url[names(host_url) %in% call_args$models]
    if (length(host_url) == 0) host_url <- NULL
  }

  # Run new simulation (preserve provider, host_url, retry settings)
  run_args <- ._rerun_args(call_args, design)
  # Bracket assignment, so a NULL value stays an explicit argument
  run_args["iterations"] <- list(new_iterations)
  run_args["host_url"] <- list(host_url)
  run_args["seeds"] <- list(NULL)
  run_args$strip_items <- strip_items
  run_args$checkpoint  <- checkpoint
  run_args$verbose     <- verbose
  new_result <- do.call(llm_simulation,
                        c(run_args, ._merge_chat_args(call_args$chat_args, list(...))))

  # The new run's ID: the next number after the runs already in the result
  # (see ._next_simulation_id()). combine_simulations() preserves existing
  # simulation_id columns, so the original IDs are not overwritten.
  base_has_ids <- "simulation_id" %in% names(sim_result[["data"]])
  new_result$data$simulation_id <- ._next_simulation_id(sim_result[["data"]])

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

#' Stop when the new run of extend_simulation() would change a column type
#'
#' The new run is combined with the existing result after all its calls
#' have run. A schema field or design factor that keeps its name but changes
#' its kind of value (number, logical, text) cannot be combined, so this
#' check runs before any call. Integer and double count as the same kind.
#'
#' @param data The data of the existing result.
#' @param call_args The call arguments of the new run.
#'
#' @return `invisible(NULL)`; an error naming the columns otherwise.
#'
#' @noRd
._check_extend_column_types <- function(data, call_args) {
  kind_of_column <- function(x) {
    if (is.numeric(x)) "number" else if (is.logical(x)) "TRUE/FALSE" else "text"
  }
  new_kind <- list()
  schema <- call_args$response_schema
  if (inherits(schema, "ellmer::TypeObject")) {
    for (field in names(schema@properties)) {
      new_kind[[field]] <- switch(._schema_r_type(schema@properties[[field]]),
                                  integer = , double = "number",
                                  logical = "TRUE/FALSE", "text")
    }
  }
  # Design factors with numbers stay numeric columns, all others become
  # factors (text), see ._as_design_factors()
  for (fac in names(call_args$factors)) {
    new_kind[[fac]] <- if (is.numeric(call_args$factors[[fac]])) "number" else "text"
  }
  shared <- intersect(names(new_kind), names(data))
  old_kind <- vapply(shared, function(col) kind_of_column(data[[col]]), character(1))
  changed <- shared[old_kind != unlist(new_kind[shared])]
  if (length(changed) > 0) {
    stop("The new run would change the kind of value in column(s) ",
         paste0(changed, " (", old_kind[changed], " before, ",
                unlist(new_kind[changed]), " now)", collapse = ", "),
         ", so it could not be combined with the existing result. ",
         "Give the field or factor a new name, or keep its kind of value.",
         call. = FALSE)
  }
  invisible(NULL)
}
