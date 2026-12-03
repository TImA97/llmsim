#' Metadata columns present in every simulation result row
#'
#' Each LLM call appends these columns automatically. Schema-derived columns
#' (e.g. `rating`, `confidence`) are added on top and are identified as the
#' set difference: `setdiff(names(df), ._result_meta_cols)`.
#' @noRd
._result_meta_cols <- c("iteration", "item_id", "system_prompt", "temperature",
                        "model", "condition_id", "number_of_retries",
                        "iteration_start_time", "duration_ms",
                        "tokens_in", "tokens_out", "cost_usd", "energy_kwh_share",
                        "failure_reason", "failure_response", "seed")

#' Is this the argument list of one run?
#'
#' A single run stores its arguments as one list in `metadata$call_args`; a
#' combined result stores an unnamed list of such lists (the IDs of the
#' runs are stored separately, in `metadata$simulation_ids`). The argument list of
#' a run is recognized by any of the entries every run stores (`prompt`,
#' `items`, `models`, `factors`, `response_schema`); `items` stays as an
#' (empty) entry when the item texts are removed. Since the list of runs is
#' unnamed, a run ID such as `"prompt"` cannot be mistaken for one of these
#' entries.
#'
#' @param x A `call_args` value, or an element of one.
#'
#' @return `TRUE` or `FALSE`.
#'
#' @noRd
._is_run_call_args <- function(x) {
  is.list(x) && any(c("prompt", "items", "models", "factors", "response_schema") %in% names(x))
}

#' Argument lists of a result, one per run
#'
#' Turns `metadata$call_args` into a list with one argument list per run,
#' for single and combined results alike.
#'
#' @param call_args `metadata$call_args` of a result.
#'
#' @return List of argument lists; empty if nothing is stored.
#'
#' @noRd
._call_args_by_run <- function(call_args) {
  if (is.null(call_args)) return(list())
  if (._is_run_call_args(call_args)) list(call_args) else call_args
}

#' Design factor names of all runs of a result
#'
#' The names of the design factors from the stored `call_args` of every
#' run, for single and combined results alike.
#'
#' @param meta The `metadata` element of a `sim_result`.
#'
#' @return Character vector of factor names; `character()` if none.
#'
#' @noRd
._factor_names <- function(meta) {
  runs <- Filter(is.list, ._call_args_by_run(meta[["call_args"]]))
  factor_names <- unique(unlist(lapply(runs, function(run) names(run[["factors"]])),
                                use.names = FALSE))
  if (is.null(factor_names)) character() else factor_names
}

#' Standard error helper
#' @noRd
._se <- function(x, na.rm = TRUE) {
  stats::sd(x, na.rm = na.rm) / sqrt(sum(!is.na(x)))
}

#' Construct a sim_result object
#'
#' @param data A data.frame with simulation results
#' @param call_args List of call arguments
#' @param call_args_hash hash of call arguments
#' @param condition_grid The condition grid data frame
#' @param seeds The seed array
#' @param factor_mappings Named list of factor text-to-ID mappings (each element
#'   is a data frame with columns `id` and `level`)
#' @param start_time POSIXct start time
#' @param end_time POSIXct end time
#' @param endpoints Data frame with the provider, ellmer chat name and base
#'   URL of each model (see `._model_endpoints()`), or `NULL`.
#' @param run_order Integer vector of grid positions in the order the calls
#'   were run (see `._call_order()`), or `NULL`.
#' @param energy_blocks Data frame of measured energy blocks (see
#'   [llm_simulation()], `track_energy`), or `NULL` if energy was not tracked.
#'
#' @return A sim_result S3 object
#'
#' @noRd
._build_simulation_result <- function(data, call_args, call_args_hash, full_call,
                               condition_grid, seeds, factor_mappings,
                               start_time, end_time, endpoints = NULL,
                               run_order = NULL, energy_blocks = NULL) {
  result <- structure(
    list(
      data = data,
      metadata = list(
        call              = full_call,
        call_args         = call_args,
        call_args_hash    = call_args_hash,
        condition_grid    = condition_grid,
        seeds             = seeds,
        start_time        = start_time,
        end_time          = end_time,
        total_seconds     = as.numeric(difftime(end_time, start_time, units = "secs")),
        endpoints         = endpoints,
        run_order         = run_order,
        energy_blocks     = energy_blocks,
        package_version   = as.character(utils::packageVersion("llmsim")),
        ellmer_version    = as.character(utils::packageVersion("ellmer")),
        r_version         = R.version.string,
        session_info      = as.list(utils::sessionInfo()),
        factor_mappings   = factor_mappings
      )
    ),
    class = "sim_result"
  )
  # Record a value_range applied during the run right in the metadata
  # (apply_value_range() later stores its ranges in the same place). Left
  # out when no range was checked, so old metadata shapes stay unchanged.
  if (!is.null(call_args[["value_range"]])) {
    result$metadata$value_range <- call_args[["value_range"]]
  }
  result
}


#' Redact the stored item-text vector from a sim_result
#'
#' Replaces the verbatim item-text vector in `metadata$call_args$items` with
#' `NULL` (the `items` key is retained so call-object detection in
#' [combine_simulations()] and [aggregate_simulation()] keeps working) and
#' records the original item count in `metadata$n_items`. The stored call
#' (`metadata$call`) is also sanitized: an inline `create_design(...)` capture
#' or a `do.call()` resume can embed the item text in the unevaluated call, so
#' its `design` argument is replaced with a bare symbol. In the `data`
#' frame, `failure_response` is cleared because a model's answer can repeat the
#' stimulus; all other columns only carry the integer `item_id` index, never
#' the text. Idempotent: calling it again preserves the already-recorded
#' count.
#'
#' @param sim_result A `sim_result` object.
#'
#' @return The modified `sim_result` (the input is not modified in place).
#'
#' @noRd
._strip_result <- function(sim_result) {
  checkmate::assertClass(sim_result, "sim_result")
  meta <- sim_result$metadata
  ca   <- meta$call_args
  if (is.null(ca)) {
    return(invisible(sim_result))
  }

  # One argument list per run, for single and combined results alike
  single    <- ._is_run_call_args(ca)
  call_objs <- ._call_args_by_run(ca)
  if (length(call_objs) == 0) {
    return(invisible(sim_result))
  }

  # Counts already recorded by a previous strip (idempotency), as a list.
  old      <- meta$n_items
  old_list <- if (is.null(old)) NULL else as.list(old)

  n_vec <- vector("list", length(call_objs))
  for (i in seq_along(call_objs)) {
    obj <- call_objs[[i]]
    if (!is.null(obj$items)) {
      n_vec[[i]] <- length(obj$items)
      obj["items"] <- list(NULL)      # keep the key, null the value
      call_objs[[i]] <- obj
    } else if (!is.null(old_list) && length(old_list) >= i && !is.null(old_list[[i]])) {
      n_vec[[i]] <- old_list[[i]]     # preserve the prior count
    }
  }

  if (single) {
    sim_result$metadata$call_args <- call_objs[[1]]
    sim_result$metadata$n_items   <- n_vec[[1]]
  } else {
    sim_result$metadata$call_args <- call_objs
    sim_result$metadata$n_items   <- n_vec
  }

  # The unevaluated call can itself embed the item text: match.call() captures
  # a literally-typed inline create_design(...) and, for a do.call() resume
  # (continue_simulation()), the evaluated design object. metadata$call is
  # provenance only (never read programmatically), so replace the design
  # argument with a bare symbol.
  sanitize_call <- function(cl) {
    if (is.call(cl) && !is.null(cl$design)) {
      cl$design <- quote(design)
    }
    cl
  }
  if (is.call(meta$call)) {
    sim_result$metadata$call <- sanitize_call(meta$call)
  } else if (is.list(meta$call)) {
    sim_result$metadata$call <- lapply(meta$call, sanitize_call)
  }

  # A model's raw answer to a failed call can repeat the stimulus text.
  if ("failure_response" %in% names(sim_result$data)) {
    sim_result$data$failure_response <- NA_character_
  }
  # So can the answer quoted in a failure_reason about a value that could
  # not be used (e.g. "could not convert 'I rate this item high' to integer")
  if ("failure_reason" %in% names(sim_result$data)) {
    reason <- sim_result$data$failure_reason
    reason <- gsub("could not convert '.*?' to ", "could not convert (answer removed) to ",
                   reason, perl = TRUE)
    reason <- gsub("(Field '[^']*': )'.*?' is not one of the allowed values",
                   "\\1(answer removed) is not one of the allowed values", reason, perl = TRUE)
    sim_result$data$failure_reason <- reason
  }

  invisible(sim_result)
}


#' Remove the item texts from a result
#'
#' A result stores a copy of your items (the texts the models rated). This
#' function removes that copy, so the items cannot be read from the result,
#' from an `.rds` file you save it to, or from a [archive_simulation()] archive. This
#' is called "stripping" or "redacting" the items.
#'
#' Use this when the items are confidential or copyrighted and you want to
#' share or save the result without them. If you know this before a run,
#' you can instead set `strip_items = TRUE` in [llm_simulation()]. Use
#' `remove_items()` for a result you already have, e.g. after
#' [extend_simulation()] or [combine_simulations()].
#'
#' **What stays usable.** Each row keeps its `item_id`, a number that says
#' which item it belongs to (`1` = first item, `2` = second item, ...). So
#' you can still join outside data by number, e.g. with
#' `join_criterion(res, crit, key_col = "item_id", by = "item_id")`.
#'
#' **What needs the items again.** Functions that need the texts stop with
#' an error on a stripped result. Give them the items through their `items`
#' argument: [join_criterion()] (when joining on item text),
#' [extend_simulation()] and [replicate_simulation()].
#'
#' Calling `remove_items()` twice does no harm.
#'
#' @details
#' **What is removed.** The item vector in the stored settings
#' (`metadata$call_args$items` becomes `NULL`), any copy of the items inside
#' the stored function call (`metadata$call`), the `failure_response`
#' column, because a model's answer can repeat the item text, and the
#' answers quoted in `failure_reason` (e.g. a value that could not be
#' converted to a number). Text fields of your `response_schema` are the
#' model's answers and are kept; if the model may repeat the item there,
#' remove or edit those columns yourself. The number of
#' items is kept in `metadata$n_items`, so [print()][print.sim_result] and
#' [summary()][summary.sim_result] can still show it.
#'
#' **Fingerprint of the run.** `metadata$call_args_hash` is a fingerprint of
#' the run's settings, computed with the items included. It still describes
#' the original run. Recomputing it from a stripped result gives a different
#' value; this is expected and not an error.
#'
#' @param sim_result A result from [llm_simulation()] (a `sim_result`
#'   object), including combined or extended results.
#'
#' @return A copy of `sim_result` without the item texts. The object you
#'   pass in is not changed, so assign the return value
#'   (`res <- remove_items(res)`).
#'
#' @examples
#' res <- remove_items(example_sim)   # remove the item texts before saving
#' res$metadata$call_args$items       # NULL
#' res                                # still prints and analyzes
#'
#' @export
remove_items <- function(sim_result) {
  checkmate::assertClass(sim_result, "sim_result")
  ._strip_result(sim_result)
}


#' Columns of a result that hold the model's answers
#'
#' Every column except those added by the package, the design factors,
#' `simulation_id` and criterion columns added by [join_criterion()]. In a
#' result of [llm_simulation()] these are the fields of the response
#' schema. Used by `summary()`, [missingness_report()] and
#' [aggregate_simulation()].
#'
#' @param data,meta Data and metadata of the result.
#'
#' @return Character vector of column names (of any type).
#'
#' @noRd
._model_output_cols <- function(data, meta) {
  setdiff(names(data), c(._result_meta_cols, ._factor_names(meta),
                         "simulation_id", meta[["criterion_cols"]]))
}

#' Get a column of a result with `$`
#'
#' A result has two parts: `data`, the table with one row per model call,
#' and `metadata`, the stored settings and run information. The `$`
#' operator gives you both parts and, as a shortcut, any column of the data
#' table.
#'
#' - `res$data` returns the whole data table.
#' - `res$metadata` returns the metadata list.
#' - `res$rating` returns the column `rating` of the data table, the same as
#'   `res$data$rating`.
#'
#' A name that is not a column gives `NULL`, as for a normal data frame.
#'
#' @param x A result from [llm_simulation()] (a `sim_result` object).
#' @param name The name of a column, or `data` or `metadata`. Written
#'   without quotes after the `$`, e.g. `res$model`.
#'
#' @return The data table, the metadata list, or the requested column.
#'
#' @examples
#' # A column of the data, e.g. the ratings
#' head(example_sim$rating)
#'
#' # The two parts of the result
#' names(example_sim$metadata)
#' dim(example_sim$data)
#'
#' @export
`$.sim_result` <- function(x, name) {
  if (identical(name, "data")) return(x[["data"]])
  if (identical(name, "metadata")) return(x[["metadata"]])

  x[["data"]][[name]]
}
