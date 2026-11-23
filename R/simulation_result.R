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
#' the stored function call (`metadata$call`), and the `failure_response`
#' column, because a model's answer can repeat the item text. The number of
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


#' Display an item count for a call_args entry, tolerating stripped items
#'
#' Used by [print.sim_result()] and [summary.sim_result()] so a redacted
#' result shows the true count (from `metadata$n_items`) or `"(stripped)"`
#' rather than the misleading `0` that `length(NULL)` would produce.
#'
#' @param meta The `metadata` list of a `sim_result`.
#' @param i `NULL` for a single-run result, or the 1-based run index for a
#'   combined result.
#'
#' @return A character string: the count if known, else `"(stripped)"`.
#'
#' @noRd
._fmt_n_items <- function(meta, i = NULL) {
  if (!is.null(i)) {
    if (!is.null(meta$n_items) && length(meta$n_items) >= i &&
        !is.null(meta$n_items[[i]])) {
      return(as.character(meta$n_items[[i]]))
    }
    ca <- if (is.list(meta$call_args) && length(meta$call_args) >= i) {
      meta$call_args[[i]]
    } else NULL
    if (!is.null(ca) && !is.null(ca$items)) {
      return(as.character(length(ca$items)))
    }
    return("(stripped)")
  }
  # Single-run result
  if (!is.null(meta$n_items)) {
    return(as.character(meta$n_items))
  }
  if (!is.null(meta$call_args) && !is.null(meta$call_args$items)) {
    return(as.character(length(meta$call_args$items)))
  }
  "(stripped)"
}


#' Names of the response columns of a sim_result
#'
#' Response columns are the fields of the response schema(s) stored in the
#' metadata (one schema per run for combined results).
#'
#' @param x A sim_result object.
#'
#' @return Character vector of column names present in `x$data`.
#'
#' @noRd
._response_cols <- function(x) {
  runs <- ._call_args_by_run(x[["metadata"]][["call_args"]])
  fields <- unlist(lapply(runs, function(run) {
    if (!is.list(run)) return(NULL)
    schema <- run[["response_schema"]]
    if (inherits(schema, "ellmer::TypeObject")) names(schema@properties)
  }))
  intersect(unique(fields), names(x[["data"]]))
}


#' Energy values of a result's rows
#'
#' The energy attributed to each call is stored in `energy_kwh_share` (a
#' duration-weighted share of a measured block, see [llm_simulation()]).
#'
#' @param data The `data` element of a sim_result.
#'
#' @return Numeric vector with one value per row (`NA` where no energy is
#'   available).
#'
#' @noRd
._energy_values <- function(data) {
  if (!"energy_kwh_share" %in% names(data)) return(rep(NA_real_, nrow(data)))
  suppressWarnings(as.numeric(data[["energy_kwh_share"]]))
}


#' Print a short overview of a result
#'
#' Shows the main facts about a simulation result in the console. R calls
#' this automatically when you type the name of a result, e.g. `res`.
#'
#' The overview lists the number of conditions (distinct rows of the design,
#' i.e. combinations of model, system prompt, item and factor levels), the
#' number of rows and columns of the data, the models, items, factors and
#' iterations, and how long the run took.
#'
#' **Failed calls** are calls that produced no valid answer, e.g. because
#' the server was unreachable or the answer did not match the response
#' schema. Their reason is in the `failure_reason` column, the model's
#' complete answer (if one arrived) in `failure_response`.
#'
#' **Values outside value_range** is shown only when numeric answers were
#' rejected because they lay outside a `value_range` (set in
#' [llm_simulation()] or applied later with [apply_value_range()]). Those
#' values are `NA` and already counted in the two lines above.
#'
#' **Missing responses** is the share of empty (`NA`) values in the response
#' columns, i.e. the columns defined by your `response_schema`.
#'
#' **Energy** is shown only when energy was measured during the run (see
#' `track_energy` in [llm_simulation()]).
#'
#' For a combined result (from [combine_simulations()] or
#' [extend_simulation()]) one line per original run is shown.
#'
#' @param x A result from [llm_simulation()] (a `sim_result` object).
#' @param ... Not used.
#'
#' @return `x`, unchanged and invisibly (nothing extra is printed).
#'
#' @seealso [summary.sim_result()] for statistics of the responses.
#'
#' @examples
#' example_sim
#' print(example_sim)
#'
#' @export
print.sim_result <- function(x, ...) {
  data <- x[["data"]]
  meta <- x[["metadata"]]

  n_rows <- nrow(data)
  n_cols <- ncol(data)

  models <- sort(unique(data$model))

  # Missing values are counted in the response columns only (one column per
  # field of the response schema), not in factor or criterion columns.
  response_cols <- ._response_cols(x)
  na_rate <- if (length(response_cols) > 0 && n_rows > 0) {
    mean(is.na(data[, response_cols, drop = FALSE]))
  } else {
    0
  }
  n_failed <- sum(!is.na(data$failure_reason))
  # Calls whose answer was rejected by a value_range (during the run or
  # later by apply_value_range()); detected via the failure_reason wording.
  n_out_of_range <- sum(._out_of_range_rows(data))

  is_combined <- "simulation_id" %in% names(data)

  # Number of conditions: count unique condition_ids. For combined results
  # the same condition can legitimately appear in several simulated runs,
  # so count per simulation and sum.
  if (is_combined) {
    n_conditions <- sum(vapply(split(data, data$simulation_id),
                               function(sub) length(unique(sub$condition_id)),
                               numeric(1)))
  } else {
    n_conditions <- length(unique(data$condition_id))
  }

  energy <- ._energy_values(data)
  has_energy <- any(is.finite(energy))
  failed <- sprintf("%d of %d (%.1f%%)%s", n_failed, n_rows,
                    if (n_rows > 0) 100 * n_failed / n_rows else 0,
                    if (n_failed > 0) "; see failure_reason, failure_response" else "")
  out_of_range <- if (n_out_of_range > 0) {
    sprintf("%d of %d calls (%.1f%%)", n_out_of_range, n_rows,
            if (n_rows > 0) 100 * n_out_of_range / n_rows else 0)
  }
  missing <- sprintf("%.1f%%", na_rate * 100)
  energy_total <- if (has_energy) sprintf("%.4f kWh", sum(energy, na.rm = TRUE))

  cat("sim_result object\n")
  ._print_fields(list(
    "Number of conditions" = n_conditions,
    "Rows" = n_rows,
    "Columns" = n_cols,
    "Models" = paste(models, collapse = ", ")
  ))

  if (is_combined) {
    n_sims <- length(meta$call_args)
    # Map each stored call_args entry to its simulation_id explicitly
    # (metadata$simulation_ids is one-to-one with call_args, set by
    # combine_simulations()). If the mapping is missing or incomplete, fall
    # back to first-appearance order, which is the order of the flattened
    # call_args list.
    sim_ids <- meta$simulation_ids
    if (is.null(sim_ids) || length(sim_ids) != n_sims) {
      sim_ids <- as.list(unique(data$simulation_id))
    }
    ._print_fields(list("Simulations" = n_sims))
    for (i in seq_len(min(n_sims, length(sim_ids)))) {
      ca <- meta$call_args[[i]]
      sim_mask <- data$simulation_id == sim_ids[[i]]
      line <- sprintf("    sim %d: %s items, %d iterations, %d rows",
                      i, ._fmt_n_items(meta, i), ca$iterations, sum(sim_mask))
      if (has_energy && any(is.finite(energy[sim_mask]))) {
        line <- paste0(line, sprintf(", %.4f kWh", sum(energy[sim_mask], na.rm = TRUE)))
      }
      cat(line, "\n", sep = "")
    }
    ._print_factor_block(data, meta)
    ._print_fields(list(
      "Failed calls" = failed,
      "Values outside value_range" = out_of_range,
      "Missing responses" = missing,
      "Durations" = paste(paste(sprintf("%.1f", unlist(meta$total_seconds)), collapse = ", "),
                          "seconds"),
      "Energy" = energy_total
    ))
  } else {
    ._print_fields(list("Items" = ._fmt_n_items(meta)))
    ._print_factor_block(data, meta)
    ._print_fields(list(
      "Iterations" = meta$call_args$iterations,
      "Failed calls" = failed,
      "Values outside value_range" = out_of_range,
      "Missing responses" = missing,
      "Duration" = sprintf("%.1f seconds", meta$total_seconds),
      "Energy" = energy_total
    ))
  }

  invisible(x)
}


#' Compute summary statistics for numeric columns
#'
#' For each content column, calculates mean, median, SD, SE, and 95% CI
#' across all rows.
#'
#' @param df A data frame
#' @param content_cols Character vector of numeric column names
#'
#' @return A data frame with columns: column, mean, median, sd, se, ci_lower, ci_upper
#'
#' @noRd
._compute_summary_stats <- function(df, content_cols) {
  if (length(content_cols) == 0) return(data.frame())

  stats_list <- lapply(content_cols, function(col) {
    x <- df[[col]]
    if (!is.numeric(x)) {
      c(mean = NA_real_, median = NA_real_, sd = NA_real_,
        se = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_)
    } else {
      m <- mean(x, na.rm = TRUE)
      s <- ._se(x)
      z <- stats::qnorm(0.975)
      c(mean = m, median = stats::median(x, na.rm = TRUE),
        sd = stats::sd(x, na.rm = TRUE), se = s,
        ci_lower = m - z * s, ci_upper = m + z * s)
    }
  })

  data.frame(
    column = content_cols,
    do.call(rbind, stats_list),
    stringsAsFactors = FALSE
  )
}

#' Compute summary statistics grouped by a factor level
#'
#' For each level of a factor column, and for each content column,
#' calculates mean, median, SD, SE, and 95% CI.
#'
#' @param df A data frame
#' @param factor_col Name of the factor column to group by
#' @param content_cols Character vector of numeric column names
#'
#' @return A data frame with columns: level, column, mean, median, sd, se, ci_lower, ci_upper
#'
#' @noRd
._compute_factor_stats <- function(df, factor_col, content_cols) {
  if (length(content_cols) == 0) return(data.frame())

  # Missing values (e.g. an unset temperature) form their own level
  lvls <- sort(unique(df[[factor_col]]), na.last = TRUE)
  stat_list <- lapply(lvls, function(lv) {
    rows <- if (is.na(lv)) is.na(df[[factor_col]]) else
      !is.na(df[[factor_col]]) & df[[factor_col]] == lv
    ._compute_summary_stats(df[rows, , drop = FALSE], content_cols)
  })
  stats_df <- do.call(rbind, stat_list)
  labels <- as.character(lvls)
  labels[is.na(labels)] <- "NA"
  stats_df$level <- rep(labels, each = length(content_cols))
  stats_df[, c("level", "column", "mean", "median", "sd", "se", "ci_lower", "ci_upper")]
}

#' Print a statistics data frame as a formatted ASCII table
#'
#' @param stats_df A data frame with columns including mean, median, sd, se, ci_lower, ci_upper
#' @param indent String prefix for each line
#'
#' @noRd
._print_stats_table <- function(stats_df, indent = "  ") {
  if (nrow(stats_df) == 0) return(invisible(NULL))

  has_level <- "level" %in% names(stats_df)
  col_width <- max(nchar(as.character(stats_df$column)), 10)
  level_width <- if (has_level) max(nchar(as.character(stats_df$level)), 6) else 0

  # Fixed widths per numeric column so the table stays aligned regardless
  # of value magnitude (e.g. a 4-digit mean).
  fmt <- function(v) sprintf("%.2f", v)
  num_w <- list(
    mean = max(nchar(vapply(stats_df$mean, fmt, character(1))), nchar("mean")),
    med  = max(nchar(vapply(stats_df$median, fmt, character(1))), nchar("med")),
    sd   = max(nchar(vapply(stats_df$sd, fmt, character(1))), nchar("sd")),
    se   = max(nchar(vapply(stats_df$se, fmt, character(1))), nchar("se"))
  )
  ci_texts <- paste0("[", fmt(stats_df$ci_lower), ", ", fmt(stats_df$ci_upper), "]")
  ci_w <- max(nchar(ci_texts), nchar("95% CI"))

  header_parts <- c(format("column", width = col_width))
  if (has_level) header_parts <- c(header_parts, format("level", width = level_width))
  header <- paste0(indent, paste(header_parts, collapse = "  "),
                   sprintf("  %*s %*s %*s %*s %*s",
                           num_w$mean, "mean", num_w$med, "med",
                           num_w$sd, "sd", num_w$se, "se", ci_w, "95% CI"))
  cat(header, "\n")

  for (i in seq_len(nrow(stats_df))) {
    row <- stats_df[i, ]
    line_parts <- format(as.character(row$column), width = col_width)
    if (has_level) line_parts <- c(line_parts, format(as.character(row$level), width = level_width))
    line <- paste0(
      indent, paste(line_parts, collapse = "  "),
      sprintf("  %*s %*s %*s %*s %*s",
              num_w$mean, fmt(row$mean), num_w$med, fmt(row$median),
              num_w$sd, fmt(row$sd), num_w$se, fmt(row$se),
              ci_w, ci_texts[i])
    )
    cat(line, "\n")
  }
  cat("\n")
  invisible(NULL)
}

#' Remove outlier rows from a simulation data frame
#'
#' For each numeric content column, compute mean and SD grouped by `model`.
#' Mark rows where `abs(value - group_mean) > n_sd * group_sd` as outliers.
#' Return a filtered data frame along with the count of removed rows.
#'
#' @param df A data frame from a sim_result `$data` element
#' @param content_cols Character vector of numeric column names
#' @param n_sd Numeric. Number of standard deviations for the outlier threshold
#'
#' @return A list with `data` (filtered data frame) and `n_removed` (integer)
#'
#' @noRd
._remove_outliers <- function(df, content_cols, n_sd) {
  if (length(content_cols) == 0 || nrow(df) == 0) {
    return(list(data = df, n_removed = 0L))
  }

  outlier_flag <- rep(FALSE, nrow(df))

  for (col in content_cols) {
    x <- df[[col]]
    if (!is.numeric(x)) next

    models <- unique(df$model)
    for (m in models) {
      mask <- df$model == m & !is.na(x)
      vals <- x[mask]
      if (length(vals) < 2) next
      m_val <- mean(vals)
      s_val <- stats::sd(vals)
      if (s_val == 0) next
      outlier_flag[mask] <- outlier_flag[mask] | abs(vals - m_val) > n_sd * s_val
    }
  }

  n_removed <- sum(outlier_flag)
  list(data = df[!outlier_flag, , drop = FALSE], n_removed = n_removed)
}

#' Summarize the responses of a result
#'
#' Prints a detailed summary of a simulation result: when and with which
#' software it ran, which models, items and factors it used, how many
#' responses are missing, and descriptive statistics of the answers.
#' Use `summary(res)` for a first look at the numbers after a run.
#'
#' The summary has these parts:
#'
#' **Run information.** Package and R version, start and end time, duration,
#' measured energy (if any), number of items and iterations, models and
#' factors. For a combined result, one line per original run.
#'
#' **Missingness report.** How many responses are missing, as returned by
#' [missingness_report()].
#'
#' **Summary statistics.** For each numeric response column (e.g. `rating`):
#' mean, median (`med`), standard deviation (`sd`), standard error (`se`)
#' and a 95% confidence interval (mean +/- 1.96 standard errors), over all
#' rows.
#'
#' **Per-factor breakdowns.** The same statistics separately for each level
#' of `model`, `temperature`, `system_prompt` and your own factors. Columns
#' with only one level are skipped.
#'
#' **Slimmed factors.** Factors whose long level texts were replaced by
#' short labels in the data (see `max_text_length` in [llm_simulation()]).
#'
#' @details
#' **Outliers.** An outlier is a value far away from the other values. With
#' `remove_outliers = TRUE`, a value counts as an outlier if it is more than
#' `n_sd` standard deviations away from the mean of its model (computed
#' separately for each model and each numeric response column). A row is
#' removed if any of its values is an outlier. Removal affects only the
#' summary statistics and per-factor breakdowns, not the missingness report,
#' and never changes the result itself.
#'
#' @param object A result from [llm_simulation()] (a `sim_result` object).
#' @param remove_outliers `TRUE` or `FALSE`. If `TRUE`, outliers are left out
#'   of the statistics (see Details). Default `FALSE`.
#' @param n_sd A number >= 0: how many standard deviations from the model's
#'   mean a value must be to count as an outlier. Only used when
#'   `remove_outliers = TRUE`. Default `10`, which removes only extreme
#'   values; e.g. `n_sd = 3` is stricter.
#' @param ... Not used.
#'
#' @return Invisibly, a list with `data` (the result's data table, without
#'   the outlier rows when `remove_outliers = TRUE`) and `metadata` (the
#'   result's metadata). The summary itself is printed.
#'
#' @examples
#' summary(example_sim)
#' summary(example_sim, remove_outliers = TRUE, n_sd = 3)
#'
#' @seealso [aggregate_simulation()] for a table of summary values per
#'   group (e.g. one mean per item and model) to use in further analyses.
#' @export
summary.sim_result <- function(object, remove_outliers = FALSE, n_sd = 10, ...) {
  checkmate::assertFlag(remove_outliers)
  checkmate::assertNumber(n_sd, lower = 0, finite = TRUE)
  data <- object[["data"]]
  meta <- object[["metadata"]]
  is_combined <- "simulation_id" %in% names(data)

  cat("Summary of simulation\n")
  cat("---------------------\n")
  if (is_combined) ._print_runs_overview(data, meta) else ._print_run_overview(data, meta)
  cat("\n")

  content_cols <- ._model_output_cols(data, meta)
  ._print_missingness(object, content_cols)
  ._print_out_of_range(data)

  # Outlier removal applies to the statistics and breakdowns only
  analysis_data <- data
  numeric_content <- Filter(function(col) is.numeric(data[[col]]), content_cols)
  if (remove_outliers && length(numeric_content) > 0) {
    analysis_data <- ._remove_outliers_with_note(data, numeric_content, n_sd)
  }

  cat("Summary statistics (across all items):\n")
  numeric_content <- Filter(function(col) is.numeric(analysis_data[[col]]), content_cols)
  if (length(numeric_content) > 0) {
    ._print_stats_table(._compute_summary_stats(analysis_data, numeric_content))
  } else {
    cat("  No numeric schema-derived columns found.\n\n")
  }
  ._print_factor_breakdowns(analysis_data, meta, content_cols, numeric_content)
  ._print_slimmed_factors(meta, is_combined)

  cat("\n")
  invisible(list(data = analysis_data, metadata = meta))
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
  setdiff(names(data), c(._result_meta_cols, ._get_factor_col_names(meta, data),
                         "simulation_id", meta[["criterion_cols"]]))
}

#' Overview of a single run for summary()
#'
#' Versions, run time, energy, items, iterations, models and factors.
#'
#' @param data,meta Data and metadata of the result.
#'
#' @return `invisible(NULL)`; prints the lines.
#'
#' @noRd
._print_run_overview <- function(data, meta) {
  energy <- ._energy_values(data)
  ._print_fields(list(
    "Package" = ._fmt_versions(meta),
    "R" = meta$r_version,
    "Server" = ._server_lines(._endpoint_table(meta$endpoints)),
    "Run" = sprintf("%s to %s", format(meta$start_time, "%Y-%m-%d %H:%M:%S"),
                    format(meta$end_time, "%Y-%m-%d %H:%M:%S")),
    "Duration" = sprintf("%.1f seconds", meta$total_seconds),
    "Energy" = if (any(is.finite(energy))) sprintf("%.4f kWh", sum(energy, na.rm = TRUE)),
    "Items" = ._fmt_n_items(meta),
    "Iterations" = meta$call_args$iterations,
    "Models" = paste(sort(unique(data$model)), collapse = ", ")
  ), width = nchar("Iterations"))
  ._print_factor_block(data, meta)
  invisible(NULL)
}

#' Overview of a combined result for summary()
#'
#' Number of runs, versions, the time of each run and the total energy.
#'
#' @param data,meta Data and metadata of the result.
#'
#' @return `invisible(NULL)`; prints the lines.
#'
#' @noRd
._print_runs_overview <- function(data, meta) {
  n_runs <- length(meta$call_args)
  energy <- ._energy_values(data)
  run_endpoints <- if (is.data.frame(meta$endpoints)) list(meta$endpoints) else meta$endpoints
  runs <- unlist(lapply(seq_len(n_runs), function(i) {
    endpoints_i <- if (i <= length(run_endpoints)) run_endpoints[[i]] else NULL
    c(sprintf("%d: %s to %s (%.1f s)", i,
              format(meta$start_time[[i]], "%Y-%m-%d %H:%M:%S"),
              format(meta$end_time[[i]], "%Y-%m-%d %H:%M:%S"),
              meta$total_seconds[[i]]),
      paste("   server:", ._server_lines(._endpoint_table(endpoints_i))))
  }))
  runs <- runs[runs != "   server: "]
  ._print_fields(list(
    "Simulations" = n_runs,
    "Package versions" = ._fmt_versions(meta),
    "R versions" = paste(unique(unlist(meta$r_version)), collapse = ", "),
    "Runs" = runs,
    "Energy" = if (any(is.finite(energy))) sprintf("%.4f kWh total", sum(energy, na.rm = TRUE))
  ), width = nchar("Package versions"))
  invisible(NULL)
}

#' Missingness section of summary()
#'
#' Always computed on the full data, before any outlier removal.
#'
#' @param object The result.
#' @param content_cols Columns with the model's answers.
#'
#' @return `invisible(NULL)`; prints the section.
#'
#' @noRd
._print_missingness <- function(object, content_cols) {
  cat("Missingness report:\n")
  if (length(content_cols) > 0) {
    report <- try(missingness_report(object), silent = TRUE)
    if (inherits(report, "data.frame")) print(report)
  } else {
    cat("  No schema-derived columns found.\n")
  }
  cat("\n")
  invisible(NULL)
}

#' Line on answers rejected by a value_range, for summary()
#'
#' Printed only when a `value_range` rejected answers, during the run or
#' later through [apply_value_range()].
#'
#' @param data Result data.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._print_out_of_range <- function(data) {
  n_out <- sum(._out_of_range_rows(data))
  if (n_out > 0) {
    cat(sprintf("Values outside value_range: %d of %d calls (%.1f%%)\n\n",
                n_out, nrow(data), if (nrow(data) > 0) 100 * n_out / nrow(data) else 0))
  }
  invisible(NULL)
}

#' Remove outliers for summary() and say how many
#'
#' @param data Result data.
#' @param numeric_content Numeric columns with the model's answers.
#' @param n_sd Distance from the per-model mean, in standard deviations.
#'
#' @return The data without outliers (see `._remove_outliers()`).
#'
#' @noRd
._remove_outliers_with_note <- function(data, numeric_content, n_sd) {
  outliers <- ._remove_outliers(data, numeric_content, n_sd)
  n <- outliers$n_removed
  if (n > 0) {
    cat(sprintf("  Outliers removed: %d row%s (value%s > %.1f SD from per-model group mean)\n",
                n, ifelse(n == 1, "", "s"), ifelse(n == 1, " was", "s were"), n_sd))
    cat("\n")
  }
  outliers$data
}

#' Per-factor breakdowns section of summary()
#'
#' Statistics per level of each design column with at least two levels:
#' model, temperature, system prompt and the factors.
#'
#' @param analysis_data Data after outlier removal.
#' @param meta Metadata of the result.
#' @param content_cols,numeric_content Columns with the model's answers,
#'   all and numeric.
#'
#' @return `invisible(NULL)`; prints the section.
#'
#' @noRd
._print_factor_breakdowns <- function(analysis_data, meta, content_cols, numeric_content) {
  excluded <- c(._result_meta_cols, content_cols, "simulation_id", meta[["criterion_cols"]])
  factor_cols <- unique(c("model", "temperature", "system_prompt",
                          setdiff(names(analysis_data), excluded)))
  if (length(numeric_content) == 0) return(invisible(NULL))
  cat("Per-factor breakdowns:\n")
  for (fc in factor_cols) {
    n_levels <- length(unique(analysis_data[[fc]]))
    if (n_levels < 2) next
    cat(sprintf("\n  Factor: %s (%d levels)\n", fc, n_levels))
    ._print_stats_table(._compute_factor_stats(analysis_data, fc, numeric_content),
                        indent = "    ")
  }
  invisible(NULL)
}

#' Slimmed factors section of summary()
#'
#' Lists the factors whose long levels were replaced by short labels, per
#' run for a combined result.
#'
#' @param meta Metadata of the result.
#' @param is_combined Whether the result is combined.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._print_slimmed_factors <- function(meta, is_combined) {
  print_mappings <- function(fm) {
    for (fn in names(fm)) cat(sprintf("  %-20s %d levels\n", fn, nrow(fm[[fn]])))
  }
  if (is_combined) {
    for (i in seq_along(meta$factor_mappings)) {
      fm <- meta$factor_mappings[[i]]
      if (length(fm) > 0) {
        cat(sprintf("\nSlimmed factors (sim %d):\n", i))
        print_mappings(fm)
      }
    }
  } else if (length(meta$factor_mappings) > 0) {
    cat("\nSlimmed factors (text that was abbreviated to shorter labels):\n")
    print_mappings(meta$factor_mappings)
  }
  invisible(NULL)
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

#' Summarize cost, tokens, time and energy of a run
#'
#' Shows what a run used: number of calls, tokens, money, time and energy,
#' per model (or per any other grouping) and in total. It also estimates
#' what a larger run would use. Use this after a small test run to decide
#' how many iterations you can afford.
#'
#' **Tokens** are the pieces of text a model reads and writes; providers
#' charge by them. `tokens_in` counts the prompt, `tokens_out` the answer.
#' Both are the counts the provider reports. How tokens are counted may change
#' with Ollama versions, for example.
#'
#' **Cost** in US dollars is the price that `ellmer` reports for each call.
#' It is often missing (`NA`), e.g. for local models (Ollama, LM Studio) or
#' models without a known price. `n_with_cost` tells you how many calls
#' have a cost.
#'
#' **Energy** in kilowatt hours is available only when energy was measured
#' during the run (see `track_energy` in [llm_simulation()]); otherwise it is
#' `NA`.
#'
#' **Extrapolation** means estimating a larger run from this one. The
#' extrapolation table multiplies the totals by each factor in
#' `extrapolate`: factor `5` shows the expected use of a run with five times
#' as many calls, e.g. 50 instead of 10 iterations.
#'
#' @details
#' Projected costs are the mean cost of the calls that have a cost, times
#' the projected number of calls. Calls without a reported cost therefore
#' count as average calls. Tokens, duration and energy are the observed
#' totals times the factor.
#'
#' @param sim_result A result from [llm_simulation()] (a `sim_result`
#'   object).
#' @param group_by Names of the data columns to group by, as a character
#'   vector. One table row is made per combination of their values. Default
#'   `"model"`; e.g. `c("model", "temperature")` splits further.
#'   `"item"` stands for the column `item_id`.
#' @param extrapolate Numbers to multiply the totals with for the
#'   extrapolation table (see above). Default `c(2, 5, 10)`. Use `NULL` to
#'   leave the table out.
#'
#' @return A `cost_summary` object, which prints as tables. It is a list
#'   with these elements:
#'   \itemize{
#'     \item `summary`: a data frame with one row per group plus a `"Total"`
#'       row, with columns `group`, `n` (number of calls), `n_with_cost`,
#'       `total_tokens_in`, `total_tokens_out`, `total_cost_usd`,
#'       `mean_cost_usd`, `total_energy_kwh` (divide by `n` for the energy
#'       per call), `total_duration_s` and `mean_duration_s` (seconds the calls took).
#'     \item `extrapolation`: a data frame with one row per factor in
#'       `extrapolate` (labeled e.g. `"5x"`) and the same columns. Left
#'       out when `extrapolate = NULL`.
#'     \item `wall_clock`: the total run time in seconds, from start to end
#'       of the run (one value per run for a combined result).
#'   }
#'
#' @export
#'
#' @examples
#' cost_summary(example_sim)
#' cost_summary(example_sim, group_by = c("model", "example"), extrapolate = NULL)
#'
cost_summary <- function(sim_result,
                         group_by = "model",
                         extrapolate = c(2, 5, 10)) {
  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_item_alias(group_by, sim_result)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE)
  if (!is.null(extrapolate)) {
    checkmate::assertNumeric(extrapolate, lower = 0, any.missing = FALSE)
  }
  data <- sim_result[["data"]]
  ._check_columns(group_by, data, "group_by")

  # One row per group, labeled "level / level", then the Total row
  groups <- unique(data[, group_by, drop = FALSE])
  labels <- do.call(paste, c(lapply(groups, as.character), sep = " / "))
  group_rows <- lapply(seq_len(nrow(groups)), function(i) {
    ._cost_row(labels[i], data[._group_mask(data, group_by, groups[i, ]), , drop = FALSE])
  })
  total_row <- ._cost_row("Total", data)

  result <- list(summary = do.call(rbind, c(group_rows, list(total_row))))
  if (!is.null(extrapolate)) {
    result$extrapolation <- ._extrapolate_costs(total_row, extrapolate)
  }
  result$wall_clock <- sim_result[["metadata"]]$total_seconds
  class(result) <- "cost_summary"
  result
}

#' Rows of the data that belong to one group
#'
#' The mask has no `NA`: a group whose key is `NA` matches the rows with
#' `NA` in that column, and rows with `NA` never match a group with a
#' value. (Comparing with `==` would give `NA`, and subsetting with an `NA`
#' in the mask adds rows of `NA`, so the counts per group would no longer
#' add up to the total.)
#'
#' @param data Result data.
#' @param group_by Grouping columns.
#' @param group One row of the distinct `group_by` values.
#'
#' @return Logical vector, one value per row of `data`.
#'
#' @noRd
._group_mask <- function(data, group_by, group) {
  matches <- mapply(function(col, val) {
    x <- data[[col]]
    if (is.na(val)) is.na(x) else !is.na(x) & (x == val)
  }, group_by, group, SIMPLIFY = FALSE)
  Reduce(`&`, matches)
}

#' One row of the cost table
#'
#' Calls, tokens, cost, energy and duration of a set of calls. Sums and
#' means are `NA` when every value is missing (e.g. a provider that reports
#' no cost), not zero.
#'
#' @param label Name of the row, e.g. a group or `"Total"`.
#' @param rows The calls (rows of the result data).
#'
#' @return One-row data frame.
#'
#' @noRd
._cost_row <- function(label, rows) {
  sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  mean_or_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  seconds <- function(ms) if (is.na(ms)) NA_real_ else ms / 1000
  data.frame(
    group = label,
    n = nrow(rows),
    n_with_cost = sum(!is.na(rows$cost_usd)),
    total_tokens_in = sum_or_na(rows$tokens_in),
    total_tokens_out = sum_or_na(rows$tokens_out),
    total_cost_usd = sum_or_na(rows$cost_usd),
    mean_cost_usd = mean_or_na(rows$cost_usd),
    total_energy_kwh = sum_or_na(._energy_values(rows)),
    total_duration_s = seconds(sum_or_na(rows$duration_ms)),
    mean_duration_s = seconds(mean_or_na(rows$duration_ms)),
    stringsAsFactors = FALSE
  )
}

#' Costs of a run that is a multiple of the given one
#'
#' Scales the Total row by each factor. Calls without a reported cost are
#' assumed to cost as much as the average call with a cost; means stay as
#' they are.
#'
#' @param total_row The Total row from `._cost_row()`.
#' @param factors Multiples, e.g. `c(2, 5, 10)`.
#'
#' @return Data frame with one row per factor, named e.g. `"2x"`.
#'
#' @noRd
._extrapolate_costs <- function(total_row, factors) {
  rows <- lapply(factors, function(fac) {
    scaled <- function(x) if (!is.na(x)) x * fac else NA_real_
    data.frame(
      group = paste0(fac, "x"),
      n = total_row$n * fac,
      n_with_cost = scaled(total_row$n_with_cost),
      total_tokens_in = scaled(total_row$total_tokens_in),
      total_tokens_out = scaled(total_row$total_tokens_out),
      total_cost_usd = scaled(total_row$mean_cost_usd * total_row$n),
      mean_cost_usd = total_row$mean_cost_usd,
      total_energy_kwh = scaled(total_row$total_energy_kwh),
      total_duration_s = scaled(total_row$total_duration_s),
      mean_duration_s = total_row$mean_duration_s,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Render a data frame as an aligned fixed-width text table
#'
#' The first column is treated as a label column: its display width is
#' clamped to `[min_label_width, max_label_width]`, and values longer than
#' `max_label_width` are truncated with a trailing ellipsis. All other
#' columns are sized to their widest entry (header or value) and
#' right-aligned; the label column is left-aligned.
#'
#' @param x A data frame whose first column holds the row labels.
#' @param header Character vector of column headers (defaults to `names(x)`).
#' @param min_label_width Minimum display width of the label column.
#' @param max_label_width Maximum display width of the label column (longer
#'   values are truncated with an ellipsis).
#'
#' @return Character vector of table lines: header, separator, one line per
#'   row, separator.
#'
#' @noRd
._render_table <- function(x, header = NULL,
                           min_label_width = 20, max_label_width = 30) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  if (ncol(x) < 1) stop("._render_table() requires at least one column", call. = FALSE)
  if (is.null(header)) header <- names(x)
  if (length(header) != ncol(x)) {
    stop("header length must match the number of columns", call. = FALSE)
  }

  # Truncate row labels so they fit the cap (the ellipsis counts toward it)
  lab <- as.character(x[[1]])
  lab[is.na(lab)] <- "NA"
  long <- nchar(lab) > max_label_width
  if (any(long)) {
    lab[long] <- paste0(substr(lab[long], 1, max_label_width - 1), "\u2026")
  }

  widths <- pmax(nchar(header),
                 vapply(x, function(col) max(nchar(as.character(col), keepNA = FALSE), 0L), 0L))
  widths[1] <- pmin(pmax(widths[1], min_label_width), max_label_width)

  pad <- function(v, w, left) {
    v <- as.character(v)
    v[is.na(v)] <- "NA"
    if (left) formatC(v, width = w, flag = "-") else formatC(v, width = w)
  }

  rest <- seq_len(ncol(x))[-1]
  fmt_row <- function(vals) {
    line <- pad(vals[[1]], widths[1], TRUE)
    if (length(rest)) {
      line <- paste0(line, "  ",
                     paste(vapply(rest, function(j) pad(vals[[j]], widths[j], FALSE),
                               character(1)),
                           collapse = "  "))
    }
    paste0("  ", line)
  }

  header_vals <- as.list(as.character(header))
  body <- lapply(seq_len(nrow(x)), function(i) {
    vals <- as.list(x[i, , drop = FALSE])
    vals[[1]] <- lab[i]
    fmt_row(vals)
  })

  total_width <- 2L + sum(widths) + 2L * (ncol(x) - 1L)
  sep_line <- strrep("-", total_width)
  c(fmt_row(header_vals), sep_line, unlist(body, use.names = FALSE), sep_line)
}

#' Print a cost summary
#'
#' Prints the tables made by [cost_summary()]: usage per group and in total,
#' the extrapolation table (if any), and the total run time. Costs are shown
#' in US dollars, energy in kilowatt hours (`kWh`) and durations in seconds.
#' Missing values are shown as `NA`. Group names longer than 30 characters
#' are shortened.
#'
#' @param x A `cost_summary` object from [cost_summary()].
#' @param ... Not used.
#'
#' @return `x`, unchanged and invisibly.
#'
#' @examples
#' cs <- cost_summary(example_sim, extrapolate = NULL)
#' print(cs)
#'
#' @export
print.cost_summary <- function(x, ...) {
  # Counts with a comma between thousands, e.g. 38,400
  fmt_count <- function(v) {
    ifelse(is.na(v), "NA", formatC(v, format = "f", digits = 0, big.mark = ","))
  }

  header <- c("group", "n_calls", "n_with_cost", "tokens_in", "tokens_out",
              "total_cost", "mean_cost", "total_energy",
              "total_dur", "mean_dur")

  display_df <- function(df, label_col) {
    data.frame(
      label = as.character(df[[label_col]]),
      n_calls = fmt_count(df$n),
      n_with_cost = fmt_count(df$n_with_cost),
      tokens_in = fmt_count(df$total_tokens_in),
      tokens_out = fmt_count(df$total_tokens_out),
      total_cost = ifelse(is.na(df$total_cost_usd), "NA", sprintf("$%.4f", df$total_cost_usd)),
      mean_cost = ifelse(is.na(df$mean_cost_usd), "NA", sprintf("$%.4f", df$mean_cost_usd)),
      total_energy = ifelse(is.na(df$total_energy_kwh), "NA", sprintf("%.4fkWh", df$total_energy_kwh)),
      total_dur = ifelse(is.na(df$total_duration_s), "NA", sprintf("%.1fs", df$total_duration_s)),
      mean_dur = ifelse(is.na(df$mean_duration_s), "NA", sprintf("%.1fs", df$mean_duration_s)),
      stringsAsFactors = FALSE
    )
  }

  cat("Cost summary\n")
  cat(._render_table(display_df(x$summary, "group"), header), sep = "\n")
  cat("\n")

  if (!is.null(x$extrapolation)) {
    cat("Extrapolated costs (Total x factor)\n")
    extr_header <- header
    extr_header[1] <- "factor"
    cat(._render_table(display_df(x$extrapolation, "group"), extr_header), sep = "\n")
    cat("\n")
  }

  # Wall-clock footer
  wc <- x$wall_clock
  if (is.list(wc)) {
    cat(sprintf("Wall-clock time: %s seconds\n",
                paste(sprintf("%.1f", wc), collapse = ", ")))
  } else {
    cat(sprintf("Wall-clock time: %.1f seconds\n", wc))
  }

  invisible(x)
}




#' Format the llmsim and ellmer versions of a result for printing
#'
#' A result can hold one version per package, several (a run resumed after
#' an update records each version that made calls) or one entry per run
#' (combined results). Each distinct version is shown once; ellmer is left
#' out for results made before its version was recorded.
#'
#' @param meta The `metadata` element of a `sim_result`.
#'
#' @return Character scalar, e.g. `"llmsim 0.1.0; ellmer 0.4.0, 0.5.0"`.
#'
#' @noRd
._fmt_versions <- function(meta) {
  fmt <- function(pkg, versions) {
    versions <- unique(unlist(versions, use.names = FALSE))
    if (length(versions) == 0) NULL else
      paste0(pkg, " ", paste(versions, collapse = ", "))
  }
  paste(c(fmt("llmsim", meta$package_version),
          fmt("ellmer", meta$ellmer_version)), collapse = "; ")
}


#' Print label-value lines with the values lined up
#'
#' Labels are padded to `width`, so that the values of several blocks of
#' one output line up. Entries that are `NULL` or empty are left out; an
#' entry with several values gets one line per value.
#'
#' @param fields Named list: label = value(s).
#' @param width Width of the label column. Default: the longest label of
#'   `print()` for a result.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._print_fields <- function(fields, width = nchar("Values outside value_range")) {
  for (label in names(fields)) {
    value <- fields[[label]]
    if (length(value) == 0) next
    cat(sprintf("  %-*s: %s\n", width, label, value[1]))
    # Further values on lines of their own, below the first
    for (more in value[-1]) cat(sprintf("  %-*s  %s\n", width, "", more))
  }
  invisible(NULL)
}

#' Levels of the design factors in a result, as they appear in its columns
#'
#' The labels or texts of each factor column in design order (the levels of
#' the R factor), numbers in increasing order. Factors without a column
#' (e.g. in another run of a combined result) are left out, as are missing
#' values.
#'
#' @param data,meta Data and metadata of the result.
#'
#' @return Named list: factor name = character vector of levels.
#'
#' @noRd
._result_factor_levels <- function(data, meta) {
  names <- intersect(._get_factor_col_names(meta, data), names(data))
  stats::setNames(lapply(names, function(nm) {
    col <- data[[nm]]
    if (is.factor(col)) {
      lv <- levels(col)
      lv[lv %in% as.character(col)]
    } else if (is.numeric(col)) {
      as.character(sort(unique(col[!is.na(col)])))
    } else {
      unique(as.character(col[!is.na(col)]))
    }
  }), names)
}

#' Factor block of print() for a result
#'
#' @param data,meta Data and metadata of the result.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._print_factor_block <- function(data, meta) {
  levels <- ._result_factor_levels(data, meta)
  if (length(levels) == 0) return(invisible(NULL))
  cat("  Factors:\n")
  for (line in ._factor_lines(levels)) cat(line, "\n", sep = "")
  invisible(NULL)
}

#' Lines describing the levels of each factor
#'
#' One line per factor, e.g. `"    example: 4 levels: no_example,
#' lower_anchor, upper_anchor, both_anchors"`, with the factor names padded
#' so the counts line up. Levels longer than 25 characters are shortened,
#' and at most `max_labels` levels are shown, followed by `...`; with
#' `max_labels = 0`, only the number of levels.
#'
#' @param levels Named list: factor name = character vector of levels.
#' @param max_labels Largest number of levels shown per factor.
#' @param indent Text before each line.
#'
#' @return Character vector of lines.
#'
#' @noRd
._factor_lines <- function(levels, max_labels = 10, indent = "    ") {
  if (length(levels) == 0) return(character(0))
  shorten <- function(x) ifelse(nchar(x) > 25, paste0(substr(x, 1, 22), "..."), x)
  name_w <- max(nchar(names(levels)))
  vapply(names(levels), function(nm) {
    lv <- as.character(levels[[nm]])
    count <- sprintf("%s%-*s: %d levels", indent, name_w, nm, length(lv))
    if (max_labels == 0) return(count)
    shown <- shorten(utils::head(lv, max_labels))
    paste0(count, ": ", paste(shown, collapse = ", "), if (length(lv) > max_labels) ", ...")
  }, character(1), USE.NAMES = FALSE)
}
