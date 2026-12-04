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

#' Get the facts about a run that print() and summary() show
#'
#' The overview values that [print.sim_result()] and `._print_run_overview()`
#' show in their own arrangement: models, item count, iterations, measured
#' energy and the per-row energy shares.
#'
#' @param data,meta Data and metadata of the result.
#'
#' @return Named list with `models`, `items`, `iterations`, `energy_values`
#'   (one value per row, see `._energy_values()`) and `energy_total` (`NULL`
#'   when no energy was measured).
#'
#' @noRd
._get_run_facts <- function(data, meta) {
  energy <- ._energy_values(data)
  list(
    models = paste(sort(unique(data$model)), collapse = ", "),
    items = ._fmt_n_items(meta),
    iterations = meta$call_args$iterations,
    energy_values = energy,
    energy_total = if (any(is.finite(energy)))
      ._fmt_amount(sum(energy, na.rm = TRUE), suffix = " kWh")
  )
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
#' **Total failed calls** are calls that produced no valid answer, e.g.
#' because the server was unreachable, the answer did not match the
#' response schema, or a numeric answer lay outside a `value_range`. Their
#' reason is in the `failure_reason` column, the model's complete answer
#' (if one arrived) in `failure_response`. Their answer fields are `NA`;
#' [missingness_report()] shows how many per model and condition.
#'
#' **outside value_range**, shown below the total, is the part of these
#' calls whose numeric answer was rejected because it lay outside a
#' `value_range` (set in [llm_simulation()] or applied later with
#' [apply_value_range()]). It is shown only when there are such calls.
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

  facts <- ._get_run_facts(data, meta)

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

  energy <- facts$energy_values
  has_energy <- any(is.finite(energy))
  failed <- sprintf("%d of %d (%.1f%%)%s", n_failed, n_rows,
                    if (n_rows > 0) 100 * n_failed / n_rows else 0,
                    if (n_failed > 0) "; see failure_reason, failure_response" else "")
  # Part of the failed calls, so shown indented below the total
  out_of_range <- if (n_out_of_range > 0) {
    sprintf("%d of these %d", n_out_of_range, n_failed)
  }

  cat("sim_result object\n")
  ._print_fields(list(
    "Number of conditions" = n_conditions,
    "Rows" = n_rows,
    "Columns" = n_cols,
    "Models" = facts$models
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
        line <- paste0(line, ", ", ._fmt_amount(sum(energy[sim_mask], na.rm = TRUE), suffix = " kWh"))
      }
      cat(line, "\n", sep = "")
    }
    ._print_factor_block(data, meta)
    ._print_fields(list(
      "Total failed calls" = failed,
      "  outside value_range" = out_of_range,
      "Durations" = paste(paste(sprintf("%.1f", unlist(meta$total_seconds)), collapse = ", "),
                          "seconds"),
      "Energy" = facts$energy_total
    ))
  } else {
    ._print_fields(list("Items" = facts$items))
    ._print_factor_block(data, meta)
    ._print_fields(list(
      "Iterations" = facts$iterations,
      "Total failed calls" = failed,
      "  outside value_range" = out_of_range,
      "Duration" = sprintf("%.1f seconds", meta$total_seconds),
      "Energy" = facts$energy_total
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
      # t quantile, as in aggregate_simulation(); NA with fewer than two values
      n <- sum(!is.na(x))
      q <- if (n >= 2) stats::qt(0.975, df = n - 1) else NA_real_
      c(mean = m, median = stats::median(x, na.rm = TRUE),
        sd = stats::sd(x, na.rm = TRUE), se = s,
        ci_lower = m - q * s, ci_upper = m + q * s)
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
#' and a 95% confidence interval (mean plus or minus the t quantile with
#' n - 1 degrees of freedom times the standard error, as in
#' [aggregate_simulation()]), over all rows.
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
  facts <- ._get_run_facts(data, meta)
  ._print_fields(list(
    "Package" = ._fmt_versions(meta),
    "R" = meta$r_version,
    "Server" = ._server_lines(._endpoint_table(meta$endpoints)),
    "Run" = sprintf("%s to %s", format(meta$start_time, "%Y-%m-%d %H:%M:%S"),
                    format(meta$end_time, "%Y-%m-%d %H:%M:%S")),
    "Duration" = sprintf("%.1f seconds", meta$total_seconds),
    "Energy" = facts$energy_total,
    "Items" = facts$items,
    "Iterations" = facts$iterations,
    "Models" = facts$models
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
    "Energy" = if (any(is.finite(energy))) ._fmt_amount(sum(energy, na.rm = TRUE), suffix = " kWh total")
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
    if (inherits(report, "data.frame")) {
      report$na_rate <- round(report$na_rate, 3)
      print(report, row.names = FALSE)
    }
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
  # Every factor has a mapping; only those whose labels differ from their
  # texts were actually shortened
  shortened <- function(fm) {
    Filter(function(m) is.data.frame(m) && any(m$id != m$level), fm)
  }
  print_mappings <- function(fm) {
    for (fn in names(fm)) cat(sprintf("  %-20s %d levels\n", fn, nrow(fm[[fn]])))
  }
  if (is_combined) {
    for (i in seq_along(meta$factor_mappings)) {
      fm <- shortened(meta$factor_mappings[[i]])
      if (length(fm) > 0) {
        cat(sprintf("\nSlimmed factors (sim %d):\n", i))
        print_mappings(fm)
      }
    }
  } else {
    fm <- shortened(meta$factor_mappings)
    if (length(fm) > 0) {
      cat("\nSlimmed factors (text that was abbreviated to shorter labels):\n")
      print_mappings(fm)
    }
  }
  invisible(NULL)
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
._print_fields <- function(fields, width = nchar("  outside value_range")) {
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
  names <- intersect(._factor_names(meta), names(data))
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
