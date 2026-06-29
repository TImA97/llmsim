#' Metadata columns present in every simulation result row
#'
#' Each LLM call appends these columns automatically. Schema-derived columns
#' (e.g. `rating`, `confidence`) are added on top and are identified as the
#' set difference: `setdiff(names(df), ._result_meta_cols)`.
#' @keywords internal
._result_meta_cols <- c("iteration", "item_id", "system_prompt", "temperature",
                        "model", "condition_id", "number_of_retries",
                        "iteration_start_time", "duration_ms",
                        "tokens_in", "tokens_out", "cost_usd",
                        "failure_reason", "seed")

#' Standard error helper
#' @keywords internal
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
#'
#' @return A sim_result S3 object
#'
#' @keywords internal
._build_simulation_result <- function(data, call_args, call_args_hash, full_call,
                               condition_grid, seeds, factor_mappings,
                               start_time, end_time) {
  structure(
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
        package_version   = as.character(utils::packageVersion("llmsim")),
        r_version         = R.version.string,
        session_info      = as.list(utils::sessionInfo()),
        factor_mappings   = factor_mappings
      )
    ),
    class = "sim_result"
  )
}


#' Print a sim_result object
#'
#' @param x A sim_result object
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
print.sim_result <- function(x, ...) {
  data <- x[["data"]]
  meta <- x[["metadata"]]

  n_rows <- nrow(data)
  n_cols <- ncol(data)

  models <- sort(unique(data$model))

  fixed_cols <- c("iteration", "item_id", "system_prompt", "temperature",
                  "model", "condition_id", "number_of_retries",
                  "iteration_start_time", "duration_ms", "tokens_in", "tokens_out",
                  "cost_usd", "failure_reason", "seed")
  content_cols <- setdiff(names(data), fixed_cols)

  if (length(content_cols) > 0) {
    na_rate <- mean(is.na(data[, content_cols, drop = FALSE]))
  } else {
    na_rate <- 0
  }

  is_combined <- "simulation_id" %in% names(data)

  cat("sim_result object\n")
  cat(sprintf("  Number of conditions: %d\n", n_rows))
  cat(sprintf("  Columns:    %d\n", n_cols))
  cat(sprintf("  Models:     %s\n", paste(models, collapse = ", ")))

  if (is_combined) {
    n_sims <- length(meta$call_args)
    cat(sprintf("  Simulations: %d\n", n_sims))
    for (i in seq_len(n_sims)) {
      ca <- meta$call_args[[i]]
      cat(sprintf("    sim %d: %d items, %d iterations, %d rows\n",
                  i, length(ca$items), ca$n_iter,
                  sum(data$simulation_id == unique(data$simulation_id)[i])))
    }
    cat(sprintf("  NA rate:    %.1f%%\n", na_rate * 100))
    cat(sprintf("  Durations:  %s seconds\n",
                paste(sprintf("%.1f", meta$total_seconds), collapse = ", ")))
  } else {
    n_items <- length(meta$call_args$items)
    n_iterations <- meta$call_args$n_iter
    cat(sprintf("  Items:      %d\n", n_items))
    cat("  Factors: \n")
    factors <- meta$call_args$factors
    for (i in 1:seq_along(factors)) {
      cat(sprintf("    %s:      %d levels\n", names(factors)[i], length(factors[[i]])))
    }
    cat(sprintf("  Iterations: %d\n", n_iterations))
    cat(sprintf("  NA rate:    %.1f%%\n", na_rate * 100))
    cat(sprintf("  Duration:   %.1f seconds\n", meta$total_seconds))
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
#' @keywords internal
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
#' @keywords internal
._compute_factor_stats <- function(df, factor_col, content_cols) {
  if (length(content_cols) == 0) return(data.frame())

  lvls <- sort(unique(df[[factor_col]]))
  stat_list <- lapply(lvls, function(lv) {
    sub_df <- df[df[[factor_col]] == lv, , drop = FALSE]
    ._compute_summary_stats(sub_df, content_cols)
  })
  stats_df <- do.call(rbind, stat_list)
  stats_df$level <- rep(lvls, each = length(content_cols))
  stats_df[, c("level", "column", "mean", "median", "sd", "se", "ci_lower", "ci_upper")]
}

#' Print a statistics data frame as a formatted ASCII table
#'
#' @param stats_df A data frame with columns including mean, median, sd, se, ci_lower, ci_upper
#' @param indent String prefix for each line
#'
#' @keywords internal
._print_stats_table <- function(stats_df, indent = "  ") {
  if (nrow(stats_df) == 0) return(invisible(NULL))

  has_level <- "level" %in% names(stats_df)
  col_name <- if (has_level) stats_df$column[1] else stats_df$column[1]
  col_width <- max(nchar(as.character(stats_df$column)), 10)
  level_width <- if (has_level) max(nchar(as.character(stats_df$level)), 6) else 0

  header_parts <- c(format("column", width = col_width))
  if (has_level) header_parts <- c(header_parts, format("level", width = level_width))
  header <- paste0(indent, paste(header_parts, collapse = "  "),
                   "  mean   med    sd    se   95% CI")
  cat(header, "\n")

  for (i in seq_len(nrow(stats_df))) {
    row <- stats_df[i, ]
    ci_range <- paste0("[", sprintf("%.2f", row$ci_lower), ", ",
                       sprintf("%.2f", row$ci_upper), "]")
    line_parts <- format(as.character(row$column), width = col_width)
    if (has_level) line_parts <- c(line_parts, format(as.character(row$level), width = level_width))
    line <- paste0(
      indent, paste(line_parts, collapse = "  "),
      "  ", sprintf("%.2f", row$mean),
      "  ", sprintf("%.2f", row$median),
      "  ", sprintf("%.2f", row$sd),
      "  ", sprintf("%.2f", row$se),
      "  ", ci_range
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
#' @keywords internal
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

#' Summarize a sim_result object
#'
#' @param object A sim_result object
#' @param remove_outliers Logical. If `TRUE`, remove outlier values before
#'   computing summary statistics. Outliers are defined as values whose
#'   deviation from the per-model group mean exceeds `n_sd` standard deviations.
#'   Default `FALSE`.
#' @param n_sd Numeric. Number of standard deviations used as the outlier
#'   threshold. Default `10`.
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
summary.sim_result <- function(object, remove_outliers = FALSE, n_sd = 10, ...) {
  data <- object[["data"]]
  meta <- object[["metadata"]]

  is_combined <- "simulation_id" %in% names(data)

  cat("Summary of simulation\n")
  cat("---------------------\n")

  if (is_combined) {
    n_sims <- length(meta$call_args)
    cat(sprintf("  Simulations: %d\n", n_sims))
    cat(sprintf("  Package versions: %s\n",
                paste(meta$package_version, collapse = ", ")))
    cat(sprintf("  R versions: %s\n",
                paste(meta$r_version, collapse = ", ")))
    for (i in seq_len(n_sims)) {
      cat(sprintf("  Run %d: %s to %s (%.1f s)\n",
                  i,
                  format(meta$start_time[[i]], "%Y-%m-%d %H:%M:%S"),
                  format(meta$end_time[[i]], "%H:%M:%S"),
                  meta$total_seconds[[i]]))
    }
  } else {
    cat(sprintf("  Package:   llmsim %s\n", meta$package_version))
    cat(sprintf("  R:         %s\n", meta$r_version))
    cat(sprintf("  Run:       %s to %s\n",
                format(meta$start_time, "%Y-%m-%d %H:%M:%S"),
                format(meta$end_time, "%H:%M:%S")))
    cat(sprintf("  Duration:  %.1f seconds\n", meta$total_seconds))

    n_items <- length(meta$call_args$items)
    n_iterations <- meta$call_args$n_iter
    cat(sprintf("  Items:     %d\n", n_items))
    cat(sprintf("  Iterations: %d\n", n_iterations))
    models <- sort(unique(data$model))
    cat(sprintf("  Models:    %s\n", paste(models, collapse = ", ")))
    if (!is.null(meta$call_args$factors) && length(meta$call_args$factors) > 0) {
      for (fn in names(meta$call_args$factors)) {
        cat(sprintf("  %s:      %d levels\n", fn, length(meta$call_args$factors[[fn]])))
      }
    }
  }

  cat("\n")

  # Identify factor columns from call_args to exclude from content_cols
  if (is_combined) {
    factor_col_names <- unique(unlist(lapply(meta$call_args, function(ca) {
      if (!is.null(ca$factors)) names(ca$factors) else character()
    })))
  } else {
    factor_col_names <- if (!is.null(meta$call_args$factors)) names(meta$call_args$factors) else character()
  }
  content_cols <- setdiff(names(data), c(._result_meta_cols, factor_col_names))

  # Missingness report (always on full data)
  cat("Missingness report:\n")
  if (length(content_cols) > 0) {
    mr <- try(missingness_report(object), silent = TRUE)
    if (inherits(mr, "data.frame")) {
      print(mr)
    }
  } else {
    cat("  No schema-derived columns found.\n")
  }
  cat("\n")

  # Outlier removal (applies to summary stats + per-factor breakdowns only)
  numeric_content <- content_cols[sapply(content_cols, function(col) is.numeric(data[[col]]))]
  analysis_data <- data
  n_outliers_removed <- 0L
  if (remove_outliers && length(numeric_content) > 0) {
    outlier_result <- ._remove_outliers(data, numeric_content, n_sd)
    n_outliers_removed <- outlier_result$n_removed
    analysis_data <- outlier_result$data
    if (n_outliers_removed > 0) {
      cat(sprintf("  Outliers removed: %d row%s (value%s > %.1f SD from per-model group mean)\n",
                  n_outliers_removed,
                  ifelse(n_outliers_removed == 1, "", "s"),
                  ifelse(n_outliers_removed == 1, " was", "s were"),
                  n_sd))
      cat("\n")
    }
  }

  # Summary statistics across all items
  cat("Summary statistics (across all items):\n")
  numeric_content <- content_cols[sapply(content_cols, function(col) is.numeric(analysis_data[[col]]))]
  if (length(numeric_content) > 0) {
    stats_df <- ._compute_summary_stats(analysis_data, numeric_content)
    ._print_stats_table(stats_df)
  } else {
    cat("  No numeric schema-derived columns found.\n\n")
  }

  # Per-factor breakdowns
  excluded <- c(._result_meta_cols, content_cols, "simulation_id")
  factor_cols <- setdiff(names(analysis_data), excluded)
  factor_cols <- unique(c("model", "temperature", "system_prompt", factor_cols))

  if (length(factor_cols) > 0 && length(numeric_content) > 0) {
    cat("Per-factor breakdowns:\n")
    for (fc in factor_cols) {
      n_levels <- length(unique(analysis_data[[fc]]))
      if (n_levels < 2) next
      cat(sprintf("\n  Factor: %s (%d levels)\n", fc, n_levels))
      f_stats <- ._compute_factor_stats(analysis_data, fc, numeric_content)
      ._print_stats_table(f_stats, indent = "    ")
    }
  }

  # Slimmed factors info
  if (is_combined) {
    for (i in seq_along(meta$factor_mappings)) {
      fm <- meta$factor_mappings[[i]]
      if (length(fm) > 0) {
        cat(sprintf("\nSlimmed factors (sim %d):\n", i))
        for (fn in names(fm)) {
          cat(sprintf("  %-20s %d levels\n", fn, nrow(fm[[fn]])))
        }
      }
    }
  } else if (length(meta$factor_mappings) > 0) {
    cat("\nSlimmed factors (text that was abbreviated to shorter labels):\n")
    for (fn in names(meta$factor_mappings)) {
      cat(sprintf("  %-20s %d levels\n", fn, nrow(meta$factor_mappings[[fn]])))
    }
  }

  cat("\n")
  invisible(list(data = data, metadata = meta))
}


#' Access columns of a sim_result object
#'
#' @param x A sim_result object
#' @param name A character string naming a column
#'
#' @return The column from the underlying data frame
#'
#' @export
`$.sim_result` <- function(x, name) {
  if (identical(name, "data")) return(x[["data"]])
  if (identical(name, "metadata")) return(x[["metadata"]])

  x[["data"]][[name]]
}


