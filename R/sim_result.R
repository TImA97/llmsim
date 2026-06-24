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
._build_sim_result <- function(data, call_args, call_args_hash, full_call,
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


#' Summarize a sim_result object
#'
#' @param object A sim_result object
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
summary.sim_result <- function(object, ...) {
  data <- object[["data"]]
  meta <- object[["metadata"]]

  is_combined <- "simulation_id" %in% names(data)

  cat("Simulation summary\n")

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
  }

  cat("\n")

  models <- sort(unique(data$model))
  fixed_cols <- c("iteration", "item_id", "system_prompt", "temperature",
                  "model", "condition_id", "number_of_retries",
                  "iteration_start_time", "duration_ms", "tokens_in", "tokens_out",
                  "cost_usd", "failure_reason", "seed")
  content_cols <- setdiff(names(data), fixed_cols)

  cat("Missingness by model:\n")
  for (m in models) {
    subset_df <- data[data$model == m, , drop = FALSE]
    if (length(content_cols) > 0) {
      na_rate <- round(mean(is.na(subset_df[, content_cols, drop = FALSE])) * 100, 1)
    } else {
      na_rate <- 0
    }
    cat(sprintf("  %-20s %d rows, %.1f%% NA\n", m, nrow(subset_df), na_rate))
  }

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
    cat("\nSlimmed factors:\n")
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


