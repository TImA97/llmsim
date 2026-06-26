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

._ci <- function(x, p = .95, which = "both") {
  m <- mean(x, na.rm = TRUE)
  s <- ._se(x)
  z <- stats::qnorm(p + (1 - p) / 2)
  r <- c(lower = m - z * s, upper = m + z * s)
  if (which == "both") {
    r
  } else if (which == "lower") {
    r[1]
  } else {
    r[2]
  }
}


#' Missingness Report for Simulation Results
#'
#' Computes the NA rate for schema-derived columns grouped by model and
#' any factor columns supplied via `groups`. Flags combinations where
#' the NA rate exceeds `threshold`.
#'
#' @param sim_result A `sim_result` object.
#' @param groups Character vector of column names to group by.
#'   Default: `NULL`, which auto-detects as `"model"` plus all factor
#'   columns from the design (columns that are neither metadata nor
#'   schema-derived).
#' @param threshold Numeric in `[0, 1]`. Combinations with NA rate above
#'   this value are flagged. Default `0.1` (10 percent).
#'
#' @return A data frame with columns: grouping columns, `n`, `n_na`,
#'   `na_rate`, and `flagged` (logical).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 2)
#'   missingness_report(res)
#' }
missingness_report <- function(sim_result,
                               groups = NULL,
                               threshold = 0.1) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertNumeric(threshold, lower = 0, upper = 1, len = 1)

  data <- sim_result[["data"]]

  content_cols <- setdiff(names(data), ._result_meta_cols)
  if (length(content_cols) == 0) {
    stop("No schema-derived columns found in the result data.")
  }

  # Default grouping: model + factor columns (not metadata, not content)
  if (is.null(groups)) {
    factor_cols <- setdiff(names(data), c(._result_meta_cols, content_cols))
    groups <- unique(c("model", factor_cols))
    groups <- groups[groups %in% names(data)]
  }

  checkmate::assertCharacter(groups, min.len = 1, unique = TRUE)
  if (!all(groups %in% names(data))) {
    stop("groups columns must exist in the result data: ",
         paste(setdiff(groups, names(data)), collapse = ", "))
  }

  # Per-row NA count across all schema-derived columns
  na_count <- rowSums(is.na(data[, content_cols, drop = FALSE]))

  data |>
    dplyr::mutate(na_count = na_count) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::summarise(
      n = dplyr::n(),
      n_na = sum(na_count > 0),
      na_rate = n_na / n,
      .groups = "drop"
    ) |>
    dplyr::mutate(flagged = na_rate > threshold) |>
    dplyr::arrange(dplyr::desc(na_rate))
}


#' Plot Distribution of Ratings
#'
#' Produces a histogram with a frequency polygon overlay for a schema-derived column
#' (default: `rating`). Optionally facets by model or any other column.
#'
#' @param sim_result A `sim_result` object.
#' @param value_col Column to plot. Default `"rating"`.
#' @param facet_by Column name to facet by. Default `NULL` (no faceting).
#' @param geom Character scalar: `"histogram"` or `"density"`. Default `"histogram"`.
#' @param bin_width Width of histogram bins. Only used when `geom = "histogram"`.
#'   Default `NULL` (ggplot2 auto).
#' @param ... Additional arguments passed to the plot layers.
#'
#' @return A ggplot2 object.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 2)
#'   plot_distribution(res)
#'   plot_distribution(res, facet_by = "model")
#' }
plot_distribution <- function(sim_result,
                              value_col = "rating",
                              facet_by = NULL,
                              geom = "histogram",
                              bin_width = NULL,
                              ...) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(value_col, len = 1)
  checkmate::assertChoice(geom, c("histogram", "density"))

  data <- sim_result[["data"]]

  if (!value_col %in% names(data)) {
    stop("value_col '", value_col, "' not found in result data. ",
         "Available: ", paste(names(data), collapse = ", "))
  }

  if (!is.null(facet_by) && !facet_by %in% names(data)) {
    stop("facet_by '", facet_by, "' not found in result data.")
  }

  p <- ggplot2::ggplot(
    data[, c(value_col, facet_by), drop = FALSE],
    ggplot2::aes(x = .data[[value_col]])
  )

  if (geom == "histogram") {
    p <- p + ggplot2::geom_histogram(binwidth = bin_width, ...)
  } else if (geom == "density") {
    p <- p + ggplot2::geom_density(...)
  }

  if (!is.null(facet_by)) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[facet_by]]))
  }

  p
}

#' Cost Summary for Simulation Results
#'
#' Computes a per-group cost and resource usage summary from a `sim_result`
#' object. For each group (default: per model), it reports call counts, token
#' usage, costs, and durations. An extrapolation table shows projected costs
#' for increased iteration counts.
#'
#' @param sim_result A `sim_result` object.
#' @param group_by Character vector of column names to group by.
#'   Default: `"model"`.
#' @param extrapolate Numeric vector of multipliers for cost extrapolation.
#'   Each multiplier shows the projected total costs if the simulation were
#'   run with that many times the iterations. Default: `c(2, 5, 10)`.
#'   Set to `NULL` to skip extrapolation.
#'
#' @return A `cost_summary` list with elements:
#'   \itemize{
#'     \item `summary` — data frame with one row per group plus a Total row,
#'       columns: `n`, `n_with_cost`, `total_tokens_in`, `total_tokens_out`,
#'       `total_cost_usd`, `mean_cost_usd`, `total_duration_s`,
#'       `mean_duration_s`.
#'     \item `extrapolation` — data frame with one row per extrapolation
#'       factor, same cost/time columns scaled by the factor. Omitted if
#'       `extrapolate = NULL`.
#'   }
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 2)
#'   cost_summary(res)
#'   cost_summary(res, extrapolate = c(3, 10, 20))
#' }
cost_summary <- function(sim_result,
                         group_by = "model",
                         extrapolate = c(2, 5, 10)) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE)
  if (!is.null(extrapolate)) {
    checkmate::assertNumeric(extrapolate, lower = 0, any.missing = FALSE)
  }

  data <- sim_result[["data"]]
  meta <- sim_result[["metadata"]]

  # Validate group_by columns exist
  if (!all(group_by %in% names(data))) {
    stop("group_by columns must exist in the result data: ",
         paste(setdiff(group_by, names(data)), collapse = ", "))
  }

  # Helper: safe sum — returns NA if all values are NA, else sum
  safe_sum <- function(x) {
    if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }

  safe_mean <- function(x) {
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }

  # Get unique groups
  groups <- unique(data[, group_by, drop = FALSE])
  group_labels <- apply(groups, 1, function(row) {
    paste(as.character(row), collapse = " / ")
  })

  # Build summary table
  summary_list <- lapply(seq_len(nrow(groups)), function(i) {
    grp <- groups[i, ]
    mask <- mapply(function(col, val) {
      data[[col]] == val
    }, group_by, grp, SIMPLIFY = FALSE)
    mask <- Reduce(`&`, mask)
    sub <- data[mask, , drop = FALSE]

    # For group label column
    grp_label <- group_labels[i]

    n_calls <- nrow(sub)
    n_cost <- sum(!is.na(sub$cost_usd))
    t_tokens_in <- safe_sum(sub$tokens_in)
    t_tokens_out <- safe_sum(sub$tokens_out)
    t_cost <- safe_sum(sub$cost_usd)
    m_cost <- safe_mean(sub$cost_usd)
    t_dur_ms <- safe_sum(sub$duration_ms)
    m_dur_ms <- safe_mean(sub$duration_ms)

    data.frame(
      group = grp_label,
      n = n_calls,
      n_with_cost = n_cost,
      total_tokens_in = t_tokens_in,
      total_tokens_out = t_tokens_out,
      total_cost_usd = t_cost,
      mean_cost_usd = m_cost,
      total_duration_s = if (!is.na(t_dur_ms)) t_dur_ms / 1000 else NA_real_,
      mean_duration_s = if (!is.na(m_dur_ms)) m_dur_ms / 1000 else NA_real_,
      stringsAsFactors = FALSE
    )
  })

  summary_df <- do.call(rbind, summary_list)

  # Add total row
  total_row <- data.frame(
    group = "Total",
    n = nrow(data),
    n_with_cost = sum(!is.na(data$cost_usd)),
    total_tokens_in = safe_sum(data$tokens_in),
    total_tokens_out = safe_sum(data$tokens_out),
    total_cost_usd = safe_sum(data$cost_usd),
    mean_cost_usd = safe_mean(data$cost_usd),
    total_duration_s = safe_sum(data$duration_ms) / 1000,
    mean_duration_s = safe_mean(data$duration_ms) / 1000,
    stringsAsFactors = FALSE
  )

  summary_df <- rbind(summary_df, total_row)

  # Build result list
  result <- list(summary = summary_df)

  # Build extrapolation table
  if (!is.null(extrapolate)) {
    extrap_list <- lapply(extrapolate, function(fac) {
      data.frame(
        group = paste0(fac, "x"),
        n = total_row$n * fac,
        n_with_cost = if (!is.na(total_row$n_with_cost)) total_row$n_with_cost * fac else NA_real_,
        total_tokens_in = if (!is.na(total_row$total_tokens_in)) total_row$total_tokens_in * fac else NA_real_,
        total_tokens_out = if (!is.na(total_row$total_tokens_out)) total_row$total_tokens_out * fac else NA_real_,
        total_cost_usd = if (!is.na(total_row$total_cost_usd)) total_row$total_cost_usd * fac else NA_real_,
        mean_cost_usd = total_row$mean_cost_usd,
        total_duration_s = if (!is.na(total_row$total_duration_s)) total_row$total_duration_s * fac else NA_real_,
        mean_duration_s = total_row$mean_duration_s,
        stringsAsFactors = FALSE
      )
    })
    result$extrapolation <- do.call(rbind, extrap_list)
  }

  # Attach metadata for print method
  result$wall_clock <- meta$total_seconds
  class(result) <- "cost_summary"

  # Auto-print
  print(result)

  invisible(result)
}

#' Print a cost_summary object
#'
#' @param x A cost_summary object
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
print.cost_summary <- function(x, ...) {
  fmt_num <- scales::number_format()

  fmt <- "  %-20s  %7d  %11d  %12s  %12s  %10s  %10s  %8s  %8s"
  hdr <- "  %-20s  %7s  %11s  %12s  %12s  %10s  %10s  %8s  %8s"
  sep_line <- strrep("-", 103)

  format_row <- function(df) {
    lines <- character(nrow(df))
    for (i in seq_len(nrow(df))) {
      r <- df[i, ]
      t_in <- if (is.na(r$total_tokens_in)) "NA" else fmt_num(r$total_tokens_in)
      t_out <- if (is.na(r$total_tokens_out)) "NA" else fmt_num(r$total_tokens_out)
      t_cost <- if (is.na(r$total_cost_usd)) "NA" else sprintf("$%.4f", r$total_cost_usd)
      m_cost <- if (is.na(r$mean_cost_usd)) "NA" else sprintf("$%.4f", r$mean_cost_usd)
      t_dur <- if (is.na(r$total_duration_s)) "NA" else sprintf("%.1fs", r$total_duration_s)
      m_dur <- if (is.na(r$mean_duration_s)) "NA" else sprintf("%.1fs", r$mean_duration_s)
      lines[i] <- sprintf(fmt,
                          r$group, r$n, r$n_with_cost,
                          t_in, t_out, t_cost, m_cost, t_dur, m_dur)
    }
    lines
  }

  cat("Cost summary\n")
  cat(sep_line, "\n", sep = "")
  cat(sprintf(hdr,
              "group", "n_calls", "n_with_cost", "tokens_in", "tokens_out",
              "total_cost", "mean_cost", "total_dur", "mean_dur"), "\n")
  cat(sep_line, "\n", sep = "")
  cat(format_row(x$summary), sep = "\n")
  cat("\n")

  if (!is.null(x$extrapolation)) {
    cat("Extrapolated costs (Total x factor)\n")
    cat(sep_line, "\n", sep = "")
    cat(sprintf(hdr,
                "factor", "n_calls", "n_with_cost", "tokens_in", "tokens_out",
                "total_cost", "mean_cost", "total_dur", "mean_dur"), "\n")
    cat(sep_line, "\n", sep = "")
    cat(format_row(x$extrapolation), sep = "\n")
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
