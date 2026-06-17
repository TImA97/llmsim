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
#' @importFrom stats sd qnorm
#' @keywords internal
._se <- function(x, na.rm = TRUE) {
  sd(x, na.rm = na.rm) / sqrt(sum(!is.na(x)))
}

._ci <- function(x, p = .95, which = "both") {
  m <- mean(x, na.rm = TRUE)
  s <- ._se(x)
  z <- qnorm(p + (1 - p) / 2)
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
