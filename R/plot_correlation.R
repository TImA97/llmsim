#' Plot LLM-Benchmark Correlations
#'
#' Computes Pearson correlations between LLM and benchmark ratings per group,
#' then displays them as points with two layers of uncertainty:
#' MCSE error bars (CI around the mean correlation) and grey tiles showing
#' the averaged per-correlation confidence bounds.
#'
#' @param sim_result A `sim_result` object (must have benchmark columns from [join_benchmark()]).
#' @param llm_col Character scalar naming the schema-derived column with LLM
#'   ratings (e.g. `"rating"`).
#' @param benchmark_col Character scalar naming the benchmark column to
#'   correlate against (e.g. `"gold_rating"`).
#' @param group_by Character vector of column names to group by for correlation
#'   computation. Default `c("model")`. Must be a subset of `facet_by` or equal
#'   to `facet_by` for a one-to-one mapping between groups and facet panels.
#' @param facet_by Character vector of column names to facet the plot by.
#'   Default equals `group_by`. If you pass additional columns here beyond
#'   `group_by`, each facet panel will show multiple points.
#' @param ci_level Numeric in `(0, 1)`. Confidence level for correlation
#'   intervals. Default `0.95`.
#' @param color_by Column name (string) to map to color.
#' @param colors Named character vector of colors for `scale_color_manual`.
#' @param tile_fill Fill color for uncertainty tiles. Default `"grey"`.
#' @param tile_alpha Alpha for uncertainty tiles. Default `0.4`.
#' @param tile_width Width of uncertainty tiles. Default `0.7`.
#' @param guide_intercepts Numeric vector of horizontal guide lines. Default `c(0.2, 0.4, 0.6, 0.8)`.
#' @param y_limits Numeric vector of length 2 for y-axis limits. Default `c(0, 1)`.
#' @param y_breaks Numeric vector of y-axis breaks. Default `seq(0.2, 1, by = 0.2)`.
#' @param y_label String for y-axis label.
#' @param point_size Size of points. Default `4`.
#' @param errorbar_width Width of error bar caps. Default `0.5`.
#' @param errorbar_linewidth Line width of error bars. Default `0.8`.
#' @param text_size Base text size. Default `22`.
#'
#' @return A ggplot object.
#' @export
plot_correlations <- function(
    sim_result,
    llm_col,
    benchmark_col,
    group_by           = c("model"),
    color_by           = "model",
    colors             = NULL,
    tile_fill          = "grey",
    tile_alpha         = 0.4,
    tile_width         = 0.7,
    guide_intercepts   = c(0.2, 0.4, 0.6, 0.8),
    y_limits           = c(0, 1),
    y_breaks           = seq(0.2, 1, by = 0.2),
    y_label            = "Correlation between human and LLM ratings",
    point_size         = 4,
    errorbar_width     = 0.5,
    errorbar_linewidth = 0.8,
    text_size          = 18,
    legend_position    = "bottom"
) {
  # Check whether input is valid
  ._validate_comparison_inputs(sim_result, llm_col, benchmark_col, group_by)
  checkmate::assertCharacter(facet_by, min.len = 1, unique = TRUE, any.missing = FALSE)
  checkmate::assertCharacter(group_by, min.len = 1, max.len = 3, unique = TRUE, any.missing = FALSE)

  # Validate facet_by columns exist
  data <- sim_result[["data"]]
  missing_facet <- setdiff(facet_by, names(data))
  if (length(missing_facet) > 0) {
    stop("facet_by columns not found in result data: ",
         paste(missing_facet, collapse = ", "))
  }

  # Compute correlations per group
  cor_df <- compute_correlations(
    sim_result = sim_result,
    llm_col = llm_col,
    benchmark_col = benchmark_col,
    group_by = group_by,
    ci_level = ci_level,
    min_n = min_n
  )

  x_var   <- group_by[1]
  row_var <- if (length(group_by) >= 2) group_by[2] else NULL
  col_var <- if (length(group_by) == 3) group_by[3] else NULL

  # Build horizontal guide lines from a vector of intercepts
  guide_lines <- lapply(guide_intercepts, function(yint) {
    ggplot2::geom_hline(
      yintercept = yint,
      linetype   = "solid",
      linewidth  = 0.5,
      color      = "grey"
    )
  })

  # Facet layer
  facet_layer <- if (!is.null(row_var) && !is.null(col_var)) {
    ggplot2::facet_grid(
      rows     = ggplot2::vars(.data[[row_var]]),
      cols     = ggplot2::vars(.data[[col_var]]),
      labeller = ggplot2::label_both
    )
  } else if (!is.null(row_var)) {
    ggplot2::facet_wrap(
      ggplot2::vars(.data[[row_var]]),
      labeller = ggplot2::label_both
    )
  } else {
    NULL
  }

  p <- ggplot2::ggplot(
    aggregated_results,
    ggplot2::aes(
      x   = .data[[x_var]],
      y   = cor,
      col = .data[[color_by]]
    )
  ) +
    theme_sim() +
    # Uncertainty interval tiles
    ggplot2::geom_tile(
      data = cor_df,
      ggplot2::aes(
        x      = .data[[x_var]],
        y      = (cor_uncertainty_lower + cor_uncertainty_upper) / 2,
        height = cor_uncertainty_upper - cor_uncertainty_lower,
        width  = tile_width
      ),
      inherit.aes = FALSE,
      fill        = tile_fill,
      alpha       = tile_alpha
    ) +
    # Grey guide lines
    guide_lines +
    # Hard boundaries at 0 and 1
    ggplot2::geom_hline(yintercept = 0, linetype = "solid") +
    ggplot2::geom_hline(yintercept = 1, linetype = "solid") +
    # Data layers
    ggplot2::geom_point(size = point_size) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = cor_mcse_ci_lb, ymax = cor_mcse_ci_ub),
      width     = errorbar_width,
      linewidth = errorbar_linewidth
    ) +
    ggplot2::scale_y_continuous(
      name   = y_label,
      limits = y_limits,
      breaks = y_breaks,
      labels = scales::number_format(accuracy = 0.01),
      expand = FALSE
    ) +
    facet_layer +
    ggplot2::scale_color_manual(values = colors) +
    ggplot2::theme(
      legend.position  = legend_position,
      axis.text.x      = ggplot2::element_text(angle = 90, hjust = 1),
      text             = ggplot2::element_text(size = text_size)
    )

  p
}
