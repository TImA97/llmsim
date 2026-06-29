#' Plot LLM-Criterion Correlations
#'
#' Computes Pearson correlations between LLM and criterion ratings per group,
#' then displays them as points with two layers of uncertainty:
#' MCSE error bars (CI around the mean correlation) and grey tiles showing
#' the averaged per-correlation confidence bounds.
#'
#' @param sim_result A `sim_result` object (must have criterion columns from [join_criterion()]).
#' @param llm_col Character scalar naming the schema-derived column with LLM
#'   ratings (e.g. `"rating"`).
#' @param criterion_col Character scalar naming the criterion column to
#'   correlate against (e.g. `"gold_rating"`).
#' @param group_by Character vector of column names to group by for correlation
#'   computation. Default `c("model")`. Must be a subset of `facet_by` or equal
#'   to `facet_by` for a one-to-one mapping between groups and facet panels.
#' @param facet_by Character vector of column names to facet the plot by.
#'   Default equals `group_by`. If you pass additional columns here beyond
#'   `group_by`, each facet panel will show multiple points.
#' @param ci_level Numeric in `(0, 1)`. Confidence level for correlation
#'   intervals. Default `0.95`.
#' @param min_n Minimum number of observations required to compute a
#'   correlation. Groups with fewer observations are dropped. Default `3`.
#' @param color_by Column name (string) to map to color. Must be one of the
#'   columns in `group_by`.
#' @param colors Character vector of colors for `scale_color_manual`. If a single
#'   unnamed string (e.g. `"blue"`) it is recycled across all categories. If
#'   `NULL` (default), a colorblind-friendly palette is auto-generated via `hcl()`.
#' @param tile_fill Fill color for uncertainty tiles. Default `"grey"`.
#' @param tile_alpha Alpha for uncertainty tiles. Default `0.4`.
#' @param tile_width Width of uncertainty tiles. Default `0.7`.
#' @param y_limits Numeric vector of length 2 for y-axis limits. Default `c(-1, 1)`.
#' @param y_breaks Numeric vector of y-axis breaks. If `NULL` (default), breaks
#'   are set to `seq(-1, 1, by = 0.2)`.
#' @param y_label String for y-axis label.
#' @param point_size Size of points. Default `4`.
#' @param errorbar_width Width of error bar caps. Default `0.5`.
#' @param errorbar_linewidth Line width of error bars. Default `0.8`.
#' @param text_size Base text size. Default `18`.
#' @param legend_position Position for the legend. Default `"bottom"`.
#'
#' @return A ggplot object.
#' @export
plot_correlations <- function(
    sim_result,
    llm_col,
    criterion_col,
    group_by           = c("model"),
    facet_by           = NULL,
    color_by           = "model",
    colors             = NULL,
    ci_level           = 0.95,
    min_n              = 3,
    tile_fill          = "grey",
    tile_alpha         = 0.4,
    tile_width         = 0.7,
    y_limits           = c(-1, 1),
    y_breaks           = NULL,
    y_label            = "Correlation between human and LLM ratings",
    point_size         = 4,
    errorbar_width     = 0.5,
    errorbar_linewidth = 0.8,
    text_size          = 18,
    legend_position    = "bottom"
) {
  # Check whether input is valid
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  checkmate::assertCharacter(group_by, min.len = 1, max.len = 3, unique = TRUE, any.missing = FALSE)

  # Default facet_by to group_by if not specified
  if (is.null(facet_by)) facet_by <- group_by

  checkmate::assertCharacter(facet_by, min.len = 1, unique = TRUE, any.missing = FALSE)

  # Validate facet_by columns exist
  data <- sim_result[["data"]]
  missing_facet <- setdiff(facet_by, names(data))
  if (length(missing_facet) > 0) {
    stop("facet_by columns not found in result data: ",
         paste(missing_facet, collapse = ", "))
  }

  # Validate color_by is a group_by column (cor_df only has group_by columns)
  if (!color_by %in% group_by) {
    stop("color_by must be one of the group_by columns, got: ", color_by)
  }

  # Compute correlations per group
  cor_df <- compute_correlations(
    sim_result = sim_result,
    llm_col = llm_col,
    criterion_col = criterion_col,
    group_by = group_by,
    ci_level = ci_level,
    min_n = min_n
  )

  x_var   <- group_by[1]
  row_var <- if (length(group_by) >= 2) group_by[2] else NULL
  col_var <- if (length(group_by) == 3) group_by[3] else NULL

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

  # Build color scale
  n_colors <- length(unique(cor_df[[color_by]]))

  if (!is.null(colors)) {
    # Single string (e.g. "blue") is recycled across all categories
    if (length(colors) == 1 && is.null(names(colors))) {
      color_values <- rep(colors, n_colors)
    } else {
      color_values <- colors
    }
  } else {
    # Auto-generate a colorblind-friendly palette via base R hcl()
    color_values <- hcl(seq(0, 360, length.out = n_colors + 1)[1:n_colors],
                        c = 100, l = 65)
  }

  if (!is.null(colors) && length(colors) > 1 && length(colors) != n_colors) {
    warning("length(colors) = ", length(colors), " does not match number of groups (",
            n_colors, "). Colors may be recycled or mismatched.")
  }

  color_scale <- ggplot2::scale_color_manual(values = color_values)

  # Default y_breaks to fixed -1 to 1 in steps of 0.2
  if (is.null(y_breaks)) {
    y_breaks <- seq(-1, 1, by = 0.2)
  }

  p <- ggplot2::ggplot(
    cor_df,
    ggplot2::aes(
      x   = .data[[x_var]],
      y   = cor,
      col = .data[[color_by]]
    )
  ) +
    theme_simulation() +
    # Uncertainty interval tiles
    ggplot2::geom_tile(
      data = cor_df,
      ggplot2::aes(
        x      = .data[[x_var]],
        y      = (cor_lb_mean + cor_ub_mean) / 2,
        height = cor_ub_mean - cor_lb_mean,
        width  = tile_width
      ),
      inherit.aes = FALSE,
      fill        = tile_fill,
      alpha       = tile_alpha
    ) +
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
    color_scale +
    ggplot2::theme(
      legend.position  = legend_position,
      axis.text.x      = ggplot2::element_text(angle = 90, hjust = 1),
      text             = ggplot2::element_text(size = text_size)
    )

  p
}
