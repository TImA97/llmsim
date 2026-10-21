#' Build a manual color scale for plot functions
#'
#' Internal helper that replaces the duplicated color-scale blocks in
#' [plot_boot_correlations()] and [plot_correlations()].
#'
#' @param n_colors Integer number of distinct color categories.
#' @param colors Character vector of colors. If a single unnamed string it is
#'   recycled across all categories. If `NULL`, an hcl palette is generated.
#' @param is_fill Logical. If `TRUE`, returns a fill scale instead of a color
#'   scale.
#'
#' @return A `ggplot2::scale_color_manual` or `scale_fill_manual` object.
#'
#' @keywords internal
._build_color_scale <- function(n_colors, colors = NULL, is_fill = FALSE) {
  if (!is.null(colors)) {
    if (length(colors) == 1 && is.null(names(colors))) {
      color_values <- rep(colors, n_colors)
    } else {
      color_values <- colors
    }
  } else {
    color_values <- hcl(seq(0, 360, length.out = n_colors + 1)[1:n_colors],
                        c = 100, l = 65)
  }

  if (!is.null(colors) && length(colors) > 1 && length(colors) != n_colors) {
    warning("length(colors) = ", length(colors), " does not match number of groups (",
            n_colors, "). Colors may be recycled or mismatched.")
  }

  if (is_fill) {
    ggplot2::scale_fill_manual(values = color_values)
  } else {
    ggplot2::scale_color_manual(values = color_values)
  }
}

#' Resolve the criterion column, auto-selecting when not supplied
#'
#' Internal helper shared by [plot_boot_correlations()] and
#' [plot_correlations()]: if `criterion_col` is `NULL`, the first column
#' recorded in `metadata$criterion_cols` (by [join_criterion()]) is used and
#' a message is emitted. Errors if no criterion columns are present.
#'
#' @param sim_result A `sim_result` object.
#' @param criterion_col Character scalar naming the criterion column, or `NULL`.
#'
#' @return A single non-`NULL` character scalar.
#'
#' @keywords internal
._resolve_criterion_col <- function(sim_result, criterion_col) {
  if (is.null(criterion_col)) {
    crit_cols <- sim_result$metadata$criterion_cols
    if (is.null(crit_cols) || length(crit_cols) == 0) {
      stop("No criterion columns found. Have you run join_criterion() yet?")
    }
    criterion_col <- crit_cols[1]
    message("Auto-selected criterion column: ", criterion_col)
  }
  criterion_col
}

#' Plot Bootstrapped Correlation Aggregation Curve
#'
#' Shows how the correlation between LLM and criterion ratings improves
#' as more iterations are averaged. Calls [boot_correlations()] internally,
#' then displays the mean correlation per sample size as lines with points.
#' The error bars show the range of correlations across repetitions
#' (`cor_lb` to `cor_ub`), i.e. how much a study with that many iterations
#' could vary; they are not confidence intervals of the mean.
#'
#' @param sim_result A `sim_result` object (must have criterion columns from [join_criterion()]).
#' @param llm_col Character scalar naming the schema-derived column with LLM
#'   ratings (e.g. `"rating"`).
#' @param criterion_col Character scalar naming the criterion column to
#'   correlate against (e.g. `"gold_rating"`). If `NULL` (default) and multiple
#'   criterion columns exist, the first one is auto-selected.
#' @param group_by Character vector of column names to group by.
#'   Default `c("model")`.
#' @param n_iter Integer vector of sample sizes to evaluate.
#'   Default `c(1, 5, 10, 25, 50, 100)`.
#' @param repetitions Integer. Number of resampling repetitions.
#'   Default `100`.
#' @param seed Integer seed for reproducibility. Default `NULL`.
#' @param ci_level Numeric in `(0, 1)`. Coverage of the range shown by the
#'   error bars. Default `0.95`.
#' @param log_x Logical. If `TRUE` (default), x-axis is log-scaled.
#' @param colors Character vector of colors for `scale_color_manual`. If a single
#'   unnamed string (e.g. `"blue"`) it is recycled across all categories. If
#'   `NULL` (default), a colorblind-friendly palette is auto-generated via `hcl()`.
#' @param y_limits Numeric vector of length 2 for y-axis limits. Default `c(-1, 1)`.
#' @param y_breaks Numeric vector of y-axis breaks. If `NULL` (default), breaks
#'   are set to `seq(-1, 1, by = 0.2)`.
#' @param y_label String for y-axis label.
#' @param line_width Line width for the aggregation curves. Default `1`.
#' @param point_size Size of points. Default `3`.
#' @param errorbar_width Width of error bar caps. Default `0.15`.
#' @param errorbar_linewidth Line width of error bars. Default `0.6`.
#' @param text_size Base text size. Default `18`.
#' @param legend_position Position for the legend. Default `"bottom"`.
#'
#' @return A ggplot object.
#' @export
#' @importFrom grDevices hcl
#'
#' @examples
#' \dontrun{
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 50,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'   plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#' }
plot_boot_correlations <- function(
    sim_result,
    llm_col,
    criterion_col = NULL,
    group_by           = c("model"),
    n_iter          = c(1, 5, 10, 25, 50, 100),
    repetitions        = 100,
    seed               = NULL,
    ci_level           = 0.95,
    log_x              = TRUE,
    colors             = NULL,
    y_limits           = c(-1, 1),
    y_breaks           = NULL,
    y_label            = "Correlation between human and LLM ratings",
    line_width         = 1,
    point_size         = 3,
    errorbar_width     = 0.15,
    errorbar_linewidth = 0.6,
    text_size          = 18,
    legend_position    = "bottom"
) {
  # Auto-pick criterion column when none specified
  criterion_col <- ._resolve_criterion_col(sim_result, criterion_col)

  # Validate inputs
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  checkmate::assertCharacter(group_by, min.len = 1, max.len = 3, unique = TRUE, any.missing = FALSE)
  checkmate::assertLogical(log_x, len = 1)

  # Always color by the first group_by column to avoid vertical lines
  # when faceting by a different column
  color_by <- group_by[1]

  # Compute aggregation curve
  agg_df <- boot_correlations(
    sim_result = sim_result,
    llm_col = llm_col,
    criterion_col = criterion_col,
    group_by = group_by,
    n_iter = n_iter,
    repetitions = repetitions,
    ci_level = ci_level,
    seed = seed
  )

  # Build color scale
  n_colors <- length(unique(agg_df[[color_by]]))
  color_scale <- ._build_color_scale(n_colors, colors)

  # Default y_breaks
  if (is.null(y_breaks)) {
    y_breaks <- seq(-1, 1, by = 0.2)
  }

  # X-axis scale
  x_label <- if (log_x) "Number of samples (log scale)" else "Number of samples"
  x_scale <- if (log_x) {
    ggplot2::scale_x_log10(
      labels = scales::comma_format()
    )
  } else {
    NULL
  }

  # Facet layer for multi-group comparisons
  row_var <- if (length(group_by) >= 2) group_by[2] else NULL
  col_var <- if (length(group_by) == 3) group_by[3] else NULL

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
    agg_df,
    ggplot2::aes(
      x   = .data$n_iter,
      y   = .data$correlation,
      col = .data[[color_by]]
    )
  ) +
    theme_simulation() +
    ggplot2::geom_line(linewidth = line_width) +
    ggplot2::geom_point(size = point_size) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$cor_lb, ymax = .data$cor_ub),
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
    x_scale +
    facet_layer +
    color_scale +
    ggplot2::theme(
      legend.position  = legend_position,
      axis.text.x      = ggplot2::element_text(angle = 45, hjust = 1),
      text             = ggplot2::element_text(size = text_size)
    )

  p
}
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
#'   correlate against (e.g. `"gold_rating"`). If `NULL` (default), the first
#'   criterion column (from [join_criterion()]) is auto-selected.
#' @param group_by Character vector of one to three column names to group by
#'   for correlation computation. Default `c("model")`. The first column is
#'   shown on the x axis.
#' @param facet_by Character vector of `group_by` columns (other than the
#'   first) to split the plot into panels. One column gives wrapped panels,
#'   two give a grid. Default `NULL` uses all remaining `group_by` columns.
#'   Columns of `group_by` that are neither on the x axis nor in `facet_by`
#'   appear as several points per panel.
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
    criterion_col = NULL,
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
  # Auto-pick criterion column when none specified
  criterion_col <- ._resolve_criterion_col(sim_result, criterion_col)

  # Check whether input is valid
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  checkmate::assertCharacter(group_by, min.len = 1, max.len = 3, unique = TRUE, any.missing = FALSE)

  # Panels come from group_by columns other than the x axis (the
  # correlation table only contains the group_by columns)
  x_var <- group_by[1]
  if (is.null(facet_by)) facet_by <- setdiff(group_by, x_var)
  checkmate::assertCharacter(facet_by, max.len = 2, unique = TRUE, any.missing = FALSE)
  not_grouped <- setdiff(facet_by, group_by)
  if (length(not_grouped) > 0) {
    stop("facet_by columns must be part of group_by: ",
         paste(not_grouped, collapse = ", "), call. = FALSE)
  }
  facet_by <- setdiff(facet_by, x_var)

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

  row_var <- if (length(facet_by) >= 1) facet_by[1] else NULL
  col_var <- if (length(facet_by) == 2) facet_by[2] else NULL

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
  color_scale <- ._build_color_scale(n_colors, colors)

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
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 2,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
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

  p + theme_simulation()
}
#' Default theme for llmsim plots
#'
#' Returns a ggplot2 theme used as the base for all package plot functions.
#' Defaults to [theme_minimal()] and can be extended in future versions.
#'
#' @return A ggplot2 theme object
#'
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
#'     ggplot2::geom_point() +
#'     theme_simulation()
#' }
theme_simulation <- function() {
  ggplot2::theme_minimal()
}
