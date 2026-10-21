#' Build a manual color scale for plot functions
#'
#' Internal helper that builds the color scale of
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

#' Plot correlation with the criterion by number of iterations
#'
#' @description
#' This plot answers how many times a model needs to be asked about each
#' item before its average rating agrees well with the criterion. It shows
#' the correlation with the criterion (on the y axis) for different numbers
#' of iterations per item (on the x axis). Usually the curve rises and
#' then levels off; where it levels off, more iterations add little.
#'
#' The values come from [boot_correlations()]; see there for how they are
#' computed. Run [join_criterion()] first.
#'
#' @details
#' **What the plot shows.** Each point is the mean correlation over the
#' repetitions of the resampling (column `correlation`). The error bars
#' run from `cor_lb` to `cor_ub`: the range in which the correlation of a
#' single study with that many iterations per item would typically fall.
#' They are not a confidence interval of the point.
#'
#' **Colors and panels.** The first `group_by` column sets the line
#' color. A second column splits the plot into panels, and a third column
#' arranges the panels in a grid (second column in rows, third in
#' columns).
#'
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string, e.g. `"rating"`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`. Default `NULL` uses the first column
#'   added by [join_criterion()] and tells you which one in a message.
#' @param group_by Names of one to three columns to draw separate curves
#'   for, as a character vector. Default `"model"`. See Details for how
#'   they map to colors and panels, e.g. `c("model", "style")` gives one
#'   colored line per model and one panel per style. `"item"` (the column `item_id`) is accepted but not useful here,
#'   because each correlation is computed across the items.
#' @param n_iter The numbers of iterations per item to show on the x axis,
#'   as a vector of whole numbers. Default `c(1, 5, 10, 25, 50, 100)`.
#'   Values larger than the number of iterations you collected are left
#'   out with a warning.
#' @param repetitions How often the random drawing is repeated for each
#'   `n_iter` value, a whole number. Default `100`.
#' @param seed A whole number that fixes the random draws, so the plot
#'   comes out the same each time, e.g. `seed = 42`. Default `NULL`.
#' @param ci_level Share of the per-repetition correlations covered by the
#'   error bars, a number between `0` and `1`. Default `0.95`.
#' @param log_x Whether the x axis uses a logarithmic scale, `TRUE`
#'   (default) or `FALSE`. A log scale spreads out small numbers such as
#'   1, 5 and 10.
#' @param colors Colors of the lines, as a character vector with one color
#'   per value of the first `group_by` column, e.g.
#'   `c("darkblue", "orange")`. A single color is used for all lines.
#'   Default `NULL` picks evenly spaced hues.
#' @param y_limits Lowest and highest value of the y axis, as a vector of
#'   two numbers. Default `c(-1, 1)`.
#' @param y_breaks Values at which the y axis is labelled, as a numeric
#'   vector. Default `NULL` labels every `0.2` from `-1` to `1`.
#' @param y_label Title of the y axis, as a string. Default
#'   `"Correlation with criterion"`.
#' @param line_width Width of the lines. Default `1`.
#' @param point_size Size of the points. Default `3`.
#' @param errorbar_width Width of the small caps at the ends of the error
#'   bars. Default `0.15`.
#' @param errorbar_linewidth Line width of the error bars. Default `0.6`.
#' @param text_size Base font size. Default `18`.
#' @param legend_position Where the legend goes: `"bottom"` (default),
#'   `"top"`, `"left"`, `"right"` or `"none"`.
#'
#' @return A ggplot object. Print it to show the plot, or add ggplot2
#'   layers and themes with `+`.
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
#'   # criterion_df has one row per item: the item text in column
#'   # "item_text" and the criterion value (e.g. a human rating) in
#'   # column "gold_rating"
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
    y_label            = "Correlation with criterion",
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
  group_by <- ._resolve_item_alias(group_by, sim_result)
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
#' Plot correlations with the criterion
#'
#' @description
#' This plot answers how closely the ratings of each model agree with the
#' criterion. It shows the average correlation of single iterations with
#' the criterion for each model (or other group), together with two kinds
#' of uncertainty.
#'
#' The values come from [compute_correlations()]; see there for how they
#' are computed. Run [join_criterion()] first.
#'
#' @details
#' **What the plot shows.**
#' * Each point is the average correlation (column `cor`).
#' * The error bar around a point shows how precisely this average is
#'   known (its Monte Carlo standard error interval, columns
#'   `cor_mcse_ci_lb` to `cor_mcse_ci_ub`). It gets shorter with more
#'   iterations.
#' * The grey tile behind a point shows the average confidence interval
#'   of a single correlation (columns `cor_lb_mean` to `cor_ub_mean`). It
#'   shows how uncertain the correlation of one iteration is, mainly
#'   because of the limited number of items.
#' * Horizontal lines mark a correlation of `0` and `1`.
#'
#' **Axes, colors and panels.** The first `group_by` column is on the x
#' axis. `color_by` sets the point color. `facet_by` splits the plot into
#' panels. A `group_by` column that is neither on the x axis nor in
#' `facet_by` shows up as several points at the same x position.
#'
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string, e.g. `"rating"`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`. Default `NULL` uses the first column
#'   added by [join_criterion()] and tells you which one in a message.
#' @param group_by Names of one to three columns to compute correlations
#'   for, as a character vector. You get one point per combination of
#'   their values. The first column is shown on the x axis. Default
#'   `"model"`. `"item"` (the column `item_id`) is accepted but not useful here,
#'   because each correlation is computed across the items.
#' @param facet_by Names of up to two `group_by` columns that split the
#'   plot into panels, e.g. `"style"`. With two columns the panels form a
#'   grid. The x axis column is ignored here. Default `NULL` uses all
#'   `group_by` columns except the first.
#' @param color_by Name of the column that sets the point color, as a
#'   string. Must be one of the `group_by` columns. Default `"model"`.
#' @param colors Colors of the points, as a character vector with one color
#'   per value of `color_by`, e.g. `c("darkblue", "orange")`. A single
#'   color is used for all points. Default `NULL` picks evenly spaced hues.
#' @param ci_level Confidence level of the error bars and tiles, a number
#'   between `0` and `1`. Default `0.95`.
#' @param min_n Smallest number of items needed to compute a correlation,
#'   a whole number. Iterations with fewer items are left out of the
#'   average; a group where this holds for every iteration has no point.
#'   Default `3`.
#' @param tile_fill Color of the tiles. Default `"grey"`.
#' @param tile_alpha Opacity of the tiles, from `0` (invisible) to `1`
#'   (solid). Default `0.4`.
#' @param tile_width Width of the tiles. Default `0.7`.
#' @param y_limits Lowest and highest value of the y axis, as a vector of
#'   two numbers. Default `c(-1, 1)`.
#' @param y_breaks Values at which the y axis is labelled, as a numeric
#'   vector. Default `NULL` labels every `0.2` from `-1` to `1`.
#' @param y_label Title of the y axis, as a string. Default
#'   `"Correlation with criterion"`.
#' @param point_size Size of the points. Default `4`.
#' @param errorbar_width Width of the small caps at the ends of the error
#'   bars. Default `0.5`.
#' @param errorbar_linewidth Line width of the error bars. Default `0.8`.
#' @param text_size Base font size. Default `18`.
#' @param legend_position Where the legend goes: `"bottom"` (default),
#'   `"top"`, `"left"`, `"right"` or `"none"`.
#'
#' @return A ggplot object. Print it to show the plot, or add ggplot2
#'   layers and themes with `+`.
#' @export
#'
#' @examples
#' \dontrun{
#'   # joined: a result of join_criterion(), see compute_correlations()
#'   plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#'
#'   # One point per model, one panel per style
#'   plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                     group_by = c("model", "style"))
#' }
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
    y_label            = "Correlation with criterion",
    point_size         = 4,
    errorbar_width     = 0.5,
    errorbar_linewidth = 0.8,
    text_size          = 18,
    legend_position    = "bottom"
) {
  # Auto-pick criterion column when none specified
  criterion_col <- ._resolve_criterion_col(sim_result, criterion_col)

  # Check whether input is valid
  group_by <- ._resolve_item_alias(group_by, sim_result)
  facet_by <- ._resolve_item_alias(facet_by, sim_result)
  color_by <- ._resolve_item_alias(color_by, sim_result)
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
#' Plot the distribution of ratings
#'
#' @description
#' This plot answers which ratings a model gives and how often. It shows
#' how the values of one answer column are spread, as a histogram (bars
#' counting how often each range of values occurs) or as a smoothed
#' density curve.
#'
#' Use it to check the answers before analysing them, e.g. whether a model
#' uses the whole rating scale or always gives the same rating.
#'
#' @param sim_result A `sim_result` object returned by [llm_simulation()].
#' @param value_col Name of the column to plot, as a string. Usually a
#'   field of your `response_schema`. Default `"rating"`.
#' @param facet_by Name of a column that splits the plot into one panel
#'   per value, as a string, e.g. `"model"`. Default `NULL` (one panel).
#' @param geom Kind of plot: `"histogram"` (default) or `"density"`.
#' @param bin_width Width of the histogram bars in rating units, e.g. `1`
#'   for one bar per point of a 1-5 scale. Only used for histograms.
#'   Default `NULL` lets ggplot2 choose.
#' @param ... Further arguments passed to [ggplot2::geom_histogram()] or
#'   [ggplot2::geom_density()], e.g. `fill = "steelblue"`.
#'
#' @return A ggplot object. Print it to show the plot, or add ggplot2
#'   layers and themes with `+`.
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

  facet_by <- ._resolve_item_alias(facet_by, data)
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
#' Plot theme of llmsim
#'
#' The ggplot2 theme (the look of axes, background and text) that all plot
#' functions of this package use. It is [ggplot2::theme_minimal()]. Add it
#' to your own ggplot2 plots so they match the package plots.
#'
#' @return A ggplot2 theme object.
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
