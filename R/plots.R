#' Build a manual color scale for plot functions
#'
#' Internal helper that builds the color scale of
#' [plot_boot_correlations()] and [plot_correlations()].
#'
#' @param n_colors Integer number of distinct color categories.
#' @param colors Character vector of colors. If a single unnamed string it is
#'   recycled across all categories. If `NULL`, an hcl palette is generated.
#'   A named vector is matched to the values by name.
#' @param is_fill Logical. If `TRUE`, returns a fill scale instead of a color
#'   scale.
#' @param group_values Optional character vector of the values that get a
#'   color; used to warn when named `colors` leave some of them out (they
#'   would be drawn in gray).
#'
#' @return A `ggplot2::scale_color_manual` or `scale_fill_manual` object.
#'
#' @noRd
._build_color_scale <- function(n_colors, colors = NULL, is_fill = FALSE,
                                group_values = NULL) {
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

  # Named colors are matched by value, so their number may differ; values
  # without a color would silently be drawn in gray
  if (!is.null(names(colors)) && !is.null(group_values)) {
    uncolored <- setdiff(group_values, names(colors))
    if (length(uncolored) > 0) {
      warning("No color given for: ", paste(uncolored, collapse = ", "),
              ". These are drawn in gray.", call. = FALSE)
    }
  }
  if (!is.null(colors) && length(colors) > 1 && is.null(names(colors))) {
    if (length(colors) < n_colors) {
      stop(length(colors), " colors given for ", n_colors, " groups (",
           paste(group_values, collapse = ", "), "). Give one color per group, ",
           "a single color for all, or colors named by group.", call. = FALSE)
    }
    if (length(colors) > n_colors) {
      warning(length(colors), " colors given for ", n_colors, " groups; the last ",
              length(colors) - n_colors, " are not used.", call. = FALSE)
    }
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
#' @noRd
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
#' computed. Run [join_criterion()] first, or pass a table you already
#' computed with [boot_correlations()] as `boot_correlations_result`.
#'
#' @details
#' **What the plot shows.** Each point is the mean correlation over the
#' repetitions of the resampling (column `correlation` of
#' [boot_correlations()]). The error bars run from `boot_ci_lower` to
#' `boot_ci_upper`: the percentile bootstrap interval in which the point's
#' value would typically fall in a study with that many iterations per
#' item. They are not a confidence interval of the point. By default
#' (`group_by = NULL`), every combination of model and varied settings gets
#' its own line. Columns of the result that you leave out of `group_by`
#' (e.g. a factor of your design) are averaged over, so they never produce
#' extra lines; the interval then belongs to that average and is narrower
#' than for each condition alone (see [boot_correlations()]).
#'
#' **Colors, lines and panels.** `color_by` sets the line color and
#' `facet_by` splits the plot into panels. A `group_by` column that is
#' neither `color_by` nor in `facet_by` gives separate lines in the same
#' color. By default the first `group_by` column (the model) sets the
#' color and the others make the panels: one column gives panels in rows,
#' two a grid (first column in rows, second in columns), three or more
#' panels in rows, each titled with all its values. A plot with more than
#' 30 panels gives a warning; average over a column by leaving it out of
#' `group_by`, plot part of the data (see the advanced-features vignette),
#' or set `color_by` to a factor.
#'
#' **x axis.** `x_scale` decides how the numbers of iterations are spaced:
#' * `"linear"` (default): at their actual values, so 20 is twice as far
#'   from 0 as 10.
#' * `"log2"` or `"log10"`: on a logarithmic scale, which spreads out small
#'   numbers. Both give the same spacing; `"log2"` reads best for doubling
#'   steps (1, 2, 4, 8, ...), `"log10"` for steps like 1, 10, 100.
#' * `"categorical"`: evenly spaced, one position per value, in increasing
#'   order.
#'
#' The axis is labeled exactly at the `n_iter` values used.
#'
#' **Overlapping lines.** Lines with similar values would hide each other's
#' points and error bars, so they are shifted slightly sideways
#' (`dodge_width`). The shift is only for readability; the values do not
#' change. It is measured in the smallest distance between two x positions,
#' so with very uneven steps on a linear axis (e.g. `n_iter = c(1, 2, 100)`)
#' it is small; `x_scale = "log10"` or `"categorical"` suits such steps.
#'
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added. Not needed if
#'   you supply `boot_correlations_result`.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string, e.g. `"rating"`. Not used with `boot_correlations_result`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`. Default `NULL` uses the first column
#'   added by [join_criterion()] and tells you which one in a message. Not
#'   used with `boot_correlations_result`.
#' @param group_by Names of the columns to draw separate lines for, as a
#'   character vector. Default `NULL`: `model` plus every setting that was
#'   varied, i.e. the factors of your design and `system_prompt` where they
#'   have more than one value in the data (`temperature` only where it differs,
#'   e.g. between the runs of a combined result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). See Details for how they map
#'   to colors and panels, e.g. `c("model", "style")` gives one colored line
#'   per model and one panel per style; `"model"` averages over all other
#'   settings. With `boot_correlations_result`, the default is the grouping of
#'   the table (all its columns except the output columns such as `n_iter` and
#'   `correlation`); a `group_by` you give must be that of the
#'   [boot_correlations()] call. `"item"` (the column `item_id`) is accepted
#'   but not useful here, because each correlation is computed across the
#'   items.
#' @param facet_by Names of `group_by` columns that split the plot into
#'   panels, e.g. `"style"` (see Details for the layout). Default `NULL`
#'   uses all `group_by` columns except `color_by`.
#'   Use `character(0)` for a single panel.
#' @param color_by Name of the `group_by` column that sets the line color,
#'   as a string. Default `NULL` uses the first `group_by` column.
#' @param n_iter The numbers of iterations per item to show on the x axis,
#'   as a vector of whole numbers, e.g. `c(1, 2, 5, 10, 20)`. Default
#'   `NULL`: the steps 1, 2, 5, 10, 20, 50, ... up to the number of
#'   iterations you collected per item, plus that number itself. Values
#'   larger than the number of iterations you collected are left out with
#'   a warning. Not used with `boot_correlations_result`.
#' @param repetitions How often the random drawing is repeated for each
#'   `n_iter` value, a whole number. Default `100`. Not used with
#'   `boot_correlations_result`.
#' @param seed A whole number that fixes the random draws, so the plot
#'   comes out the same each time. Default `NULL`. Not
#'   used with `boot_correlations_result`.
#' @param ci_level Share of the per-repetition correlations covered by the
#'   error bars, a number between `0` and `1`. Default `0.95`. Not used
#'   with `boot_correlations_result`.
#' @param min_n Smallest number of items needed to compute a correlation,
#'   a whole number (see [boot_correlations()]). Default `3`. Not used with
#'   `boot_correlations_result`.
#' @param boot_correlations_result Optional table returned by [boot_correlations()].
#'   The plot then shows exactly these numbers and nothing is recomputed,
#'   so a table you printed and the plot always agree. Arguments that only
#'   matter for the computation (`llm_col`, `criterion_col`, `n_iter`,
#'   `repetitions`, `seed`, `ci_level`, `min_n`) are then ignored, with a
#'   warning if you give them. Default `NULL` (compute the values here).
#' @param x_scale How the x axis is spaced: `"linear"` (default), `"log2"`,
#'   `"log10"` or `"categorical"` (see Details).
#' @param x_label Title of the x axis, as a string. Default `NULL` gives
#'   `"Number of iterations averaged"`, with `" (log scale)"` added for the
#'   logarithmic scales.
#' @param dodge_width How far lines are shifted sideways so that they do
#'   not hide each other, as a share of the smallest distance between two
#'   neighboring x positions: a number between `0` and `1`. Default
#'   `0.25`; `0` switches the shift off.
#' @param colors Colors of the lines, as a character vector with one color
#'   per value of `color_by`, e.g. `c("darkblue", "orange")`, in the order
#'   of the values (the order of the factor levels, or alphabetical for
#'   text). A named vector assigns colors by value instead, e.g.
#'   `c("llama3.1:8b" = "orange", "gemma3:4b" = "purple")`. A single color
#'   is used for all lines. Default `NULL` picks evenly spaced hues.
#' @param y_limits Lowest and highest value of the y axis, as a vector of
#'   two numbers. Default `c(-1, 1)`. Values outside this range are cut
#'   off at the edge of the plot, not removed: an error bar that reaches
#'   past a limit is drawn up to the edge.
#' @param y_breaks Values at which the y axis is labeled, as a numeric
#'   vector. Default `NULL` labels every `0.2` from `-1` to `1`.
#' @param y_label Title of the y axis, as a string. Default
#'   `"Correlation with criterion"`.
#' @param line_width Width of the lines. Default `1`.
#' @param point_size Size of the points. Default `3`.
#' @param errorbar_width Width of the small caps at the ends of the error
#'   bars, as a share of the length of the x axis, so they look the same on
#'   every `x_scale`. Default `0.1` (10 percent of the axis). The caps are
#'   at most 90 percent of the smallest distance between two neighboring x
#'   positions wide, so they never reach a neighboring position.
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
#' joined <- join_criterion(example_sim, example_criterion,
#'                          key_col = "item_text", add_cols = "gold_rating")
#'
#' # One line per model and one panel per level of `example` (the default;
#' # few repetitions to keep the example fast)
#' plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                        n_iter = c(1, 2, 5, 10, 20), repetitions = 20)
#'
#' # One line per model, averaged over the levels of `example`; logarithmic x axis
#' plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                        group_by = "model", x_scale = "log2",
#'                        n_iter = c(1, 2, 4, 8, 16), repetitions = 20)
#'
#' # Plot a table computed before, so table and plot show the same numbers
#' tab <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                          n_iter = c(1, 5, 20), repetitions = 20)
#' plot_boot_correlations(boot_correlations_result = tab)
#'
plot_boot_correlations <- function(
    sim_result         = NULL,
    llm_col            = NULL,
    criterion_col      = NULL,
    group_by           = NULL,
    n_iter             = NULL,
    repetitions        = 100,
    seed               = NULL,
    ci_level           = 0.95,
    x_scale            = c("linear", "log2", "log10", "categorical"),
    facet_by           = NULL,
    color_by           = NULL,
    min_n              = 3,
    boot_correlations_result        = NULL,
    x_label            = NULL,
    dodge_width        = 0.25,
    colors             = NULL,
    y_limits           = c(-1, 1),
    y_breaks           = NULL,
    y_label            = "Correlation with criterion",
    line_width         = 1,
    point_size         = 3,
    errorbar_width     = 0.1,
    errorbar_linewidth = 0.6,
    text_size          = 18,
    legend_position    = "bottom"
) {
  x_scale <- match.arg(x_scale)
  checkmate::assertNumber(dodge_width, lower = 0, upper = 1)
  checkmate::assertNumber(errorbar_width, lower = 0)
  checkmate::assertString(x_label, null.ok = TRUE)

  if (!is.null(boot_correlations_result)) {
    ._warn_ignored_settings(c(llm_col = !missing(llm_col), criterion_col = !missing(criterion_col),
                              n_iter = !missing(n_iter), repetitions = !missing(repetitions),
                              seed = !missing(seed), ci_level = !missing(ci_level),
                              min_n = !missing(min_n)))
    input <- ._check_boot_correlations_table(boot_correlations_result, group_by,
                                             group_by_given = !is.null(group_by))
  } else {
    input <- ._boot_correlations_for_plot(sim_result, llm_col, criterion_col, group_by,
                                          n_iter, repetitions, ci_level, seed, min_n)
  }
  agg_df <- input$table
  group_by <- input$group_by

  # Colors, panels and lines
  color_by <- ._resolve_item_alias(color_by, agg_df)
  if (is.null(color_by)) color_by <- group_by[1]
  checkmate::assertString(color_by)
  ._check_color_by(color_by, group_by)
  facet_by <- ._resolve_item_alias(facet_by, agg_df)
  if (is.null(facet_by)) facet_by <- setdiff(group_by, color_by)
  ._check_facet_by(facet_by, group_by)
  ._warn_many_panels(agg_df, facet_by)
  agg_df[[color_by]] <- ._as_groups(agg_df[[color_by]])
  agg_df$.line <- ._line_groups(agg_df, setdiff(group_by, facet_by))

  x_axis <- ._iteration_x_axis(agg_df$n_iter, x_scale, x_label, dodge_width, errorbar_width)
  agg_df$n_iter <- x_axis$values

  ggplot2::ggplot(
    agg_df,
    ggplot2::aes(
      x     = .data$n_iter,
      y     = .data$correlation,
      col   = .data[[color_by]],
      group = .data$.line
    )
  ) +
    theme_simulation() +
    ggplot2::geom_line(linewidth = line_width, position = x_axis$dodge) +
    ggplot2::geom_point(size = point_size, position = x_axis$dodge) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data$boot_ci_lower, ymax = .data$boot_ci_upper),
      width     = x_axis$cap_width,
      linewidth = errorbar_linewidth,
      position  = x_axis$dodge
    ) +
    ._correlation_y_scale(y_label, y_limits, y_breaks) +
    x_axis$scale +
    ._facet_layer(facet_by) +
    ._color_scale_for(agg_df, color_by, colors) +
    ggplot2::theme(
      legend.position  = legend_position,
      axis.text.x      = ggplot2::element_text(angle = 45, hjust = 1),
      text             = ggplot2::element_text(size = text_size)
    )
}

#' Warn about settings that a precomputed table makes pointless
#'
#' With `boot_correlations_result`, [plot_boot_correlations()] plots the
#' table as it is; settings of the computation change nothing.
#'
#' @param given Named logical vector: which of these arguments were given.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_ignored_settings <- function(given) {
  if (any(given)) {
    warning("With boot_correlations_result, the values are not recomputed, so these ",
            "arguments are ignored: ", paste(names(given)[given], collapse = ", "),
            ". The plot shows the table as it is; to change these settings, ",
            "set them in the boot_correlations() call that made the table.",
            call. = FALSE)
  }
  invisible(NULL)
}

#' Check a table of boot_correlations() given to the plot
#'
#' Without a `group_by` of the user, the table's own grouping is used:
#' every column that is not an output column of [boot_correlations()].
#' Errors name the table's grouping when `group_by` does not fit it.
#'
#' @param table The `boot_correlations_result` argument.
#' @param group_by The `group_by` argument.
#' @param group_by_given Whether the user gave `group_by`.
#'
#' @return A list with `table` (a data frame) and `group_by`.
#'
#' @noRd
._check_boot_correlations_table <- function(table, group_by, group_by_given) {
  checkmate::assertDataFrame(table)
  table <- as.data.frame(table)
  table_groups <- setdiff(names(table),
                          c("n_iter", "correlation", "se", "ci_lower", "ci_upper",
                            "boot_ci_lower", "boot_ci_upper", "n"))
  if (!group_by_given && length(table_groups) > 0) group_by <- table_groups
  group_by <- ._resolve_item_alias(group_by, table)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)
  required <- c("n_iter", "correlation", "boot_ci_lower", "boot_ci_upper", group_by)
  ._check_columns(required, table, "boot_correlations_result", where = "the table",
                  hint = paste("Pass a table returned by boot_correlations() and use",
                               "the group_by of that call."))
  if (anyDuplicated(table[, c(group_by, "n_iter"), drop = FALSE])) {
    stop("boot_correlations_result has several rows per group_by combination and n_iter: ",
         "the table is grouped by ", paste(table_groups, collapse = ", "),
         ". Use group_by = c(\"", paste(table_groups, collapse = "\", \""),
         "\"), or leave out group_by to use the grouping of the table.",
         call. = FALSE)
  }
  list(table = table, group_by = group_by)
}

#' Compute the table of plot_boot_correlations() from a result
#'
#' Checks the input and calls [boot_correlations()]. Without
#' `criterion_col`, the first criterion column is used (with a message).
#'
#' @inheritParams plot_boot_correlations
#'
#' @return A list with `table` and `group_by`.
#'
#' @noRd
._boot_correlations_for_plot <- function(sim_result, llm_col, criterion_col, group_by,
                                         n_iter, repetitions, ci_level, seed, min_n) {
  if (is.null(sim_result)) {
    stop("Supply sim_result (a result of join_criterion()) or boot_correlations_result ",
         "(a table of boot_correlations()).", call. = FALSE)
  }
  if (is.null(llm_col)) {
    stop("Set llm_col, the column with the model's answers (e.g. llm_col = \"rating\"), ",
         "or pass boot_correlations_result.", call. = FALSE)
  }
  criterion_col <- ._resolve_criterion_col(sim_result, criterion_col)
  group_by <- ._resolve_group_by(group_by, sim_result)
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  table <- boot_correlations(
    sim_result = sim_result,
    llm_col = llm_col,
    criterion_col = criterion_col,
    group_by = group_by,
    n_iter = n_iter,
    repetitions = repetitions,
    ci_level = ci_level,
    seed = seed,
    min_n = min_n
  )
  list(table = table, group_by = group_by)
}

#' Check that color_by is one of the group_by columns
#'
#' The plotted tables only contain the `group_by` columns.
#'
#' @param color_by,group_by Column names.
#'
#' @return `invisible(NULL)`; an error otherwise.
#'
#' @noRd
._check_color_by <- function(color_by, group_by) {
  if (!color_by %in% group_by) {
    stop("color_by must be one of the group_by columns, got: ", color_by, call. = FALSE)
  }
  invisible(NULL)
}

#' Check that facet_by holds only group_by columns
#'
#' @param facet_by,group_by Column names.
#'
#' @return `invisible(NULL)`; an error otherwise.
#'
#' @noRd
._check_facet_by <- function(facet_by, group_by) {
  checkmate::assertCharacter(facet_by, unique = TRUE, any.missing = FALSE)
  not_grouped <- setdiff(facet_by, group_by)
  if (length(not_grouped) > 0) {
    stop("facet_by columns must be part of group_by: ",
         paste(not_grouped, collapse = ", "), call. = FALSE)
  }
  invisible(NULL)
}

#' Warn when a plot would get very many panels
#'
#' @param df The plotted table.
#' @param facet_by The panel columns.
#' @param max_panels Number of panels above which to warn.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_many_panels <- function(df, facet_by, max_panels = 30) {
  if (length(facet_by) == 0) return(invisible(NULL))
  n_panels <- nrow(unique(df[, facet_by, drop = FALSE]))
  if (n_panels > max_panels) {
    warning("The plot has ", n_panels, " panels (one per combination of ",
            paste(facet_by, collapse = ", "), "). To get fewer, average over a ",
            "column by leaving it out of group_by, plot part of the data, or ",
            "put a column on the color with color_by.", call. = FALSE)
  }
  invisible(NULL)
}

#' Line of each row in a plot: one line per combination of the line columns
#'
#' @param df The plotted table.
#' @param line_cols The `group_by` columns not used for panels.
#'
#' @return A factor; a single level `"all"` when every group has its own
#'   panel. `NA` in a line column is a value of its own, so rows with `NA`
#'   are not all drawn as one line.
#'
#' @noRd
._line_groups <- function(df, line_cols) {
  if (length(line_cols) == 0) {
    factor("all")
  } else {
    cols <- lapply(df[line_cols], function(x) addNA(factor(x), ifany = TRUE))
    interaction(cols, drop = TRUE, lex.order = TRUE)
  }
}

#' A column as groups for colors or the x axis of a plot
#'
#' Colors and the x axis of the correlation plots show groups, one color or
#' one position per value. A numeric column such as `item_id` or
#' `temperature` would otherwise be treated as continuous by ggplot2: it
#' fails on the discrete color scale, and on the x axis the tiles and error
#' bars, whose widths are given in groups, overlap. Numbers and logical
#' values become a factor with their values in increasing order; text and
#' factors keep their values. A missing value becomes the group `"NA"`
#' (last), so it gets a color and a position like any other group and can
#' be given a color by name (`colors = c(..., "NA" = "gray")`).
#'
#' @param x The column, e.g. the `color_by` column.
#'
#' @return `x`, as a factor if it was numeric or logical, with `NA` as
#'   `"NA"`.
#'
#' @noRd
._as_groups <- function(x) {
  if (is.numeric(x) || is.logical(x)) x <- factor(x)
  if (!anyNA(x)) return(x)
  text <- as.character(x)
  text[is.na(text)] <- "NA"
  if (is.factor(x)) factor(text, levels = unique(c(levels(x), "NA"))) else text
}

#' Color scale for the values of color_by in a table
#'
#' @param df The plotted table.
#' @param color_by Column that sets the color.
#' @param colors The `colors` argument of the plot.
#'
#' @return A ggplot2 color scale (see `._build_color_scale()`).
#'
#' @noRd
._color_scale_for <- function(df, color_by, colors) {
  values <- unique(as.character(df[[color_by]]))
  ._build_color_scale(length(values), colors, group_values = values)
}

#' y scale of the correlation plots
#'
#' Values outside `y_limits` are kept and cut off at the panel edge, so an
#' error bar or tile that reaches past a limit is still drawn. Without
#' `y_breaks`, the axis is labeled every 0.2 from -1 to 1.
#'
#' @param y_label,y_limits,y_breaks The arguments of the plot.
#'
#' @return A ggplot2 scale.
#'
#' @noRd
._correlation_y_scale <- function(y_label, y_limits, y_breaks) {
  ggplot2::scale_y_continuous(
    name   = y_label,
    limits = y_limits,
    oob    = scales::oob_keep,
    breaks = if (is.null(y_breaks)) seq(-1, 1, by = 0.2) else y_breaks,
    labels = scales::number_format(accuracy = 0.01),
    expand = ggplot2::expansion()
  )
}

#' x axis of plot_boot_correlations()
#'
#' The numbers of iterations on a linear, logarithmic or categorical axis.
#' Positions are measured in the units the plot is drawn in: the sideways
#' shift of lines is a share of the smallest gap between positions, so
#' shifted lines never reach a neighboring position, and the error bar
#' caps are a share of the axis length (at most 90 percent of the smallest
#' gap), so they look equally wide on every scale.
#'
#' @param n_iter The `n_iter` column of the table.
#' @inheritParams plot_boot_correlations
#'
#' @return A list with `values` (the column to plot: a factor for the
#'   categorical axis), `scale`, `dodge` (the sideways shift) and
#'   `cap_width`.
#'
#' @noRd
._iteration_x_axis <- function(n_iter, x_scale, x_label, dodge_width, errorbar_width) {
  iter_values <- sort(unique(n_iter))
  positions <- switch(x_scale,
                      linear      = iter_values,
                      log2        = log2(iter_values),
                      log10       = log10(iter_values),
                      categorical = seq_along(iter_values))
  gaps <- diff(positions)
  unit <- if (length(gaps) > 0) min(gaps) else 1
  axis_length <- if (length(positions) > 1) diff(range(positions)) else 1
  if (is.null(x_label)) {
    x_label <- paste0("Number of iterations averaged",
                      if (x_scale %in% c("log2", "log10")) " (log scale)")
  }
  if (x_scale == "categorical") {
    values <- factor(n_iter, levels = iter_values)
    scale <- ggplot2::scale_x_discrete(name = x_label)
  } else {
    values <- n_iter
    scale <- ggplot2::scale_x_continuous(
      name = x_label,
      breaks = iter_values,
      transform = if (x_scale == "linear") "identity" else x_scale
    )
  }
  list(values = values, scale = scale,
       dodge = ggplot2::position_dodge(width = dodge_width * unit),
       cap_width = min(errorbar_width * axis_length, 0.9 * unit))
}

#' Panel layer for the facet columns
#'
#' One column: panels wrapped into rows. Two columns: a grid, the first
#' column in rows, the second in columns. Three or more: a grid would
#' repeat the labels of the outer column in every row, so the panels are
#' wrapped instead, each titled with all its values on one line
#' ("a: 1, b: 2, c: 3").
#'
#' @param facet_by Character vector of column names (possibly empty).
#' @param labeller ggplot2 labeller for the panel titles. Default
#'   [ggplot2::label_both()] ("column: value").
#'
#' @return A ggplot2 facet layer, or `NULL` for a single panel.
#'
#' @noRd
._facet_layer <- function(facet_by, labeller = ggplot2::label_both) {
  if (length(facet_by) > 2) {
    ggplot2::facet_wrap(
      facet_by,
      # "column: value" of each column, joined into one title line
      labeller = function(labels) list(do.call(paste, c(labeller(labels), sep = ", ")))
    )
  } else if (length(facet_by) == 2) {
    ggplot2::facet_grid(
      rows     = ggplot2::vars(.data[[facet_by[1]]]),
      cols     = ggplot2::vars(.data[[facet_by[2]]]),
      labeller = labeller
    )
  } else if (length(facet_by) == 1) {
    ggplot2::facet_wrap(
      ggplot2::vars(.data[[facet_by[1]]]),
      labeller = labeller
    )
  } else {
    NULL
  }
}

#' Plot correlations with the criterion
#'
#' @description
#' This plot answers how closely the ratings of each model agree with the
#' criterion. It shows the average correlation of single iterations with
#' the criterion for each model (or other group), together with two kinds
#' of uncertainty.
#'
#' The values come from [evaluate_correlations()]; see there for how they
#' are computed. Run [join_criterion()] first.
#'
#' @details
#' **What the plot shows.**
#' * Each point is the average correlation (column `correlation` of
#'   [evaluate_correlations()]).
#' * The error bar around a point shows how precisely this average is
#'   estimated: its confidence interval based on the standard error (columns
#'   `ci_lower` to `ci_upper`). It gets narrower with more iterations.
#' * The gray tile behind a point shows the average confidence interval
#'   of a single correlation (columns `avg_ci_lower` to `avg_ci_upper`). It
#'   shows how uncertain the correlation of one iteration is, mainly
#'   because of the limited number of items.
#' * Horizontal lines mark a correlation of `0` and `1`.
#'
#' **Axes, colors and panels.** The first `group_by` column is on the x
#' axis; by default (`group_by = NULL`) that is the model, and every
#' further setting that was varied makes the panels. `color_by` sets the
#' point color. `facet_by` splits the plot into panels: one column gives
#' panels in rows, two a grid (first column in rows, second in columns),
#' three or more panels in rows, each titled with all its values. A plot
#' with more than 30 panels gives a warning; average over a column by
#' leaving it out of `group_by`, or plot part of the data. A `group_by`
#' column that is neither on the x axis nor in `facet_by` shows up as
#' several points at the same x position.
#'
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string, e.g. `"rating"`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`. Default `NULL` uses the first column
#'   added by [join_criterion()] and tells you which one in a message.
#' @param group_by Names of the columns to compute correlations for, as a
#'   character vector. You get one point per combination of their values. The
#'   first column is shown on the x axis. Default `NULL`: `model` plus every
#'   setting that was varied, i.e. the factors of your design and
#'   `system_prompt` where they have more than one value in the data
#'   (`temperature` only where it differs, e.g. between the runs of a combined
#'   result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). `"model"` averages over all other settings. `"item"` (the column
#'   `item_id`) is accepted but not useful here, because each correlation is
#'   computed across the items.
#' @param facet_by Names of `group_by` columns that split the plot into
#'   panels, e.g. `"style"` (see Details for the layout). The x axis column
#'   is ignored here. Default `NULL` uses all `group_by` columns except the
#'   first.
#' @param color_by Name of the column that sets the point color, as a
#'   string. Must be one of the `group_by` columns. Default `NULL`: `model`
#'   if it is in `group_by`, otherwise the first `group_by` column (e.g.
#'   with `group_by = "example"`, the correlations are averaged over the
#'   models and colored by `example`).
#' @param colors Colors of the points, as a character vector with one color
#'   per value of `color_by`, e.g. `c("darkblue", "orange")`, in the order
#'   of the values (the order of the factor levels, or alphabetical for
#'   text). A named vector assigns colors by value instead, e.g.
#'   `c("llama3.1:8b" = "orange", "gemma3:4b" = "purple")`. A single color
#'   is used for all points. Default `NULL` picks evenly spaced hues.
#' @param ci_level Confidence level of the error bars and tiles, a number
#'   between `0` and `1`. Default `0.95`.
#' @param min_n Smallest number of items needed to compute a correlation,
#'   a whole number of at least 3. Iterations with fewer items are left out of the
#'   average; a group where this holds for every iteration has no point.
#'   Default `3`.
#' @param tile_fill Color of the tiles. Default `"gray"`.
#' @param tile_alpha Opacity of the tiles, from `0` (invisible) to `1`
#'   (solid). Default `0.4`.
#' @param tile_width Width of the tiles. Default `0.7`.
#' @param y_limits Lowest and highest value of the y axis, as a vector of
#'   two numbers. Default `c(-1, 1)`. Values outside this range are cut
#'   off at the edge of the plot, not removed: an error bar that reaches
#'   past a limit is drawn up to the edge.
#' @param y_breaks Values at which the y axis is labeled, as a numeric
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
#' joined <- join_criterion(example_sim, example_criterion,
#'                          key_col = "item_text", add_cols = "gold_rating")
#'
#' # One point per model, one panel per level of `example` (the default)
#' plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#'
#' # One point per model, averaged over the levels of `example`
#' plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                   group_by = "model")
#'
plot_correlations <- function(
    sim_result,
    llm_col,
    criterion_col = NULL,
    group_by           = NULL,
    facet_by           = NULL,
    color_by           = NULL,
    colors             = NULL,
    ci_level           = 0.95,
    min_n              = 3,
    tile_fill          = "gray",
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
  criterion_col <- ._resolve_criterion_col(sim_result, criterion_col)
  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_group_by(group_by, sim_result)
  facet_by <- ._resolve_item_alias(facet_by, sim_result)
  color_by <- ._resolve_item_alias(color_by, sim_result)
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)

  # The first group_by column is the x axis; panels come from the others
  x_var <- group_by[1]
  if (is.null(facet_by)) facet_by <- setdiff(group_by, x_var)
  ._check_facet_by(facet_by, group_by)
  facet_by <- setdiff(facet_by, x_var)
  if (is.null(color_by)) color_by <- if ("model" %in% group_by) "model" else group_by[1]
  checkmate::assertString(color_by)
  ._check_color_by(color_by, group_by)

  cor_df <- evaluate_correlations(
    sim_result = sim_result,
    llm_col = llm_col,
    criterion_col = criterion_col,
    group_by = group_by,
    ci_level = ci_level,
    min_n = min_n
  )
  ._warn_many_panels(cor_df, facet_by)
  cor_df[[color_by]] <- ._as_groups(cor_df[[color_by]])
  # The x axis shows the groups side by side; a numeric column such as
  # temperature becomes categories, so that tiles and error bars, whose
  # widths are given in categories, do not overlap
  cor_df[[x_var]] <- ._as_groups(cor_df[[x_var]])

  ggplot2::ggplot(
    cor_df,
    ggplot2::aes(
      x   = .data[[x_var]],
      y   = correlation,
      col = .data[[color_by]]
    )
  ) +
    theme_simulation() +
    # Averaged interval of a single iteration's correlation
    ggplot2::geom_tile(
      data = cor_df,
      ggplot2::aes(
        x      = .data[[x_var]],
        y      = (avg_ci_lower + avg_ci_upper) / 2,
        height = avg_ci_upper - avg_ci_lower,
        width  = tile_width
      ),
      inherit.aes = FALSE,
      fill        = tile_fill,
      alpha       = tile_alpha
    ) +
    # Reference lines at 0 and 1
    ggplot2::geom_hline(yintercept = 0, linetype = "solid") +
    ggplot2::geom_hline(yintercept = 1, linetype = "solid") +
    ggplot2::geom_point(size = point_size) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = ci_lower, ymax = ci_upper),
      width     = errorbar_width,
      linewidth = errorbar_linewidth
    ) +
    ._correlation_y_scale(y_label, y_limits, y_breaks) +
    ._facet_layer(facet_by) +
    ._color_scale_for(cor_df, color_by, colors) +
    ggplot2::theme(
      legend.position  = legend_position,
      axis.text.x      = ggplot2::element_text(angle = 90, hjust = 1),
      text             = ggplot2::element_text(size = text_size)
    )
}

#' Plot the distribution of ratings
#'
#' @description
#' This plot answers which ratings a model gives and how often. It shows
#' how the values of one answer column are spread, as a histogram (bars
#' counting how often each range of values occurs) or as a smoothed
#' density curve.
#'
#' Use it to check the answers before analyzing them, e.g. whether a model
#' uses the whole rating scale or always gives the same rating.
#'
#' @param sim_result A `sim_result` object returned by [llm_simulation()].
#' @param llm_col Name of the column to plot, as a string. Usually a
#'   field of your `response_schema`. Default `"rating"`. Missing values
#'   (`NA`, e.g. from failed calls or answers outside a `value_range`) are
#'   left out.
#' @param facet_by Names of the columns that split the plot into panels,
#'   as a character vector, e.g. `"model"` (one panel per model) or
#'   `c("model", "example")` (a grid: models in rows, levels of `example`
#'   in columns). With three or more columns, the panels are arranged in
#'   rows, each titled with all its values. Default `NULL` (one panel).
#' @param geom Kind of plot: `"histogram"` (default) or `"density"`.
#' @param bin_width Width of the histogram bars in rating units, e.g. `1`
#'   for one bar per point of a 1-5 scale. Only used for histograms.
#'   Default `NULL`: one bar per whole number for fields declared with
#'   `ellmer::type_integer()`, otherwise ggplot2 chooses.
#' @param x_limits The range of the x axis. Three options:
#'   * `"value_range"` (default): the `value_range` of the run (see
#'     [llm_simulation()] and [apply_value_range()]), so that the plot
#'     shows the whole scale, also values no model gave. A message says
#'     which range is used. Without a recorded range, ggplot2 chooses.
#'   * two numbers, e.g. `c(1, 9)`: this range. Values outside it are not
#'     shown.
#'   * `NULL`: ggplot2 chooses the range from the data.
#'
#'   For fields declared with `ellmer::type_integer()`, the axis is widened
#'   by half a unit on both sides, so that the bars at the ends are shown
#'   in full, and the axis labels are whole numbers.
#' @param ... Further arguments passed to [ggplot2::geom_histogram()] or
#'   [ggplot2::geom_density()], e.g. `fill = "steelblue"`.
#'
#' @return A ggplot object. Print it to show the plot, or add ggplot2
#'   layers and themes with `+`.
#'
#' @export
#'
#' @examples
#' plot_distribution(example_sim)
#' plot_distribution(example_sim, facet_by = "model", bin_width = 1)
#'
#' # A grid of panels: models in rows, levels of `example` in columns
#' plot_distribution(example_sim, facet_by = c("model", "example"), bin_width = 1)
#'
#' # The x axis from the data instead of the value range
#' plot_distribution(example_sim, x_limits = NULL)
#'
plot_distribution <- function(sim_result,
                              llm_col = "rating",
                              facet_by = NULL,
                              geom = "histogram",
                              bin_width = NULL,
                              x_limits = "value_range",
                              ...) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(llm_col, len = 1)
  checkmate::assertChoice(geom, c("histogram", "density"))
  if (!is.null(x_limits) && !identical(x_limits, "value_range")) {
    if (!is.numeric(x_limits) || length(x_limits) != 2 || anyNA(x_limits) ||
        any(!is.finite(x_limits)) || x_limits[1] >= x_limits[2]) {
      stop("x_limits must be \"value_range\", NULL, or two numbers c(min, max) ",
           "with min < max.", call. = FALSE)
    }
  }

  data <- sim_result[["data"]]

  ._check_columns(llm_col, data, "llm_col")
  if (!is.numeric(data[[llm_col]])) {
    stop("llm_col '", llm_col, "' must hold numbers to plot their distribution, ",
         "but it is of type ", class(data[[llm_col]])[1], ". For text answers, ",
         "count them instead, e.g. with table().", call. = FALSE)
  }

  facet_by <- ._resolve_item_alias(facet_by, data)
  checkmate::assertCharacter(facet_by, unique = TRUE,
                             any.missing = FALSE, null.ok = TRUE)
  ._check_columns(facet_by, data, "facet_by")

  # Rows without a value (failed or rejected answers) have nothing to show
  plot_data <- data[!is.na(data[[llm_col]]), c(llm_col, facet_by), drop = FALSE]
  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = .data[[llm_col]]))

  recorded <- ._recorded_value_range(sim_result, llm_col)
  is_int <- recorded$integer

  # x range: the recorded value range, the given numbers, or none. An open
  # end of a recorded range is filled with the data range.
  limits <- NULL
  if (identical(x_limits, "value_range")) {
    rng <- recorded$range
    if (!all(is.na(rng))) {
      message("plot_distribution(): x axis covers the value range of ", llm_col,
              " (", ._range_label(rng), "). Use x_limits = NULL to let ggplot2 ",
              "choose, or x_limits = c(min, max).")
      vals <- plot_data[[llm_col]]
      if (is.na(rng[1])) rng[1] <- if (length(vals)) min(vals) else rng[2] - 1
      if (is.na(rng[2])) rng[2] <- if (length(vals)) max(vals) else rng[1] + 1
      limits <- rng
    }
  } else if (!is.null(x_limits)) {
    limits <- as.numeric(x_limits)
  }
  if (is.null(bin_width) && is_int && geom == "histogram") bin_width <- 1

  if (geom == "histogram") {
    p <- p + ggplot2::geom_histogram(binwidth = bin_width, ...)
  } else if (geom == "density") {
    p <- p + ggplot2::geom_density(...)
  }

  if (is_int) {
    p <- p + ggplot2::scale_x_continuous(breaks = ._integer_breaks)
  }
  if (!is.null(limits)) {
    # coord_cartesian() zooms without dropping bars that reach past a limit
    p <- p + if (is_int) {
      ggplot2::coord_cartesian(xlim = limits + c(-0.5, 0.5), expand = FALSE)
    } else {
      ggplot2::coord_cartesian(xlim = limits)
    }
  }

  if (length(facet_by) > 0) {
    p <- p + ._facet_layer(facet_by, labeller = ggplot2::label_value)
  }

  p + theme_simulation()
}

#' Axis breaks at whole numbers
#'
#' Every whole number for short ranges (up to 12 units), otherwise the
#' usual breaks of ggplot2 that are whole numbers.
#'
#' @param limits The axis range, `c(min, max)`.
#'
#' @return A numeric vector of breaks.
#'
#' @noRd
._integer_breaks <- function(limits) {
  if (any(!is.finite(limits))) return(numeric())
  if (diff(limits) <= 12) {
    return(seq(ceiling(limits[1]), floor(limits[2])))
  }
  b <- scales::breaks_extended()(limits)
  b[b == round(b)]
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
