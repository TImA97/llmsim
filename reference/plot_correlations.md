# Plot correlations with the criterion

This plot answers how closely the ratings of each model agree with the
criterion. It shows the average correlation of single iterations with
the criterion for each model (or other group), together with two kinds
of uncertainty.

The values come from
[`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md);
see there for how they are computed. Run
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
first.

## Usage

``` r
plot_correlations(
  sim_result,
  llm_col,
  criterion_col = NULL,
  group_by = NULL,
  facet_by = NULL,
  color_by = NULL,
  colors = NULL,
  ci_level = 0.95,
  min_n = 3,
  tile_fill = "gray",
  tile_alpha = 0.4,
  tile_width = 0.7,
  y_limits = c(-1, 1),
  y_breaks = NULL,
  y_label = "Correlation with criterion",
  point_size = 4,
  errorbar_width = 0.5,
  errorbar_linewidth = 0.8,
  text_size = 18,
  legend_position = "bottom"
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md),
  i.e. a simulation result with criterion columns added.

- llm_col:

  Name of the column that holds the model's ratings, as a string, e.g.
  `"rating"`.

- criterion_col:

  Name of the criterion column to compare with, as a string, e.g.
  `"gold_rating"`. Default `NULL` uses the first column added by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
  and tells you which one in a message.

- group_by:

  Names of the columns to compute correlations for, as a character
  vector. You get one point per combination of their values. The first
  column is shown on the x axis. Default `NULL`: `model` plus every
  setting that was varied, i.e. the factors of your design and
  `system_prompt` where they have more than one value in the data
  (`temperature` only where it differs, e.g. between the runs of a
  combined result; `simulation_id` where the runs differ in other
  settings, such as the prompt). `"model"` averages over all other
  settings. `"item"` (the column `item_id`) is accepted but not useful
  here, because each correlation is computed across the items.

- facet_by:

  Names of `group_by` columns that split the plot into panels, e.g.
  `"style"` (see Details for the layout). The x axis column is ignored
  here. Default `NULL` uses all `group_by` columns except the first.

- color_by:

  Name of the column that sets the point color, as a string. Must be one
  of the `group_by` columns. Default `NULL`: `model` if it is in
  `group_by`, otherwise the first `group_by` column (e.g. with
  `group_by = "example"`, the correlations are averaged over the models
  and colored by `example`).

- colors:

  Colors of the points, as a character vector with one color per value
  of `color_by`, e.g. `c("darkblue", "orange")`, in the order of the
  values (the order of the factor levels, or alphabetical for text). A
  named vector assigns colors by value instead, e.g.
  `c("llama3.1:8b" = "orange", "gemma3:4b" = "purple")`. A single color
  is used for all points. Default `NULL` picks evenly spaced hues.

- ci_level:

  Confidence level of the error bars and tiles, a number between `0` and
  `1`. Default `0.95`.

- min_n:

  Smallest number of items needed to compute a correlation, a whole
  number of at least 3. Iterations with fewer items are left out of the
  average; a group where this holds for every iteration has no point.
  Default `3`.

- tile_fill:

  Color of the tiles. Default `"gray"`.

- tile_alpha:

  Opacity of the tiles, from `0` (invisible) to `1` (solid). Default
  `0.4`.

- tile_width:

  Width of the tiles. Default `0.7`.

- y_limits:

  Lowest and highest value of the y axis, as a vector of two numbers.
  Default `c(-1, 1)`. Values outside this range are cut off at the edge
  of the plot, not removed: an error bar that reaches past a limit is
  drawn up to the edge.

- y_breaks:

  Values at which the y axis is labeled, as a numeric vector. Default
  `NULL` labels every `0.2` from `-1` to `1`.

- y_label:

  Title of the y axis, as a string. Default
  `"Correlation with criterion"`.

- point_size:

  Size of the points. Default `4`.

- errorbar_width:

  Width of the small caps at the ends of the error bars. Default `0.5`.

- errorbar_linewidth:

  Line width of the error bars. Default `0.8`.

- text_size:

  Base font size. Default `18`.

- legend_position:

  Where the legend goes: `"bottom"` (default), `"top"`, `"left"`,
  `"right"` or `"none"`.

## Value

A ggplot object. Print it to show the plot, or add ggplot2 layers and
themes with `+`.

## Details

**What the plot shows.**

- Each point is the average correlation (column `correlation` of
  [`evaluate_correlations()`](https://tima97.github.io/llmsim/reference/evaluate_correlations.md)).

- The error bar around a point shows how precisely this average is
  estimated: its confidence interval based on the standard error
  (columns `ci_lower` to `ci_upper`). It gets narrower with more
  iterations.

- The gray tile behind a point shows the average confidence interval of
  a single correlation (columns `avg_ci_lower` to `avg_ci_upper`). It
  shows how uncertain the correlation of one iteration is, mainly
  because of the limited number of items.

- Horizontal lines mark a correlation of `0` and `1`.

**Axes, colors and panels.** The first `group_by` column is on the x
axis; by default (`group_by = NULL`) that is the model, and every
further setting that was varied makes the panels. `color_by` sets the
point color. `facet_by` splits the plot into panels: one column gives
panels in rows, two a grid (first column in rows, second in columns),
three or more panels in rows, each titled with all its values. A plot
with more than 30 panels gives a warning; average over a column by
leaving it out of `group_by`, or plot part of the data. A `group_by`
column that is neither on the x axis nor in `facet_by` shows up as
several points at the same x position.

## Examples

``` r
joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")

# One point per model, one panel per level of `example` (the default)
plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")


# One point per model, averaged over the levels of `example`
plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                  group_by = "model")

```
