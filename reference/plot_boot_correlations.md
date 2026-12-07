# Plot correlation with the criterion by number of iterations

This plot answers how many times a model needs to be asked about each
item before its average rating agrees well with the criterion. It shows
the correlation with the criterion (on the y axis) for different numbers
of iterations per item (on the x axis). Usually the curve rises and then
levels off; where it levels off, more iterations add little.

The values come from
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md);
see there for how they are computed. Run
[`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
first, or pass a table you already computed with
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
as `boot_correlations_result`.

## Usage

``` r
plot_boot_correlations(
  sim_result = NULL,
  llm_col = NULL,
  criterion_col = NULL,
  group_by = NULL,
  n_iter = NULL,
  repetitions = 100,
  seed = NULL,
  ci_level = 0.95,
  x_scale = c("linear", "log2", "log10", "categorical"),
  facet_by = NULL,
  color_by = NULL,
  min_n = 3,
  boot_correlations_result = NULL,
  x_label = NULL,
  dodge_width = 0.25,
  colors = NULL,
  y_limits = c(-1, 1),
  y_breaks = NULL,
  y_label = "Correlation with criterion",
  line_width = 1,
  point_size = 3,
  errorbar_width = 0.1,
  errorbar_linewidth = 0.6,
  text_size = 18,
  legend_position = "bottom"
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md),
  i.e. a simulation result with criterion columns added. Not needed if
  you supply `boot_correlations_result`.

- llm_col:

  Name of the column that holds the model's ratings, as a string, e.g.
  `"rating"`. Not used with `boot_correlations_result`.

- criterion_col:

  Name of the criterion column to compare with, as a string, e.g.
  `"gold_rating"`. Default `NULL` uses the first column added by
  [`join_criterion()`](https://tima97.github.io/llmsim/reference/join_criterion.md)
  and tells you which one in a message. Not used with
  `boot_correlations_result`.

- group_by:

  Names of the columns to draw separate lines for, as a character
  vector. Default `NULL`: `model` plus every setting that was varied,
  i.e. the factors of your design and `system_prompt` where they have
  more than one value in the data (`temperature` only where it differs,
  e.g. between the runs of a combined result; `simulation_id` where the
  runs differ in other settings, such as the prompt). See Details for
  how they map to colors and panels, e.g. `c("model", "style")` gives
  one colored line per model and one panel per style; `"model"` averages
  over all other settings. With `boot_correlations_result`, the default
  is the grouping of the table (all its columns except the output
  columns such as `n_iter` and `correlation`); a `group_by` you give
  must be that of the
  [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)
  call. `"item"` (the column `item_id`) is accepted but not useful here,
  because each correlation is computed across the items.

- n_iter:

  The numbers of iterations per item to show on the x axis, as a vector
  of whole numbers, e.g. `c(1, 2, 5, 10, 20)`. Default `NULL`: the steps
  1, 2, 5, 10, 20, 50, ... up to the number of iterations you collected
  per item, plus that number itself. Values larger than the number of
  iterations you collected are left out with a warning. Not used with
  `boot_correlations_result`.

- repetitions:

  How often the random drawing is repeated for each `n_iter` value, a
  whole number. Default `100`. Not used with `boot_correlations_result`.

- seed:

  A whole number that fixes the random draws, so the plot comes out the
  same each time. Default `NULL`. Not used with
  `boot_correlations_result`.

- ci_level:

  Share of the per-repetition correlations covered by the error bars, a
  number between `0` and `1`. Default `0.95`. Not used with
  `boot_correlations_result`.

- x_scale:

  How the x axis is spaced: `"linear"` (default), `"log2"`, `"log10"` or
  `"categorical"` (see Details).

- facet_by:

  Names of `group_by` columns that split the plot into panels, e.g.
  `"style"` (see Details for the layout). Default `NULL` uses all
  `group_by` columns except `color_by`. Use `character(0)` for a single
  panel.

- color_by:

  Name of the `group_by` column that sets the line color, as a string.
  Default `NULL` uses the first `group_by` column.

- min_n:

  Smallest number of items needed to compute a correlation, a whole
  number (see
  [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)).
  Default `3`. Not used with `boot_correlations_result`.

- boot_correlations_result:

  Optional table returned by
  [`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md).
  The plot then shows exactly these numbers and nothing is recomputed,
  so a table you printed and the plot always agree. Arguments that only
  matter for the computation (`llm_col`, `criterion_col`, `n_iter`,
  `repetitions`, `seed`, `ci_level`, `min_n`) are then ignored, with a
  warning if you give them. Default `NULL` (compute the values here).

- x_label:

  Title of the x axis, as a string. Default `NULL` gives
  `"Number of iterations averaged"`, with `" (log scale)"` added for the
  logarithmic scales.

- dodge_width:

  How far lines are shifted sideways so that they do not hide each
  other, as a share of the smallest distance between two neighboring x
  positions: a number between `0` and `1`. Default `0.25`; `0` switches
  the shift off.

- colors:

  Colors of the lines, as a character vector with one color per value of
  `color_by`, e.g. `c("darkblue", "orange")`, in the order of the values
  (the order of the factor levels, or alphabetical for text). A named
  vector assigns colors by value instead, e.g.
  `c("llama3.1:8b" = "orange", "gemma3:4b" = "purple")`. A single color
  is used for all lines. Default `NULL` picks evenly spaced hues.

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

- line_width:

  Width of the lines. Default `1`.

- point_size:

  Size of the points. Default `3`.

- errorbar_width:

  Width of the small caps at the ends of the error bars, as a share of
  the length of the x axis, so they look the same on every `x_scale`.
  Default `0.1` (10 percent of the axis). The caps are at most 90
  percent of the smallest distance between two neighboring x positions
  wide, so they never reach a neighboring position.

- errorbar_linewidth:

  Line width of the error bars. Default `0.6`.

- text_size:

  Base font size. Default `18`.

- legend_position:

  Where the legend goes: `"bottom"` (default), `"top"`, `"left"`,
  `"right"` or `"none"`.

## Value

A ggplot object. Print it to show the plot, or add ggplot2 layers and
themes with `+`.

## Details

**What the plot shows.** Each point is the mean correlation over the
repetitions of the resampling (column `correlation` of
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)).
The error bars run from `boot_ci_lower` to `boot_ci_upper`: the
percentile bootstrap interval in which the point's value would typically
fall in a study with that many iterations per item. They are not a
confidence interval of the point. By default (`group_by = NULL`), every
combination of model and varied settings gets its own line. Columns of
the result that you leave out of `group_by` (e.g. a factor of your
design) are averaged over, so they never produce extra lines; the
interval then belongs to that average and is narrower than for each
condition alone (see
[`boot_correlations()`](https://tima97.github.io/llmsim/reference/boot_correlations.md)).

**Colors, lines and panels.** `color_by` sets the line color and
`facet_by` splits the plot into panels. A `group_by` column that is
neither `color_by` nor in `facet_by` gives separate lines in the same
color. By default the first `group_by` column (the model) sets the color
and the others make the panels: one column gives panels in rows, two a
grid (first column in rows, second in columns), three or more panels in
rows, each titled with all its values. A plot with more than 30 panels
gives a warning; average over a column by leaving it out of `group_by`,
plot part of the data (see the advanced-features vignette), or set
`color_by` to a factor.

**x axis.** `x_scale` decides how the numbers of iterations are spaced:

- `"linear"` (default): at their actual values, so 20 is twice as far
  from 0 as 10.

- `"log2"` or `"log10"`: on a logarithmic scale, which spreads out small
  numbers. Both give the same spacing; `"log2"` reads best for doubling
  steps (1, 2, 4, 8, ...), `"log10"` for steps like 1, 10, 100.

- `"categorical"`: evenly spaced, one position per value, in increasing
  order.

The axis is labeled exactly at the `n_iter` values used.

**Overlapping lines.** Lines with similar values would hide each other's
points and error bars, so they are shifted slightly sideways
(`dodge_width`). The shift is only for readability; the values do not
change. It is measured in the smallest distance between two x positions,
so with very uneven steps on a linear axis (e.g.
`n_iter = c(1, 2, 100)`) it is small; `x_scale = "log10"` or
`"categorical"` suits such steps.

## Examples

``` r
joined <- join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")

# One line per model and one panel per level of `example` (the default;
# few repetitions to keep the example fast)
plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                       n_iter = c(1, 2, 5, 10, 20), repetitions = 20)


# One line per model, averaged over the levels of `example`; logarithmic x axis
plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                       group_by = "model", x_scale = "log2",
                       n_iter = c(1, 2, 4, 8, 16), repetitions = 20)


# Plot a table computed before, so table and plot show the same numbers
tab <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                         n_iter = c(1, 5, 20), repetitions = 20)
plot_boot_correlations(boot_correlations_result = tab)

```
