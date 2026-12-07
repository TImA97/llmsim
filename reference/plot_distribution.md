# Plot the distribution of ratings

This plot answers which ratings a model gives and how often. It shows
how the values of one answer column are spread, as a histogram (bars
counting how often each range of values occurs) or as a smoothed density
curve.

Use it to check the answers before analyzing them, e.g. whether a model
uses the whole rating scale or always gives the same rating.

## Usage

``` r
plot_distribution(
  sim_result,
  llm_col = "rating",
  facet_by = NULL,
  geom = "histogram",
  bin_width = NULL,
  x_limits = "value_range",
  ...
)
```

## Arguments

- sim_result:

  A `sim_result` object returned by
  [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md).

- llm_col:

  Name of the column to plot, as a string. Usually a field of your
  `response_schema`. Default `"rating"`. Missing values (`NA`, e.g. from
  failed calls or answers outside a `value_range`) are left out.

- facet_by:

  Names of the columns that split the plot into panels, as a character
  vector, e.g. `"model"` (one panel per model) or
  `c("model", "example")` (a grid: models in rows, levels of `example`
  in columns). With three or more columns, the panels are arranged in
  rows, each titled with all its values. Default `NULL` (one panel).

- geom:

  Kind of plot: `"histogram"` (default) or `"density"`.

- bin_width:

  Width of the histogram bars in rating units, e.g. `1` for one bar per
  point of a 1-5 scale. Only used for histograms. Default `NULL`: one
  bar per whole number for fields declared with
  [`ellmer::type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html),
  otherwise ggplot2 chooses.

- x_limits:

  The range of the x axis. Three options:

  - `"value_range"` (default): the `value_range` of the run (see
    [`llm_simulation()`](https://tima97.github.io/llmsim/reference/llm_simulation.md)
    and
    [`apply_value_range()`](https://tima97.github.io/llmsim/reference/apply_value_range.md)),
    so that the plot shows the whole scale, also values no model gave. A
    message says which range is used. Without a recorded range, ggplot2
    chooses.

  - two numbers, e.g. `c(1, 9)`: this range. Values outside it are not
    shown.

  - `NULL`: ggplot2 chooses the range from the data.

  For fields declared with
  [`ellmer::type_integer()`](https://ellmer.tidyverse.org/reference/type_boolean.html),
  the axis is widened by half a unit on both sides, so that the bars at
  the ends are shown in full, and the axis labels are whole numbers.

- ...:

  Further arguments passed to
  [`ggplot2::geom_histogram()`](https://ggplot2.tidyverse.org/reference/geom_histogram.html)
  or
  [`ggplot2::geom_density()`](https://ggplot2.tidyverse.org/reference/geom_density.html),
  e.g. `fill = "steelblue"`.

## Value

A ggplot object. Print it to show the plot, or add ggplot2 layers and
themes with `+`.

## Examples

``` r
plot_distribution(example_sim)
#> plot_distribution(): x axis covers the value range of rating (1 to 9). Use x_limits = NULL to let ggplot2 choose, or x_limits = c(min, max).

plot_distribution(example_sim, facet_by = "model", bin_width = 1)
#> plot_distribution(): x axis covers the value range of rating (1 to 9). Use x_limits = NULL to let ggplot2 choose, or x_limits = c(min, max).


# A grid of panels: models in rows, levels of `example` in columns
plot_distribution(example_sim, facet_by = c("model", "example"), bin_width = 1)
#> plot_distribution(): x axis covers the value range of rating (1 to 9). Use x_limits = NULL to let ggplot2 choose, or x_limits = c(min, max).


# The x axis from the data instead of the value range
plot_distribution(example_sim, x_limits = NULL)

```
