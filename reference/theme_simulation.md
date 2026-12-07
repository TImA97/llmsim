# Plot theme of llmsim

The ggplot2 theme (the look of axes, background and text) that all plot
functions of this package use. It is
[`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html).
Add it to your own ggplot2 plots so they match the package plots.

## Usage

``` r
theme_simulation()
```

## Value

A ggplot2 theme object.

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
    ggplot2::geom_point() +
    theme_simulation()
}
```
