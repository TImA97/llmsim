# --- plot_distribution: panels ---

test_that("plot_distribution accepts one or two panel columns", {
  one <- plot_distribution(example_sim, facet_by = "model", bin_width = 1, x_limits = NULL)
  expect_s3_class(one$facet, "FacetWrap")
  two <- plot_distribution(example_sim, facet_by = c("model", "example"), bin_width = 1, x_limits = NULL)
  expect_s3_class(two$facet, "FacetGrid")
  expect_equal(names(two$facet$params$rows), "model")
  expect_equal(names(two$facet$params$cols), "example")
  # 3 models x 4 levels of example
  expect_equal(nrow(ggplot2::ggplot_build(two)$layout$layout), 12)
  expect_error(plot_distribution(example_sim, facet_by = c("model", "nope")),
               "facet_by: column 'nope' not found in the result data")
  expect_error(plot_distribution(example_sim, facet_by = c("model", "example", "iteration")),
               "length <= 2")
})
