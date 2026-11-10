# The recorded value_range as default for CI limits, plot limits, and the
# hint about bounds the prompt does not state.

test_that("aggregate_simulation() keeps the CI of a mean within the value range", {
  res <- example_sim
  expect_message(agg <- aggregate_simulation(res, group_by = "model"),
                 "rating: 1 to 9")
  expect_equal(attr(agg, "aggregate_metadata")$ci_bounds$rating, c(1, 9))

  # NULL: no limits and no message
  expect_no_message(agg0 <- aggregate_simulation(res, group_by = "model",
                                                 ci_lower_bound = NULL,
                                                 ci_upper_bound = NULL))
  expect_equal(attr(agg0, "aggregate_metadata")$ci_bounds$rating, c(NA_real_, NA_real_))

  # numbers override the recorded range
  expect_no_message(agg2 <- aggregate_simulation(res, group_by = "model",
                                                 ci_lower_bound = 2, ci_upper_bound = 8))
  expect_equal(attr(agg2, "aggregate_metadata")$ci_bounds$rating, c(2, 8))

  # one side given, the other from the range
  expect_message(agg3 <- aggregate_simulation(res, group_by = "model",
                                              ci_upper_bound = NULL),
                 "at least 1")
  expect_equal(attr(agg3, "aggregate_metadata")$ci_bounds$rating, c(1, NA))
})

test_that("the CI limits of the value range are actually applied", {
  res <- example_sim
  # one item, few values: an unclipped interval reaches past 9
  res$data <- res$data[res$data$item_id == 1 & res$data$model == "llama3.1:8b", ][1:3, ]
  res$data$rating <- c(9L, 9L, 7L)
  agg <- suppressMessages(aggregate_simulation(res, group_by = "model"))
  expect_lte(agg$rating_ci_upper, 9)
  raw <- aggregate_simulation(res, group_by = "model",
                              ci_lower_bound = NULL, ci_upper_bound = NULL)
  expect_gt(raw$rating_ci_upper, 9)
})

test_that("summaries other than mean and median get no limit from the range", {
  expect_no_message(agg <- suppressWarnings(
    aggregate_simulation(example_sim, group_by = "model", fun = sd)))
  expect_equal(attr(agg, "aggregate_metadata")$ci_bounds$rating, c(NA_real_, NA_real_))
  expect_message(aggregate_simulation(example_sim, group_by = "model",
                                      fun = median, boot = TRUE, repetitions = 20),
                 "value range")
})

test_that("a result without a recorded range gets no limits", {
  res <- example_sim
  res$metadata$value_range <- NULL
  expect_no_message(agg <- aggregate_simulation(res, group_by = "model"))
  expect_equal(attr(agg, "aggregate_metadata")$ci_bounds$rating, c(NA_real_, NA_real_))
})

test_that("ci bound arguments are checked", {
  expect_error(aggregate_simulation(example_sim, ci_lower_bound = "range"),
               "value_range")
  expect_error(aggregate_simulation(example_sim, ci_lower_bound = 5, ci_upper_bound = 2),
               "less than")
})

test_that("plot_distribution() uses the value range for the x axis", {
  expect_message(p <- plot_distribution(example_sim), "1 to 9")
  b <- ggplot2::ggplot_build(p)
  expect_equal(b$layout$panel_params[[1]]$x.range, c(0.5, 9.5))
  expect_equal(b$layout$panel_params[[1]]$x$breaks, 1:9)

  expect_no_message(p0 <- plot_distribution(example_sim, x_limits = NULL))
  expect_false(inherits(p0$coordinates, "CoordCartesian") &&
                 !is.null(p0$coordinates$limits$x))

  p2 <- plot_distribution(example_sim, x_limits = c(0, 20))
  expect_equal(ggplot2::ggplot_build(p2)$layout$panel_params[[1]]$x.range, c(-0.5, 20.5))

  expect_error(plot_distribution(example_sim, x_limits = c(5, 1)), "x_limits")
  expect_error(plot_distribution(example_sim, x_limits = "data"), "x_limits")
})

test_that("the hint names bounds missing from prompt and description", {
  s <- ellmer::type_object(rating = ellmer::type_integer("Rating"))
  expect_message(llmsim:::._note_unstated_range(list(rating = c(1, 9)), s,
                                                "Rate from 1 to 19."),
                 "rating: 9")
  expect_no_message(llmsim:::._note_unstated_range(list(rating = c(1, 9)), s,
                                                   "Rate from 1 to 9."))
  s2 <- ellmer::type_object(rating = ellmer::type_integer("Rating from 0 to 100"))
  expect_no_message(llmsim:::._note_unstated_range(list(rating = c(0, 100)), s2, "Rate it."))
  expect_no_message(llmsim:::._note_unstated_range(list(rating = c(0, NA)), s2, "Rate it."))
  expect_no_message(llmsim:::._note_unstated_range(NULL, s, "Rate it."))
})
