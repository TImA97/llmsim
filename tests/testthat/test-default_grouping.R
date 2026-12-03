# The default group_by = NULL: model plus every setting that was varied

joined_example <- function() {
  llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text",
                         add_cols = "gold_rating")
}

test_that("the default grouping is model plus the varied settings", {
  expect_equal(llmsim:::._varied_setting_cols(example_sim), c("model", "example"))

  # A setting held constant adds no column; model stays even when it is constant
  one_level <- example_sim
  one_level$data <- one_level$data[one_level$data$example == "no_example" &
                                     one_level$data$model == "gemma3:4b", ]
  expect_equal(llmsim:::._varied_setting_cols(one_level), "model")

  # Varied system prompts and temperatures count, missing values included
  varied <- example_sim
  varied$data$system_prompt <- ifelse(varied$data$iteration <= 10, "a", "b")
  varied$data$temperature <- ifelse(varied$data$iteration <= 5, NA, 0.7)
  expect_equal(llmsim:::._varied_setting_cols(varied),
               c("model", "system_prompt", "temperature", "example"))
})

test_that("simulation_id is not part of the default grouping", {
  both <- llmsim::combine_simulations(example_sim, example_sim)
  expect_equal(llmsim:::._varied_setting_cols(both), c("model", "example"))
})

test_that("the analysis functions default to model plus varied settings", {
  j <- joined_example()
  explicit <- c("model", "example")
  expect_equal(
    llmsim::evaluate_correlations(j, "rating", "gold_rating"),
    llmsim::evaluate_correlations(j, "rating", "gold_rating", group_by = explicit))
  expect_equal(
    llmsim::evaluate_errors(j, "rating", "gold_rating"),
    llmsim::evaluate_errors(j, "rating", "gold_rating", group_by = explicit))
  expect_equal(
    llmsim::boot_means(j, "rating", n_iter = c(1, 5), repetitions = 3, seed = 1),
    llmsim::boot_means(j, "rating", group_by = explicit, n_iter = c(1, 5),
                       repetitions = 3, seed = 1))
  expect_equal(
    llmsim::boot_correlations(j, "rating", "gold_rating", n_iter = c(1, 5),
                              repetitions = 3, seed = 1),
    llmsim::boot_correlations(j, "rating", "gold_rating", group_by = explicit,
                              n_iter = c(1, 5), repetitions = 3, seed = 1))
  expect_equal(
    suppressMessages(llmsim::aggregate_simulation(example_sim)),
    suppressMessages(llmsim::aggregate_simulation(example_sim,
                                                  group_by = c(explicit, "item"))))
  expect_equal(llmsim::missingness_report(example_sim),
               llmsim::missingness_report(example_sim, group_by = explicit))
})

test_that("missingness_report() leaves out factors with a single level by default", {
  one_level <- example_sim
  one_level$data <- one_level$data[one_level$data$example == "no_example", ]
  report <- llmsim::missingness_report(one_level)
  expect_false("example" %in% names(report))
  expect_equal(nrow(report), 3)
})

test_that("the default pools runs that differ only in their iterations", {
  j <- joined_example()
  both <- llmsim::combine_simulations(j, j)
  r <- llmsim::boot_correlations(both, "rating", "gold_rating", n_iter = c(1, 40),
                                 repetitions = 3, seed = 1)
  expect_false("simulation_id" %in% names(r))
  expect_equal(sort(unique(r$n_iter)), c(1, 40))
})

test_that("the plots default to one panel per level of a varied factor", {
  j <- joined_example()
  p <- llmsim::plot_correlations(j, "rating", "gold_rating")
  expect_s3_class(p$facet, "FacetWrap")
  expect_equal(names(p$facet$params$facets), "example")

  b <- llmsim::plot_boot_correlations(j, "rating", "gold_rating", n_iter = c(1, 5),
                                      repetitions = 3, seed = 1)
  expect_s3_class(b$facet, "FacetWrap")
  expect_equal(names(b$facet$params$facets), "example")

  # A table keeps its own grouping
  tab <- llmsim::boot_correlations(j, "rating", "gold_rating", group_by = "model",
                                   n_iter = c(1, 5), repetitions = 3, seed = 1)
  from_table <- llmsim::plot_boot_correlations(boot_correlations_result = tab)
  expect_s3_class(from_table$facet, "FacetNull")
})

test_that("three or more panel columns get one title line with all values", {
  layer <- llmsim:::._facet_layer(c("a", "b", "c"))
  expect_s3_class(layer, "FacetWrap")
  titles <- layer$params$labeller(data.frame(a = c("x", "y"), b = "1", c = "z"))
  expect_equal(titles, list(c("a: x, b: 1, c: z", "a: y, b: 1, c: z")))

  values_only <- llmsim:::._facet_layer(c("a", "b", "c"), labeller = ggplot2::label_value)
  expect_equal(values_only$params$labeller(data.frame(a = "x", b = "1", c = "z")),
               list("x, 1, z"))

  # One and two columns keep their layouts
  expect_s3_class(llmsim:::._facet_layer("a"), "FacetWrap")
  expect_s3_class(llmsim:::._facet_layer(c("a", "b")), "FacetGrid")
})

test_that("a plot with four group_by columns works", {
  j <- joined_example()
  j$data$half <- ifelse(j$data$iteration <= 10, "first", "second")
  j$data$part <- ifelse(j$data$item_id <= 10, "low", "high")
  p <- llmsim::plot_correlations(j, "rating", "gold_rating",
                                 group_by = c("model", "example", "half", "part"))
  expect_s3_class(p$facet, "FacetWrap")
  expect_equal(names(p$facet$params$facets), c("example", "half", "part"))
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  expect_equal(nrow(built$layout$layout), 16)
})

test_that("more than 30 panels give a warning", {
  expect_warning(llmsim:::._warn_many_panels(data.frame(a = 1:31), "a"),
                 "31 panels \\(one per combination of a\\)")
  expect_no_warning(llmsim:::._warn_many_panels(data.frame(a = 1:30), "a"))
  expect_no_warning(llmsim:::._warn_many_panels(data.frame(a = 1:40), character(0)))
})

test_that("runs that differ in a setting without a column are kept apart by default", {
  b <- example_sim
  b$metadata$call_args$prompt <- paste("Please", b$metadata$call_args$prompt)
  b$data$rating <- 10L - b$data$rating
  combined <- llmsim::combine_simulations(example_sim, b)
  expect_false(llmsim:::._runs_can_be_pooled(combined))
  expect_equal(llmsim:::._varied_setting_cols(combined), c("model", "example", "simulation_id"))
  j <- llmsim::join_criterion(combined, example_criterion, key_col = "item_text",
                              add_cols = "gold_rating")
  ec <- llmsim::evaluate_correlations(j, "rating", "gold_rating")
  expect_true("simulation_id" %in% names(ec))
  # Runs that differ only in their iterations are still pooled
  same <- llmsim::combine_simulations(example_sim, example_sim)
  expect_true(llmsim:::._runs_can_be_pooled(same))
  expect_equal(llmsim:::._varied_setting_cols(same), c("model", "example"))
})
