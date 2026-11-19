# Helpers of aggregate_simulation()

test_that("._content_columns picks the model's numeric answers", {
  joined <- llmsim::join_criterion(example_sim, example_criterion,
                                   key_col = "item_text", add_cols = "gold_rating")
  d <- joined$data
  d$simulation_id <- "s"
  d$conf <- 1.5
  d$label <- "x"
  # package columns, the design factor, simulation_id, the criterion and
  # text columns are left out
  expect_equal(llmsim:::._content_columns(d, joined$metadata, NULL), c("rating", "conf"))
  expect_warning(cols <- llmsim:::._content_columns(d, joined$metadata, c("conf", "label")),
                 "Non-numeric columns dropped from aggregation: label")
  expect_equal(cols, "conf")
  expect_error(suppressWarnings(llmsim:::._content_columns(d, joined$metadata, "label")),
               "No numeric content columns")
})

test_that("._check_aggregate_groups resolves the item alias and removes duplicates", {
  expect_equal(llmsim:::._check_aggregate_groups(c("item", "model", "model"), example_sim),
               c("item_id", "model"))
  expect_error(llmsim:::._check_aggregate_groups("modle", example_sim), "group_by: column")
})

test_that("._multi_value_suffixes uses the value names or positions", {
  expect_equal(llmsim:::._multi_value_suffixes(list(n_values = 2, names = c("25%", "75%"))),
               c(".25", ".75"))
  expect_equal(llmsim:::._multi_value_suffixes(list(n_values = 2, names = NULL)),
               c(".1", ".2"))
})

test_that("._summarise_column gives the output columns in order", {
  single <- list(is_multi = FALSE, n_values = 1, names = NULL)
  out <- llmsim:::._summarise_column(c(1, 2, 3, NA), "rating", mean, TRUE, 0.95, FALSE,
                                     1000, c(NA, NA), single)
  expect_equal(names(out), c("rating_n", "rating_agg", "rating_se",
                             "rating_ci_lower", "rating_ci_upper"))
  expect_equal(out$rating_n, 3)
  expect_equal(out$rating_agg, 2)
  # bounds clip the interval
  clipped <- llmsim:::._summarise_column(c(1, 2, 3), "rating", mean, TRUE, 0.95, FALSE,
                                         1000, c(1.5, 2.5), single)
  expect_equal(c(clipped$rating_ci_lower, clipped$rating_ci_upper), c(1.5, 2.5))
  # no interval without ci_level
  expect_equal(names(llmsim:::._summarise_column(1:3, "rating", mean, TRUE, NULL, FALSE,
                                                 1000, c(NA, NA), single)),
               c("rating_n", "rating_agg"))

  multi <- list(is_multi = TRUE, n_values = 2, names = c("min", "max"))
  out <- llmsim:::._summarise_column(c(1, 5, NA), "rating", range, TRUE, 0.95, FALSE,
                                     1000, c(NA, NA), multi)
  expect_equal(names(out)[1:6], c("rating_n", "rating_agg.min", "rating_se.min",
                                  "rating_ci_lower.min", "rating_ci_upper.min", "rating_agg.max"))
  expect_equal(c(out$rating_agg.min, out$rating_agg.max), c(1, 5))
  # a group without values gets NA for every value
  empty <- llmsim:::._summarise_column(c(NA_real_, NA_real_), "rating", range, TRUE, 0.95,
                                       FALSE, 1000, c(NA, NA), multi)
  expect_true(is.na(empty$rating_agg.min) && is.na(empty$rating_agg.max))
})
