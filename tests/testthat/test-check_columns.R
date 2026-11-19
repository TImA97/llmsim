# The shared check for column names given in arguments (._check_columns())
# and its use in the exported functions.

test_that("._check_columns names the argument, the missing and the available columns", {
  df <- data.frame(model = 1, rating = 2)
  expect_null(llmsim:::._check_columns(c("model", "rating"), df, "group_by"))
  expect_null(llmsim:::._check_columns(NULL, df, "llm_col"))
  expect_error(llmsim:::._check_columns("modle", df, "group_by"),
               "^group_by: column 'modle' not found in the result data\\. Available columns: model, rating\\.$")
  expect_error(llmsim:::._check_columns(c("a", "model", "b"), df, "group_by"),
               "group_by: columns 'a', 'b' not found")
  expect_error(llmsim:::._check_columns("x", df, "key_col", where = "the criterion data",
                                        hint = "Check the spelling."),
               "not found in the criterion data\\. Available columns: model, rating\\. Check the spelling\\.$")
})

test_that("every function taking column names gives the shared message", {
  joined <- llmsim::join_criterion(example_sim, example_criterion,
                                   key_col = "item_text", add_cols = "gold_rating")
  msg <- function(arg, col) paste0(arg, ": column '", col, "' not found")

  # analysis
  expect_error(llmsim::evaluate_correlations(joined, "ratng", "gold_rating"),
               msg("llm_col", "ratng"))
  expect_error(llmsim::evaluate_errors(joined, "rating", "gold", group_by = "model"),
               msg("criterion_col", "gold"))
  expect_error(llmsim::evaluate_correlations(joined, "rating", "gold_rating", group_by = "modle"),
               msg("group_by", "modle"))
  expect_error(llmsim::boot_means(example_sim, "ratng", n_iter = 1), msg("llm_col", "ratng"))
  expect_error(llmsim::boot_means(example_sim, "rating", group_by = "modle", n_iter = 1),
               msg("group_by", "modle"))
  bm <- llmsim::boot_means(example_sim, "rating", n_iter = 1, repetitions = 2)
  expect_error(llmsim::boot_correlations(joined, llm_col = "ratng", criterion_col = "gold_rating",
                                         boot_means_result = bm),
               msg("llm_col", "ratng"))
  expect_error(llmsim::boot_correlations(joined, criterion_col = "gold", boot_means_result = bm),
               msg("criterion_col", "gold"))
  expect_error(llmsim::missingness_report(example_sim, group_by = "modle"), msg("group_by", "modle"))
  expect_error(llmsim::join_criterion(example_sim, example_criterion, key_col = "text"),
               "key_col: column 'text' not found in the criterion data")
  expect_error(llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text",
                                      add_cols = "gold"),
               "add_cols: column 'gold' not found in the criterion data")

  # aggregation, costs, plots
  expect_error(llmsim::aggregate_simulation(example_sim, cols = "ratng"), msg("cols", "ratng"))
  expect_error(llmsim::cost_summary(example_sim, group_by = "modle"), msg("group_by", "modle"))
  expect_error(llmsim::plot_distribution(example_sim, llm_col = "ratng"), msg("llm_col", "ratng"))
})
