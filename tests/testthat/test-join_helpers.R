# Helpers of join_criterion()

test_that("._criterion_add_cols takes all columns or the given ones without the key", {
  crit <- data.frame(item = "a", gold = 1, sd = 0.5)
  expect_equal(llmsim:::._criterion_add_cols(crit, "item", NULL), c("gold", "sd"))
  expect_warning(cols <- llmsim:::._criterion_add_cols(crit, "item", c("item", "sd")),
                 "key_col 'item' found in add_cols")
  expect_equal(cols, "sd")
})

test_that("._check_unique_keys names up to five duplicated keys", {
  expect_null(llmsim:::._check_unique_keys(c("a", "b"), "item"))
  expect_error(llmsim:::._check_unique_keys(c("a", "a", "b", "b"), "item"),
               "duplicated values in the criterion data: a, b\\.")
  expect_error(llmsim:::._check_unique_keys(rep(letters[1:7], 2), "item"), "a, b, c, d, e, \\.\\.\\.")
})

test_that("._check_item_id_keys accepts only whole, positive numbers", {
  data <- data.frame(item_id = 1:2)
  expect_null(llmsim:::._check_item_id_keys(data, c(1, 2), "id"))
  expect_error(llmsim:::._check_item_id_keys(data, c(1, NA), "id"), "contains NA values")
  expect_error(llmsim:::._check_item_id_keys(data, c(0, 1), "id"), "whole, positive")
  expect_error(llmsim:::._check_item_id_keys(data, c("1", "2"), "id"), "whole, positive")
  expect_error(llmsim:::._check_item_id_keys(data.frame(item_id = c(1, NA)), 1, "id"),
               "item_id contains NA values")
})

test_that("._add_item_text looks the text up in the items of each run", {
  single <- llmsim:::._add_item_text(example_sim, NULL)
  items <- example_sim$metadata$call_args$items
  expect_equal(single$item_text, items[single$item_id])
  # removed items: an error, unless they are given
  stripped <- llmsim::remove_items(example_sim)
  expect_error(llmsim:::._add_item_text(stripped, NULL), "stored items vector is NULL")
  expect_equal(llmsim:::._add_item_text(stripped, items)$item_text, single$item_text)

  # combined: each run with its own items
  a <- example_sim; a$data <- a$data[a$data$item_id %in% 1:2, ]
  b <- a; b$metadata$call_args$items <- c("first", "second", items[-(1:2)])
  combined <- llmsim::combine_simulations(a, b)
  text <- llmsim:::._add_item_text(combined, NULL)
  expect_setequal(text$item_text[text$simulation_id == "simulation_1"], items[1:2])
  expect_setequal(text$item_text[text$simulation_id == "simulation_2"], c("first", "second"))
})

test_that("._check_run_item_ids checks the numbers of one run", {
  expect_null(llmsim:::._check_run_item_ids(c(1, 2), c("a", "b"), "s1"))
  expect_error(llmsim:::._check_run_item_ids(c(1, 3), c("a", "b"), "s1"),
               "out of range for its items vector \\(2 item\\(s\\)\\)")
  expect_error(llmsim:::._check_run_item_ids(1.5, c("a", "b"), "s1"), "whole numbers")
  expect_warning(llmsim:::._check_run_item_ids(1, c("a", "a"), "s1"), "Duplicate values")
})

test_that("._rename_clashing_columns adds .criterion to names taken in the result", {
  crit <- data.frame(item = "a", model = "h", gold = 1)
  out <- llmsim:::._rename_clashing_columns(crit, "item", c("model", "item_text"))
  expect_equal(names(out$crit), c("item", "model.criterion", "gold"))
  expect_equal(out$renames, data.frame(original = "model", renamed = "model.criterion"))
  none <- llmsim:::._rename_clashing_columns(crit, "item", "rating")
  expect_identical(none$crit, crit)
  expect_null(none$renames)
})

reversed_run <- function() {
  s2 <- example_sim
  s2$metadata$call_args$items <- rev(example_sim$metadata$call_args$items)
  s2
}

test_that("reordering or filtering the rows of a combined result keeps the item mapping", {
  combined <- llmsim::combine_simulations(example_sim, reversed_run())
  gold_of_first <- function(r) {
    j <- suppressWarnings(suppressMessages(
      llmsim::join_criterion(r, example_criterion, key_col = "item_text")))
    j$data$gold_rating[j$data$simulation_id == "simulation_1" & j$data$item_id == 1][1]
  }
  true_gold <- example_criterion$gold_rating[
    example_criterion$item_text == example_sim$metadata$call_args$items[1]]
  reordered <- combined
  reordered$data <- reordered$data[order(reordered$data$simulation_id != "simulation_2"), ]
  expect_equal(gold_of_first(combined), true_gold)
  expect_equal(gold_of_first(reordered), true_gold)

  only_second <- combined
  only_second$data <- only_second$data[only_second$data$simulation_id == "simulation_2", ]
  items <- llmsim:::._resolve_items_by_sim_id(only_second)
  expect_named(items, "simulation_2")
  expect_equal(items$simulation_2, rev(example_sim$metadata$call_args$items))
  expect_no_error(suppressMessages(llmsim::aggregate_simulation(only_second, group_by = "model")))
})

test_that("a second join_criterion() call keeps the first criterion", {
  j <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  j2 <- llmsim::join_criterion(j, data.frame(item_text = example_criterion$item_text,
                                              other = 1:20), key_col = "item_text")
  expect_equal(j2$metadata$criterion_cols, c("gold_rating", "other"))
  expect_false(any(grepl("gold_rating", names(suppressMessages(
    llmsim::aggregate_simulation(j2, group_by = "model"))))))
  expect_no_error(llmsim::evaluate_correlations(j2, "rating", "gold_rating"))
  # a clash with the first criterion is renamed and recorded
  j3 <- llmsim::join_criterion(j, example_criterion, key_col = "item_text")
  expect_true("gold_rating.criterion" %in% j3$metadata$criterion_cols)
  expect_equal(j3$metadata$criterion_col_renames$renamed, "gold_rating.criterion")
})

test_that("join_criterion(by = \"item_id\") requires the same items in every run", {
  crit_id <- data.frame(item_id = 1:20, gold = 1:20)
  expect_error(
    llmsim::join_criterion(llmsim::combine_simulations(example_sim, reversed_run()),
                           crit_id, key_col = "item_id", by = "item_id"),
    "runs use different item sets")
  same <- llmsim::combine_simulations(example_sim, example_sim)
  expect_equal(nrow(llmsim::join_criterion(same, crit_id, key_col = "item_id",
                                           by = "item_id")$data), 9600)
  expect_equal(nrow(llmsim::join_criterion(llmsim::remove_items(same), crit_id,
                                           key_col = "item_id", by = "item_id")$data), 9600)
})
