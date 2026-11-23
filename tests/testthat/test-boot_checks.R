# Checks of the resampling functions: iterations per condition, grouping of
# precomputed tables, input types and missing values.

boot_joined <- function() {
  llmsim::join_criterion(example_sim, example_criterion,
                         key_col = "item_text", add_cols = "gold_rating")
}

test_that("n_iter values above a condition's iterations are left out for it only", {
  j <- boot_joined()
  # llama3.1:8b keeps 5 iterations, the gemma models 20
  j$data <- j$data[!(j$data$model == "llama3.1:8b" & j$data$iteration > 5), ]
  expect_warning(
    r <- llmsim::boot_correlations(j, "rating", "gold_rating", n_iter = c(1, 5, 20),
                                   group_by = "model", repetitions = 10, seed = 1),
    "model = llama3.1:8b, example = both_anchors \\(5\\)"
  )
  expect_equal(r$n_iter[r$model == "llama3.1:8b"], c(1, 5))
  expect_equal(r$n_iter[r$model == "gemma3:4b"], c(1, 5, 20))

  # the default n_iter gives a message instead of a warning
  expect_message(
    expect_no_warning(
      llmsim::boot_means(j, "rating", repetitions = 2, seed = 1)
    ),
    "fewer iterations than the largest n_iter"
  )
})

test_that("equal iterations in all conditions give no warning or message", {
  expect_no_warning(expect_no_message(
    llmsim::boot_means(example_sim, "rating", n_iter = c(1, 20), repetitions = 2, seed = 1)
  ))
})

test_that("boot_means_result split by a column outside group_by is refused", {
  j <- boot_joined()
  j$data$half <- ifelse(j$data$iteration <= 10, "first", "second")
  bm <- llmsim::boot_means(j, "rating", group_by = c("model", "half"),
                           n_iter = c(1, 5), repetitions = 5, seed = 1)
  expect_error(
    llmsim::boot_correlations(j, criterion_col = "gold_rating", boot_means_result = bm),
    "split by half, which is not in group_by.*group_by = c\\(\"model\", \"example\", \"half\"\\)"
  )
  # with the matching group_by each half is correlated over the 20 items
  r <- llmsim::boot_correlations(j, criterion_col = "gold_rating",
                                 group_by = c("model", "half"), boot_means_result = bm)
  expect_equal(unique(r$n), 20)
  expect_equal(nrow(r), 3 * 2 * 2)
})

test_that("a text column cannot be resampled", {
  j <- boot_joined()
  j$data$rating_text <- as.character(j$data$rating)
  expect_error(llmsim::boot_means(j, "rating_text", n_iter = 1),
               "must hold numbers, but it is of type character")
  expect_error(llmsim::boot_correlations(j, "rating_text", "gold_rating", n_iter = 1),
               "must hold numbers")
})

test_that("a missing llm_col gives a clear error", {
  j <- boot_joined()
  expect_error(llmsim::boot_correlations(j, criterion_col = "gold_rating"),
               "Set llm_col")
  expect_error(llmsim::plot_boot_correlations(j, criterion_col = "gold_rating"),
               "Set llm_col")
})

test_that("plot_boot_correlations takes group_by from the table", {
  j <- boot_joined()
  tab <- llmsim::boot_correlations(j, "rating", "gold_rating",
                                   group_by = c("model", "example"),
                                   n_iter = c(1, 5), repetitions = 5, seed = 1)
  p <- llmsim::plot_boot_correlations(boot_correlations_result = tab)
  expect_s3_class(p, "ggplot")
  expect_equal(names(p$facet$params$facets), "example")
  # a group_by that does not fit names the grouping of the table
  expect_error(
    llmsim::plot_boot_correlations(boot_correlations_result = tab, group_by = "model"),
    "the table is grouped by model, example"
  )
})

test_that("aggregate_simulation bootstrap: seed fixes the draws, NAs are left out", {
  set.seed(99)
  before <- .Random.seed
  a <- suppressMessages(llmsim::aggregate_simulation(example_sim, group_by = "model",
                                                     fun = median, boot = TRUE,
                                                     repetitions = 50, seed = 3))
  b <- suppressMessages(llmsim::aggregate_simulation(example_sim, group_by = "model",
                                                     fun = median, boot = TRUE,
                                                     repetitions = 50, seed = 3))
  expect_identical(a, b)
  expect_identical(.Random.seed, before)
  expect_equal(attr(a, "aggregate_metadata")$seed, 3)

  # Each resample holds exactly as many values as the group has valid ones
  # (resampling the NAs as well would vary this from resample to resample)
  vals <- c(1:20, rep(NA, 20))
  sizes <- llmsim:::._with_local_seed(1, llmsim:::._bootstrap_statistic(vals, length, TRUE, 200))
  expect_true(all(sizes == 20))
  multi <- llmsim:::._bootstrap_statistic_multi(c(1, 2, NA, NA), range, TRUE, 5, 2)
  expect_false(anyNA(multi))
})

# --- helpers of boot_means() ------------------------------------------------

test_that("._iterations_per_condition counts the calls of an item per condition", {
  data <- data.frame(model = c("a", "a", "a", "b", "b"),
                     item_id = c(1L, 1L, 2L, 1L, 2L),
                     rating = c(1, NA, 3, 4, 5))
  it <- llmsim:::._iterations_per_condition(data, "model")
  keys <- llmsim:::._group_keys(data, "model")
  expect_equal(unname(it[keys[c(1, 4)]]), c(2, 1))   # the NA call counts
})

test_that("._condition_labels leaves out columns with a single value", {
  data <- data.frame(model = c("a", "b"), system_prompt = c("", ""),
                     example = c("x", "y"))
  expect_equal(llmsim:::._condition_labels(data, c("model", "system_prompt", "example"), 2),
               "model = b, example = y")
  # no column varies: all are shown
  expect_equal(llmsim:::._condition_labels(data[1, ], c("model", "example"), 1),
               "model = a, example = x")
})

test_that("._drop_large_n_iter drops values above the iterations collected", {
  expect_warning(out <- llmsim:::._drop_large_n_iter(c(1, 5, 50), 20), "50 exceed the 20")
  expect_equal(out, c(1, 5))
  expect_error(suppressWarnings(llmsim:::._drop_large_n_iter(50, 20)),
               "No n_iter value")
})

test_that("._resample_item_means returns one row per n_iter, repetition and item", {
  ratings <- list(`1` = c(1, 2, 3), `7` = 5)
  out <- llmsim:::._with_local_seed(1, llmsim:::._resample_item_means(ratings, c(1, 3), 4))
  expect_equal(nrow(out), 2 * 4 * 2)
  expect_equal(out$item_id[1:4], c(1L, 7L, 1L, 7L))
  expect_true(all(out$boot_mean[out$item_id == 7] == 5))
  expect_true(all(out$boot_mean[out$item_id == 1] >= 1 & out$boot_mean[out$item_id == 1] <= 3))
})

test_that("boot_correlations warns about arguments ignored with boot_means_result", {
  j <- boot_joined()
  bm <- llmsim::boot_means(j, "rating", n_iter = c(1, 5), repetitions = 5, seed = 1)
  expect_warning(
    llmsim::boot_correlations(j, criterion_col = "gold_rating", boot_means_result = bm,
                              n_iter = c(1, 2), seed = 3),
    "these arguments are ignored: n_iter, seed\\."
  )
  # without them: no warning
  expect_no_warning(
    llmsim::boot_correlations(j, criterion_col = "gold_rating", boot_means_result = bm)
  )
})

test_that("boot_correlations warns about table conditions without criterion values", {
  j <- boot_joined()
  bm <- llmsim::boot_means(j, "rating", n_iter = c(1, 5), repetitions = 5, seed = 1)
  # the result is filtered after boot_means(): llama3.1:8b has no rows any more
  filtered <- j
  filtered$data <- filtered$data[filtered$data$model != "llama3.1:8b", ]
  expect_warning(
    r <- llmsim::boot_correlations(filtered, criterion_col = "gold_rating",
                                   boot_means_result = bm),
    "4 condition\\(s\\) without criterion values"
  )
  expect_false("llama3.1:8b" %in% r$model[!is.na(r$correlation)])
})

test_that("._runs_can_be_pooled accepts runs that differ only in iterations", {
  expect_true(llmsim:::._runs_can_be_pooled(example_sim))
  expect_true(llmsim:::._runs_can_be_pooled(llmsim::combine_simulations(example_sim, example_sim)))
  other_prompt <- example_sim
  other_prompt$metadata$call_args$prompt <- "Another prompt for {{item}} {{example}}"
  expect_false(llmsim:::._runs_can_be_pooled(llmsim::combine_simulations(example_sim, other_prompt)))
  other_items <- example_sim
  other_items$metadata$call_args$items <- rev(example_sim$metadata$call_args$items)
  expect_false(llmsim:::._runs_can_be_pooled(llmsim::combine_simulations(example_sim, other_items)))
  # models, system prompts and factor levels are columns and may differ
  other_models <- example_sim
  other_models$metadata$call_args$models <- "another-model"
  expect_true(llmsim:::._runs_can_be_pooled(llmsim::combine_simulations(example_sim, other_models)))
})

test_that("boot_means() pools the iterations of runs that differ only in iterations", {
  both <- llmsim::combine_simulations(example_sim, example_sim)
  pooled <- llmsim::boot_means(both, "rating", n_iter = c(1, 40), repetitions = 2, seed = 1)
  expect_equal(sort(unique(pooled$n_iter)), c(1, 40))
  expect_false("simulation_id" %in% names(pooled))
  # simulation_id in group_by keeps the runs apart
  expect_warning(
    apart <- llmsim::boot_means(both, "rating", group_by = c("model", "simulation_id"),
                                n_iter = c(1, 40), repetitions = 2, seed = 1),
    "40 exceed the 20 iterations")
  expect_true("simulation_id" %in% names(apart))
})

test_that("boot_correlations() reaches 40 iterations for a run extended by 20", {
  j <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  both <- llmsim::combine_simulations(j, j)
  r <- llmsim::boot_correlations(both, "rating", "gold_rating", n_iter = c(1, 40),
                                 group_by = "model", repetitions = 5, seed = 1)
  expect_equal(sort(unique(r$n_iter)), c(1, 40))
  expect_equal(nrow(r), 3 * 2)
})

test_that("a condition with fewer iterations than every n_iter is left out with a warning", {
  s <- example_sim
  drop <- s$data$model == "gemma3:4b" & s$data$example == "no_example" & s$data$iteration > 5
  s$data <- s$data[!drop, ]
  expect_warning(
    r <- llmsim::boot_means(s, "rating", n_iter = c(10, 20), repetitions = 2, seed = 1),
    "1 condition\\(s\\) have fewer iterations than every n_iter and are left out entirely")
  expect_equal(nrow(unique(r[, c("model", "example")])), 11)
  expect_false(any(r$model == "gemma3:4b" & r$example == "no_example"))
  # boot_correlations() works on the same result
  j <- llmsim::join_criterion(s, example_criterion, key_col = "item_text")
  expect_warning(
    bc <- llmsim::boot_correlations(j, "rating", "gold_rating", n_iter = c(10, 20),
                                    group_by = "model", repetitions = 5, seed = 1),
    "left out entirely")
  expect_equal(nrow(bc), 3 * 2)
})
