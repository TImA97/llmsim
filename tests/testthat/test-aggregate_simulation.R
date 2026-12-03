#' Helper: build a minimal sim_result for testing
build_test_sim <- function(n_items = 5, n_models = 2, n_iter = 3, n_factors = 2) {
  items <- seq_len(n_items)
  models <- paste0("m", seq_len(n_models))
  factor_levels <- paste0("F", seq_len(n_factors))

  total_rows <- n_items * n_models * n_iter * n_factors
  data <- data.frame(
    model = rep(rep(models, each = n_items * n_iter * n_factors), 1),
    item_id = rep(rep(items, each = n_iter * n_factors), n_models),
    iteration = rep(rep(1:n_iter, each = n_factors), length.out = total_rows),
    system_prompt = "You are a rater.",
    temperature = 0.7,
    condition_id = rep(1:(n_items * n_factors), n_models),
    number_of_retries = 0L,
    iteration_start_time = Sys.time(),
    duration_ms = 100,
    tokens_in = 50L,
    tokens_out = 10L,
    cost_usd = 0.001,
    failure_reason = NA,
    seed = 1L,
    rating = sample(1:5, total_rows, replace = TRUE),
    stringsAsFactors = FALSE
  )

  # Add factor column
  data$example <- rep(factor_levels, each = n_items * n_iter, times = n_models)

  ._build_simulation_result(
    data = data,
    call_args = list(
      items = paste0("item_", items),
      factors = list(example = factor_levels),
      iterations = n_iter,
      models = models
    ),
    call_args_hash = "test",
    full_call = quote(aggregate_simulation),
    condition_grid = data.frame(),
    seeds = 1L,
    factor_mappings = list(),
    start_time = Sys.time(),
    end_time = Sys.time()
  )
}

test_that("group_by = \"item\" pools everything else per item", {
  sim <- build_test_sim(n_items = 5, n_models = 2, n_iter = 3, n_factors = 2)

  result <- aggregate_simulation(sim, group_by = "item")

  expect_equal(nrow(result), 5L)
  expect_true("item_id" %in% names(result))
  expect_true("rating_agg" %in% names(result))
  expect_true("rating_se" %in% names(result))
  expect_true("rating_ci_lower" %in% names(result))
  expect_true("rating_ci_upper" %in% names(result))
  expect_true("rating_n" %in% names(result))
})

test_that("multi-column group_by works", {
  sim <- build_test_sim(n_items = 3, n_models = 2, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, group_by = c("model", "item"))

  expect_equal(nrow(result), 3 * 2)
  expect_true("model" %in% names(result))
  expect_true("item_id" %in% names(result))
})

test_that("using item_id directly works", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, group_by = "item_id")

  expect_equal(nrow(result), 5L)
})

test_that("custom fun works - median", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 3, n_factors = 1)

  expect_warning(
    result <- aggregate_simulation(sim, fun = median),
    "formula for the mean")

  expect_true("rating_agg" %in% names(result))
  expect_true(all(is.finite(result$rating_agg)))
})

test_that("custom fun works - sd", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 5, n_factors = 1)

  expect_warning(
    result <- aggregate_simulation(sim, fun = sd),
    "formula for the mean")

  expect_true("rating_agg" %in% names(result))
})

test_that("cols filter works", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  # rating is the only content col, so filtering to it should work
  result <- aggregate_simulation(sim, cols = "rating")

  expect_true("rating_agg" %in% names(result))
  expect_false("tokens_in_agg" %in% names(result))
})

test_that("ci_level = NULL skips CI columns", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, ci_level = NULL)

  expect_true("rating_agg" %in% names(result))
  expect_false("rating_se" %in% names(result))
  expect_false("rating_ci_lower" %in% names(result))
})

test_that("group_by = \"\" returns raw data", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, group_by = "")

  expect_equal(nrow(result), nrow(sim$data))
  expect_equal(names(result), names(sim$data))
})

test_that("group_by = '' returns raw data", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, group_by = "")

  expect_equal(nrow(result), nrow(sim$data))
})

test_that("bad group_by column throws error", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 1, n_factors = 1)

  expect_error(aggregate_simulation(sim, group_by = "nonexistent"),
               "group_by: column 'nonexistent' not found in the result data")
})

test_that("non-function fun throws error", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 1, n_factors = 1)

  expect_error(suppressWarnings(aggregate_simulation(sim, fun = "not_a_function")),
               "must be a function")
})

test_that("NA handling with na_rm = TRUE", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)
  sim$data$rating[1] <- NA
  sim$data$rating[2] <- NA

  result <- suppressWarnings(aggregate_simulation(sim, na_rm = TRUE))

  expect_true(all(!is.infinite(result$rating_agg)))
})

test_that("custom fun without an na.rm argument works (NAs stripped by default)", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)
  sim$data$rating[1] <- NA  # one NA; item 1 still has a valid value

  result <- suppressWarnings(aggregate_simulation(sim, fun = function(x) median(x)))

  expect_true(all(!is.na(result$rating_agg)))
  expect_true(all(!is.infinite(result$rating_agg)))
})

test_that("na_rm = FALSE passes raw values (including NAs) to fun", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)
  sim$data$rating[1] <- NA  # one NA in item 1

  # fun has no na.rm argument: with raw NAs present, mean() -> NA
  result_false <- suppressWarnings(
    aggregate_simulation(sim, fun = function(x) mean(x), na_rm = FALSE)
  )
  expect_true(any(is.na(result_false$rating_agg)))

  # same fun with na_rm = TRUE (default): NAs stripped -> finite
  result_true <- suppressWarnings(
    aggregate_simulation(sim, fun = function(x) mean(x), na_rm = TRUE)
  )
  expect_false(any(is.na(result_true$rating_agg)))
})

test_that("multi-value fun (quantile) returns separate columns per value", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 5, n_factors = 1)

  result <- aggregate_simulation(sim, fun = function(x, na.rm = TRUE) {
    quantile(x, probs = c(0.25, 0.75), na.rm = na.rm)
  }, boot = TRUE, repetitions = 500)

  # Separate columns per quantile position
  expect_true("rating_agg.25" %in% names(result))
  expect_true("rating_agg.75" %in% names(result))
  expect_true("rating_se.25" %in% names(result))
  expect_true("rating_se.75" %in% names(result))
  expect_true("rating_ci_lower.25" %in% names(result))
  expect_true("rating_ci_upper.25" %in% names(result))
  expect_true("rating_ci_lower.75" %in% names(result))
  expect_true("rating_ci_upper.75" %in% names(result))
  expect_true("rating_n" %in% names(result))

  # No list-column
  expect_false(is.list(result[["rating_agg.25"]]))

  # 25th quantile should be <= 75th quantile
  expect_true(all(result[["rating_agg.25"]] <= result[["rating_agg.75"]]))
})

test_that("multi-value fun with unnamed output uses positional suffixes", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 5, n_factors = 1)

  expect_warning(
    result <- aggregate_simulation(sim, fun = function(x, na.rm = TRUE) {
      out <- c(quantile(x, 0.25, na.rm = na.rm), quantile(x, 0.75, na.rm = na.rm))
      names(out) <- NULL
      out
    }),
    "formula for the mean")

  expect_true("rating_agg.1" %in% names(result))
  expect_true("rating_agg.2" %in% names(result))
  expect_true("rating_n" %in% names(result))
})

test_that("multi-value fun with ci_level = NULL returns only agg columns", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 5, n_factors = 1)

  result <- aggregate_simulation(sim, fun = function(x, na.rm = TRUE) {
    quantile(x, probs = c(0.25, 0.75), na.rm = na.rm)
  }, ci_level = NULL)

  expect_true("rating_agg.25" %in% names(result))
  expect_true("rating_agg.75" %in% names(result))
  expect_false("rating_se.25" %in% names(result))
  expect_false("rating_ci_lower.25" %in% names(result))
})

test_that("multi-value fun with boot = FALSE produces all columns", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 5, n_factors = 1)

  expect_warning(
    result <- aggregate_simulation(sim, fun = function(x, na.rm = TRUE) {
      quantile(x, probs = c(0.25, 0.75), na.rm = na.rm)
    }, boot = FALSE),
    "formula for the mean")

  expect_true("rating_agg.25" %in% names(result))
  expect_true("rating_agg.75" %in% names(result))
  expect_true("rating_se.25" %in% names(result))
  expect_true("rating_se.75" %in% names(result))
  expect_true("rating_ci_lower.25" %in% names(result))
  expect_true("rating_ci_upper.25" %in% names(result))
  expect_true("rating_n" %in% names(result))
})

test_that("aggregate_simulation returns plain data.frame, not tibble", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 3, n_factors = 1)

  result <- aggregate_simulation(sim)
  expect_true(inherits(result, "data.frame"))
  expect_false(inherits(result, "tbl_df"))
})

test_that("aggregate_metadata attribute is set", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim)

  meta <- attr(result, "aggregate_metadata")
  expect_false(is.null(meta))
  expect_true("group_by" %in% names(meta))
  expect_true("cols" %in% names(meta))
  expect_true("ci_level" %in% names(meta))
  expect_true("is_multi_value" %in% names(meta))
  expect_true("n_values" %in% names(meta))
  expect_false(meta$is_multi_value)
  expect_equal(meta$n_values, 1L)
})

test_that("grouping by factor column works", {
  sim <- build_test_sim(n_items = 3, n_models = 2, n_iter = 2, n_factors = 3)

  result <- aggregate_simulation(sim, group_by = "example")

  expect_equal(nrow(result), 3L)
  expect_true("example" %in% names(result))
})

test_that("bootstrap CI for fun = sd is consistent with the statistic", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 10, n_factors = 1)

  result <- aggregate_simulation(sim, fun = sd, ci_level = 0.95, boot = TRUE, repetitions = 500)

  # The CI should be around the sd value, not the mean
  # CI lower should be >= 0 (sd is non-negative)
  expect_true(all(result$rating_ci_lower >= 0))
  # CI should bracket the aggregated value
  expect_true(all(result$rating_ci_lower <= result$rating_agg))
  expect_true(all(result$rating_ci_upper >= result$rating_agg))
  # SE should be positive and finite
  expect_true(all(result$rating_se > 0))
  expect_true(all(is.finite(result$rating_se)))
})

test_that("analytical CI for fun = mean is consistent", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 10, n_factors = 1)

  result <- aggregate_simulation(sim, fun = mean, ci_level = 0.95)

  # CI should bracket the aggregated value
  expect_true(all(result$rating_ci_lower <= result$rating_agg))
  expect_true(all(result$rating_ci_upper >= result$rating_agg))
  # SE should be positive
  expect_true(all(result$rating_se > 0))
})

test_that("boot = TRUE uses percentile CI method", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 10, n_factors = 1)

  result <- aggregate_simulation(sim, fun = sd, ci_level = 0.95, boot = TRUE, repetitions = 500)

  # CI should be non-negative for sd
  expect_true(all(result$rating_ci_lower >= 0))
  expect_true(all(result$rating_ci_lower <= result$rating_agg))
  expect_true(all(result$rating_ci_upper >= result$rating_agg))
})

test_that("metadata includes boot and repetitions parameters", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, boot = TRUE, repetitions = 250)

  meta <- attr(result, "aggregate_metadata")
  expect_equal(meta$boot, TRUE)
  expect_equal(meta$repetitions, 250)
})

test_that("repetitions validation rejects values < 2 when boot = TRUE", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  expect_error(aggregate_simulation(sim, boot = TRUE, repetitions = 1),
               "repetitions")
})

test_that("repetitions is not validated when boot = FALSE", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  expect_no_error(
    aggregate_simulation(sim, boot = FALSE, repetitions = 1)
  )
})


# --- Formula fun / ci_level bounds (new tests for aggregate_simulation fix) ---

test_that("one-sided formula fun works as a scalar function", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 3, n_factors = 1)
  # Force NA in some ratings to test na.rm handling inside the formula.
  sim$data$rating[1:2] <- NA

  result <- suppressWarnings(aggregate_simulation(sim, fun = ~ mean(x, na.rm = TRUE)))

  expect_true("item_id" %in% names(result))
  expect_true("rating_agg" %in% names(result))
  # The formula should compute mean on each item group with NAs removed.
  expected_vals <- sapply(split(sim$data$rating, sim$data$item_id),
                          function(v) mean(v, na.rm = TRUE))
  result_vals <- setNames(result$rating_agg, result$item_id)
  expect_equal(sort(as.numeric(expected_vals)), sort(as.numeric(result_vals)))
})

test_that("one-sided formula fun works as a multi-value function", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 5, n_factors = 1)

  expect_warning(
    result <- aggregate_simulation(sim,
                                   fun = ~ quantile(x, probs = c(0.25, 0.75), na.rm = TRUE),
                                   boot = FALSE),
    "formula for the mean")

  # Multi-value: separate columns per position.
  expect_true("rating_agg.25" %in% names(result))
  expect_true("rating_agg.75" %in% names(result))
  expect_true("rating_se.25" %in% names(result))
  expect_true("rating_ci_lower.25" %in% names(result))
  # 25th quantile <= 75th for each row.
  expect_true(all(result[["rating_agg.25"]] <= result[["rating_agg.75"]]))
})

test_that("fun_name metadata captures mean as 'mean'", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, fun = mean)
  meta <- attr(result, "aggregate_metadata")
  expect_equal(meta$fun_name, "mean")
})

test_that("fun_name metadata captures formula deparsed", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  expect_warning(
    result <- aggregate_simulation(sim, fun = ~ median(x)),
    "formula for the mean")
  meta <- attr(result, "aggregate_metadata")
  # fun_name is cleaned: ~ prefix stripped by ._fun_clean_name.
  expect_equal(meta$fun_name, "median(x)")
  # Raw expression preserved for debugging.
  expect_true(grepl("^~", meta$fun_expression))
})

test_that("ci_level = 0 is rejected (strict lower bound)", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  expect_error(aggregate_simulation(sim, ci_level = 0), "strictly between")
})

test_that("ci_level = 1 is rejected (strict upper bound)", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  expect_error(aggregate_simulation(sim, ci_level = 1), "strictly between")
})

test_that("CI bounds are clipped by ci_upper_bound", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 20, n_factors = 1)
  # Push ratings high so CI upper exceeds the scale limit.
  sim$data$rating[1:4] <- 5L

  result <- aggregate_simulation(sim, ci_upper_bound = 5)

  expect_true(all(result$rating_ci_upper <= 5))
})

test_that("CI bounds are clipped by ci_lower_bound", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 20, n_factors = 1)
  # Push ratings low so CI lower falls below the scale floor.
  sim$data$rating[1:4] <- 1L

  result <- aggregate_simulation(sim, ci_lower_bound = 1)

  expect_true(all(result$rating_ci_lower >= 1))
})

test_that("t-based CI brackets the aggregated value", {
  sim <- build_test_sim(n_items = 5, n_models = 1, n_iter = 10, n_factors = 1)

  result <- aggregate_simulation(sim, fun = mean, ci_level = 0.95)

  # t-based CI should bracket the aggregated value (not just contain it trivially).
  expect_true(all(result$rating_ci_lower <= result$rating_agg + 1e-12))
  expect_true(all(result$rating_ci_upper >= result$rating_agg - 1e-12))
  # SE positive and finite for these data.
  expect_true(all(is.finite(result$rating_se)))
  expect_true(all(result$rating_se > 0))
})

test_that("combined sim_result excludes factor columns from content", {
  sim_a <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 2)
  sim_b <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 2)

  combined <- combine_simulations(sim_a, sim_b)

  result <- aggregate_simulation(combined, group_by = "item")

  # Factor columns (e.g. 'example') are excluded from aggregated content;
  # only rating_agg (the numeric schema-derived column) should appear alongside item_id.
  expect_true("rating_agg" %in% names(result))
  # No factor column appears as an aggregated result.
  expect_false(any(grepl("^example", names(result))))
})

test_that("duplicate group_by yields single column", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)

  result <- aggregate_simulation(sim, group_by = c("item_id", "item_id"))

  expect_equal(sum(names(result) == "item_id"), 1L)
  expect_true("rating_agg" %in% names(result))
})

test_that("non-numeric cols emits a warning and is dropped", {
  sim <- build_test_sim(n_items = 3, n_models = 1, n_iter = 2, n_factors = 1)
  # Add a non-numeric column.
  sim$data$model_name <- paste0("model_", sim$data$model)

  expect_warning(aggregate_simulation(sim, cols = c("rating", "model_name")),
                 "Non-numeric columns dropped from aggregation")

  result <- suppressWarnings(aggregate_simulation(sim, cols = c("rating", "model_name")))
  # Only rating was aggregated; model_name is excluded.
  expect_true("rating_agg" %in% names(result))
  expect_false("model_name" %in% names(result))
})

## all-NA groups must aggregate to NA (not NaN) without warnings

test_that("all-NA group yields NA aggregation, not NaN, without warnings", {
  sim <- build_test_sim(n_items = 2, n_models = 1, n_iter = 5, n_factors = 1)
  # Make one group entirely NA (previously: mean(numeric(0)) -> NaN +
  # "no non-missing arguments to mean" warning)
  sim$data$rating[sim$data$item_id == 2] <- NA

  warns <- character(0)
  result <- withCallingHandlers(
    aggregate_simulation(sim, group_by = "item"),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_length(warns, 0)
  expect_true(all(is.na(result$rating_agg[result$item_id == 2])))
  expect_false(any(is.nan(result$rating_agg)))
  # The populated group is unaffected
  expect_true(all(is.finite(result$rating_agg[result$item_id == 1])))
})

test_that("multi-value fun on an all-NA group yields NA without warnings", {
  sim <- build_test_sim(n_items = 2, n_models = 1, n_iter = 5, n_factors = 1)
  sim$data$rating[sim$data$item_id == 2] <- NA

  warns <- character(0)
  result <- withCallingHandlers(
    aggregate_simulation(
      sim, group_by = "item",
      fun = function(x) stats::quantile(x, probs = c(0.25, 0.5, 0.75), names = FALSE)
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  # The "analytical SE/CI assumes fun = mean" notice is expected for a
  # non-mean fun; a zero-length warning ("no non-missing arguments") or
  # "subscript out of bounds" would mean the all-NA group was mishandled.
  expect_false(any(grepl("no non-missing arguments", warns)))
  expect_false(any(grepl("subscript out of bounds", warns)))
  agg_cols <- grep("^rating_agg", names(result), value = TRUE)
  expect_length(agg_cols, 3)
  expect_true(all(is.na(result[agg_cols][result$item_id == 2, ])))
  expect_false(any(is.nan(unlist(result[agg_cols]))))
})

## item grouping across runs with different item sets

test_that("aggregate_simulation by item on differing-item-set combine errors", {
  sim_a <- build_test_sim(n_items = 2, n_models = 1, n_iter = 3, n_factors = 1)
  sim_b <- build_test_sim(n_items = 3, n_models = 1, n_iter = 3, n_factors = 1)
  combined <- combine_simulations(sim_a, sim_b)

  # "item 1" of run A and "item 1" of run B are different stimuli:
  # pooling them must be rejected, not silently computed.
  expect_error(aggregate_simulation(combined), "different item sets")

  # Grouping by a non-item column is unaffected.
  expect_s3_class(aggregate_simulation(combined, group_by = "model"),
                  "data.frame")

  # Identical item sets (same order) still work.
  sim_c <- build_test_sim(n_items = 2, n_models = 1, n_iter = 3, n_factors = 1)
  expect_s3_class(
    aggregate_simulation(combine_simulations(sim_a, sim_c)),
    "data.frame"
  )
})

test_that("na_rm = FALSE gives NA for SE and interval with the bootstrap as well", {
  s <- example_sim
  s$data$rating[1] <- NA
  res <- aggregate_simulation(s, group_by = "model", na_rm = FALSE, boot = TRUE,
                              repetitions = 50, seed = 1,
                              ci_lower_bound = NULL, ci_upper_bound = NULL)
  na_model <- as.character(s$data$model[1])
  row <- res[as.character(res$model) == na_model, ]
  expect_true(is.na(row$rating_agg))
  expect_true(is.na(row$rating_se))
  expect_true(is.na(row$rating_ci_lower))
  # Groups without missing values still get an interval
  complete <- names(which(!tapply(s$data$rating, as.character(s$data$model), anyNA)))
  expect_false(anyNA(res$rating_se[as.character(res$model) %in% complete]))
  expect_true(length(complete) > 0)
})

test_that("a multi-value fun is recognized when it returns NA for some values", {
  s <- example_sim
  # mean(x[x > 9]) is NaN: no rating is above 9
  res <- suppressWarnings(aggregate_simulation(
    s, group_by = "model", fun = ~ c(all = mean(x), above_9 = mean(x[x > 9]))))
  expect_true(all(c("rating_agg.all", "rating_agg.above_9") %in% names(res)))
  expect_true(all(is.nan(res$rating_agg.above_9)))
})

test_that("yes/no fields are summarized as the share of TRUE", {
  s <- example_sim
  s$data$high <- s$data$rating > 5
  s$metadata$call_args$response_schema <- ellmer::type_object(
    rating = ellmer::type_integer(), high = ellmer::type_boolean())
  res <- aggregate_simulation(s, group_by = "model", ci_lower_bound = NULL, ci_upper_bound = NULL)
  expect_true("high_agg" %in% names(res))
  m <- as.character(res$model[1])
  vals <- s$data$high[as.character(s$data$model) == m]
  expect_equal(res$high_agg[1], mean(vals, na.rm = TRUE))
})
