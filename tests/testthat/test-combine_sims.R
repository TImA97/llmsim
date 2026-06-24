# --- combine_sims tests ---

make_mock_sim <- function(model, rows, extra_col = NULL) {
  df <- data.frame(
    model = rep(model, rows),
    item_id = 1:rows,
    iteration = rep(1, rows),
    system_prompt = "test",
    temperature = 0.7,
    condition_id = 1,
    number_of_retries = 0,
    seed = 42L
  )
  if (!is.null(extra_col)) {
    df$extra_col <- seq_len(rows)
  }
  structure(
    list(
      data = df,
      metadata = list(
        call = quote(llm_simulation()),
        call_args = list(items = paste0("item_", seq_len(rows)), n_iter = 1),
        call_args_hash = digest::digest(model),
        condition_grid = data.frame(model = model),
        seeds = seq_len(rows) + 100L,
        start_time = as.POSIXct("2025-01-01 10:00:00", tz = "UTC"),
        end_time = as.POSIXct("2025-01-01 10:05:00", tz = "UTC"),
        total_seconds = 300,
        package_version = "0.0.1",
        r_version = R.version.string,
        session_info = as.list(utils::sessionInfo()),
        factor_mappings = list()
      )
    ),
    class = "sim_result"
  )
}

## Basic combine tests

test_that("combines two sim_results with correct row count", {
  a <- make_mock_sim("m1", 5)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(a, b)
  expect_equal(nrow(combined[["data"]]), 8)
})

test_that("simulation_id column exists with correct values", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(a, b)
  expect_true("simulation_id" %in% names(combined[["data"]]))
  expect_equal(unique(combined[["data"]]$simulation_id), c("sim_1", "sim_2"))
})

test_that("named inputs preserve names as simulation_id", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(a, b, names = c("first", "second"))
  expect_equal(unique(combined[["data"]]$simulation_id), c("first", "second"))
})

test_that("accepts list input", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(list(a, b))
  expect_equal(nrow(combined[["data"]]), 6)
  expect_equal(length(unique(combined[["data"]]$simulation_id)), 2)
})

## Metadata merge tests

test_that("metadata fields are lists of length N for combined result", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(a, b)
  meta <- combined[["metadata"]]

  expect_equal(length(meta$call_args), 2)
  expect_equal(length(meta$call), 2)
  expect_equal(length(meta$call_args_hash), 2)
  expect_equal(length(meta$condition_grid), 2)
  expect_equal(length(meta$start_time), 2)
  expect_equal(length(meta$end_time), 2)
  expect_equal(length(meta$total_seconds), 2)
  expect_equal(length(meta$package_version), 2)
  expect_equal(length(meta$r_version), 2)
  expect_equal(length(meta$session_info), 2)
  expect_equal(length(meta$factor_mappings), 2)
})

test_that("seeds are concatenated matching combined data rows", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 4)
  combined <- combine_sims(a, b)
  expect_equal(length(combined[["metadata"]]$seeds), 7)
})

## Column mismatch tests

test_that("errors when columns differ and force_join is FALSE", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3, extra_col = "yes")
  expect_error(combine_sims(a, b), "different column sets")
})

test_that("force_join = TRUE proceeds with column mismatch", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3, extra_col = "yes")
  combined <- combine_sims(a, b, force_join = TRUE)
  expect_equal(nrow(combined[["data"]]), 6)
  expect_true("extra_col" %in% names(combined[["data"]]))
  # Rows from sim_a should have NA for extra_col
  sim_a_rows <- combined[["data"]][combined[["data"]]$simulation_id == "sim_1", ]
  expect_true(all(is.na(sim_a_rows$extra_col)))
})

## Validation tests

test_that("errors on non-sim_result input", {
  expect_error(combine_sims(data.frame(x = 1), data.frame(x = 2)), "sim_result")
})

test_that("errors on single input", {
  a <- make_mock_sim("m1", 3)
  expect_error(combine_sims(a))
})

## Print and summary tests

test_that("print.sim_result works on combined result without error", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(a, b)
  expect_output(print(combined))
})

test_that("summary.sim_result works on combined result without error", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_sims(a, b)
  expect_output(summary(combined))
})
