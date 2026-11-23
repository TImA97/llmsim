# Helpers of summary.sim_result() and the shared rule for model output columns

test_that("._model_output_cols leaves out package, design, run and criterion columns", {
  joined <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  d <- joined$data
  d$simulation_id <- "s"
  d$label <- "x"
  expect_equal(llmsim:::._model_output_cols(d, joined$metadata), c("rating", "label"))
})

test_that("._print_out_of_range reports rejected answers only when there are some", {
  clean <- example_sim$data
  clean$failure_reason <- NA_character_
  expect_silent(llmsim:::._print_out_of_range(clean))
  ranged <- suppressMessages(llmsim::apply_value_range(example_sim, list(rating = c(2, 8))))
  expect_output(llmsim:::._print_out_of_range(ranged$data),
                "Values outside value_range: \\d+ of 4800 calls")
})

test_that("._remove_outliers_with_note removes outliers and says how many", {
  d <- example_sim$data
  d$rating[1] <- 900L
  expect_output(out <- llmsim:::._remove_outliers_with_note(d, "rating", 10),
                "Outliers removed: 1 row \\(value was > 10.0 SD")
  expect_equal(nrow(out), nrow(d) - 1)
  expect_silent(llmsim:::._remove_outliers_with_note(example_sim$data, "rating", 10))
})

test_that("._print_slimmed_factors lists slimmed factors, per run when combined", {
  expect_output(llmsim:::._print_slimmed_factors(example_sim$metadata, FALSE),
                "Slimmed factors .*\n  example +4 levels")
  combined <- llmsim::combine_simulations(example_sim, example_sim)
  out <- utils::capture.output(llmsim:::._print_slimmed_factors(combined$metadata, TRUE))
  expect_equal(sum(grepl("^Slimmed factors \\(sim \\d\\)", out)), 2)
  expect_silent(llmsim:::._print_slimmed_factors(list(factor_mappings = list()), FALSE))
})

test_that("._print_run_overview shows the design of a single run", {
  out <- utils::capture.output(llmsim:::._print_run_overview(example_sim$data, example_sim$metadata))
  expect_true(any(grepl("Iterations: 20", out)))
  expect_true(any(grepl("example:      4 levels", out, fixed = TRUE)))
})

# --- helpers of cost_summary() ------------------------------------------------

test_that("._group_mask matches NA keys and never returns NA", {
  d <- data.frame(model = c("a", "a", "b", NA), temp = c(0.5, NA, 0.5, 0.5))
  m <- llmsim:::._group_mask(d, c("model", "temp"), data.frame(model = "a", temp = 0.5))
  expect_equal(m, c(TRUE, FALSE, FALSE, FALSE))
  m_na <- llmsim:::._group_mask(d, "temp", data.frame(temp = NA))
  expect_equal(m_na, c(FALSE, TRUE, FALSE, FALSE))
  expect_false(anyNA(llmsim:::._group_mask(d, "model", data.frame(model = "b"))))
})

test_that("._cost_row sums and averages, with NA when nothing is reported", {
  rows <- data.frame(cost_usd = c(0.1, NA, 0.3), tokens_in = 1:3, tokens_out = NA_integer_,
                     duration_ms = c(1000, 2000, NA), energy_kwh_share = NA_real_)
  r <- llmsim:::._cost_row("g", rows)
  expect_equal(r$n, 3)
  expect_equal(r$n_with_cost, 2)
  expect_equal(r$total_cost_usd, 0.4)
  expect_equal(r$mean_cost_usd, 0.2)
  expect_equal(r$total_tokens_in, 6)
  expect_true(is.na(r$total_tokens_out))
  expect_true(is.na(r$total_energy_kwh))
  expect_equal(c(r$total_duration_s, r$mean_duration_s), c(3, 1.5))
  none <- llmsim:::._cost_row("g", rows[0, ])
  expect_equal(none$n, 0)
  expect_true(is.na(none$total_duration_s))
})

test_that("._extrapolate_costs scales totals and fills in missing costs", {
  total <- data.frame(group = "Total", n = 10, n_with_cost = 5, total_tokens_in = 100,
                      total_tokens_out = NA_real_, total_cost_usd = 0.5, mean_cost_usd = 0.1,
                      total_energy_kwh = 0.01, total_duration_s = 20, mean_duration_s = 2)
  ex <- llmsim:::._extrapolate_costs(total, c(2, 10))
  expect_equal(ex$group, c("2x", "10x"))
  expect_equal(ex$n, c(20, 100))
  # calls without cost count with the mean cost: 0.1 x 10 calls x factor
  expect_equal(ex$total_cost_usd, c(2, 10))
  expect_true(all(is.na(ex$total_tokens_out)))
  expect_equal(ex$mean_duration_s, c(2, 2))
})

test_that("cost_summary() prints counts with a comma between thousands", {
  out <- utils::capture.output(print(llmsim::cost_summary(example_sim, extrapolate = NULL)))
  total <- grep("^  Total", out, value = TRUE)
  expect_match(total, " 4,800 ")
  expect_false(grepl("[0-9] [0-9]{3}\\b", total))
})
