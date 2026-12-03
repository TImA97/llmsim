# Helpers of summary.sim_result() and the shared rule for model output columns

test_that("._model_output_cols leaves out package, design, run and criterion columns", {
  joined <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  d <- joined$data
  d$simulation_id <- "s"
  d$label <- "x"
  expect_equal(llmsim:::._model_output_cols(d, joined$metadata), c("rating", "label"))
})

test_that("._get_run_facts gives the overview values of print() and summary()", {
  facts <- llmsim:::._get_run_facts(example_sim$data, example_sim$metadata)
  expect_equal(facts$models,
               paste(sort(unique(example_sim$data$model)), collapse = ", "))
  expect_equal(facts$items, as.character(length(example_sim$metadata$call_args$items)))
  expect_equal(facts$iterations, example_sim$metadata$call_args$iterations)
  # example_sim was made with track_energy: shares per row and a kWh total
  shares <- suppressWarnings(as.numeric(example_sim$data$energy_kwh_share))
  expect_equal(facts$energy_values, shares)
  expect_equal(facts$energy_total, sprintf("%.4f kWh", sum(shares, na.rm = TRUE)))
  # no measured energy: NULL total, one NA per row
  no_energy <- example_sim$data
  no_energy$energy_kwh_share <- NULL
  facts <- llmsim:::._get_run_facts(no_energy, example_sim$metadata)
  expect_null(facts$energy_total)
  expect_equal(facts$energy_values, rep(NA_real_, nrow(no_energy)))
  # stripped items: count from the stored call arguments
  stripped <- llmsim::remove_items(example_sim)
  expect_equal(llmsim:::._get_run_facts(stripped$data, stripped$metadata)$items,
               as.character(length(example_sim$metadata$call_args$items)))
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
  expect_true(any(grepl("Iterations *: 20", out)))
  expect_true(any(grepl("example: 4 levels: no_example, lower_anchor", out, fixed = TRUE)))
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

test_that("._factor_lines shortens long levels and limits their number", {
  lv <- list(example = c("none", strrep("a long level text ", 3)), n = as.character(1:12))
  lines <- llmsim:::._factor_lines(lv, max_labels = 10)
  expect_equal(lines[1], "    example: 2 levels: none, a long level text a lo...")
  expect_match(lines[2], "^    n      : 12 levels: 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, \\.\\.\\.$")
  expect_equal(llmsim:::._factor_lines(lv["n"], max_labels = 0), "    n: 12 levels")
  expect_length(llmsim:::._factor_lines(list()), 0)
})

test_that("._result_factor_levels shows the levels as in the result's columns", {
  lv <- llmsim:::._result_factor_levels(example_sim$data, example_sim$metadata)
  expect_equal(lv$example, c("no_example", "lower_anchor", "upper_anchor", "both_anchors"))
  d <- example_sim$data
  d$example <- as.character(d$example)
  d$example[d$example == "both_anchors"] <- NA
  expect_equal(llmsim:::._result_factor_levels(d, example_sim$metadata)$example,
               c("no_example", "lower_anchor", "upper_anchor"))
})

test_that("print(design) shows texts of short levels and labels of long ones", {
  d <- create_design("Rate {{item}} {{style}} {{ex}}", "a", "m", "",
                     factors = list(style = c("formal", "casual"),
                                    ex = c("", "Examples: a holiday is rated high. ")))
  out <- utils::capture.output(print(d))
  expect_true(any(grepl("style: 2 levels: formal, casual", out, fixed = TRUE)))
  expect_true(any(grepl("ex   : 2 levels: ex_1, ex_2", out, fixed = TRUE)))
  expect_true(any(grepl("style: 2 levels$", utils::capture.output(print(d, max_labels = 0)))))
  expect_error(print(d, max_labels = -1))
})

test_that("summary() shows start and end date of a run that spans several days", {
  r <- example_sim
  r$metadata$start_time <- as.POSIXct("2026-11-13 14:04:39", tz = "UTC")
  r$metadata$end_time <- as.POSIXct("2026-11-15 09:55:42", tz = "UTC")
  out <- utils::capture.output(summary(r))
  expect_true(any(grepl("Run *: 2026-11-13 14:04:39 to 2026-11-15 09:55:42", out)))
})

test_that("summary() lists only factors whose levels were shortened", {
  meta <- list(factor_mappings = list(
    dose = data.frame(id = c("10", "2"), level = c("10", "2")),
    example = data.frame(id = c("ex_1", "ex_2"), level = c(strrep("a", 30), strrep("b", 30)))
  ))
  out <- utils::capture.output(llmsim:::._print_slimmed_factors(meta, is_combined = FALSE))
  expect_true(any(grepl("example", out)))
  expect_false(any(grepl("dose", out)))
  # Nothing shortened: no section
  meta$factor_mappings$example <- NULL
  expect_length(utils::capture.output(llmsim:::._print_slimmed_factors(meta, FALSE)), 0)
})
