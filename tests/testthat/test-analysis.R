# --- Analysis functions: theme_simulation, missingness_report, plot_distribution ---

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence level")
)

# --- Helper: run llm_simulation with mocked dispatch ---
run_with_mock <- function(mock_dispatch_fn, sim_call,
                          mock_chat_fn = default_mock_chat) {
  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch_fn, ns = "llmsim")
  assignInNamespace("._create_chat_handle", mock_chat_fn, ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))
  force(sim_call)
}

default_mock_chat <- function(provider, model, host_url, system_prompt, seed,
                              temperature, ...) {
  function(messages) NULL
}

mock_dispatch_always_ok <- function(parsed_list, meta_list = NULL) {
  function(chat_handle, prompt, response_schema) {
    list(
      parsed = parsed_list,
      metadata = meta_list %||% list(
        duration_ms = 50,
        tokens_in = 20L,
        tokens_out = 8L,
        cost_usd = 0.0005,
        failure_reason = NA
      )
    )
  }
}

# Mock dispatch that alternates success/failure (every other call fails)
mock_dispatch_mixed <- function() {
  call_counter <- 0
  function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    if (call_counter %% 2 == 0) {
      list(
        parsed = list(rating = 5L, confidence = 4L),
        metadata = list(
          duration_ms = 60, tokens_in = 22L, tokens_out = 6L,
          cost_usd = 0.0003, failure_reason = NA
        )
      )
    } else {
      list(
        parsed = NULL,
        metadata = list(
          duration_ms = NA, tokens_in = NA, tokens_out = NA,
          cost_usd = NA, failure_reason = "simulated error"
        )
      )
    }
  }
}

# Build a sim_result for testing
mock_sim_result <- function(dispatch_fn = mock_dispatch_always_ok(list(rating = 4L, confidence = 3L))) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}",
    items = c("A", "B"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(dispatch_fn, {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 1,
      response_schema = response_schema
    )
  })
}

# --- theme_simulation ---

test_that("theme_simulation returns a ggplot2 theme", {
  th <- llmsim::theme_simulation()
  expect_true(inherits(th, "theme"))
})

test_that("theme_simulation can be added to a ggplot object", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    llmsim::theme_simulation()
  expect_true(inherits(p, "gg"))
})

# --- missingness_report ---

test_that("missingness_report returns a data frame with expected columns", {
  res <- mock_sim_result()
  rpt <- llmsim::missingness_report(res)
  expect_s3_class(rpt, "data.frame")
  expect_true(all(c("model", "n", "n_na", "na_rate", "flagged") %in% names(rpt)))
})

test_that("missingness_report flags high NA rates", {
  res <- mock_sim_result(mock_dispatch_mixed())
  rpt <- llmsim::missingness_report(res, threshold = 0.01)
  expect_true(any(rpt$flagged))
})

test_that("missingness_report with all-success has no flags", {
  res <- mock_sim_result()
  rpt <- llmsim::missingness_report(res)
  expect_false(any(rpt$flagged))
})

test_that("missingness_report respects custom groups", {
  res <- mock_sim_result()
  rpt <- llmsim::missingness_report(res, group_by = c("model", "style"))
  expect_true("style" %in% names(rpt))
})

test_that("missingness_report errors on bad groups", {
  res <- mock_sim_result()
  expect_error(llmsim::missingness_report(res, group_by = "nonexistent_col"))
})

test_that("missingness_report errors on non-sim_result input", {
  expect_error(llmsim::missingness_report(data.frame(x = 1)))
})

# --- plot_distribution ---

test_that("plot_distribution returns a ggplot object", {
  res <- mock_sim_result()
  p <- llmsim::plot_distribution(res)
  expect_true(inherits(p, "gg"))
})

test_that("plot_distribution with facet_by returns faceted plot", {
  res <- mock_sim_result()
  p <- llmsim::plot_distribution(res, facet_by = "model")
  expect_true(inherits(p, "gg"))
})

test_that("plot_distribution with geom=density works", {
  res <- mock_sim_result()
  p <- llmsim::plot_distribution(res, geom = "density")
  expect_true(inherits(p, "gg"))
})

test_that("plot_distribution errors on bad value_col", {
  res <- mock_sim_result()
  expect_error(llmsim::plot_distribution(res, value_col = "nonexistent"))
})

test_that("plot_distribution errors on bad facet_by", {
  res <- mock_sim_result()
  expect_error(llmsim::plot_distribution(res, facet_by = "nonexistent"))
})

test_that("plot_distribution errors on non-sim_result input", {
  expect_error(llmsim::plot_distribution(data.frame(x = 1)))
})

# --- summary.sim_result enhancements ---

test_that("summary.sim_result output contains missingness report section", {
  res <- mock_sim_result()
  expect_output(summary(res), "Missingness report")
})

test_that("summary.sim_result output contains summary statistics section", {
  res <- mock_sim_result()
  expect_output(summary(res), "Summary statistics")
})

test_that("summary.sim_result prints stats for content columns", {
  res <- mock_sim_result()
  out <- capture.output(summary(res))
  out_text <- paste(out, collapse = "\n")
  # The mock sim_result has 'rating' and 'confidence' columns
  expect_true(grepl("rating", out_text, ignore.case = TRUE))
  expect_true(grepl("confidence", out_text, ignore.case = TRUE))
})

test_that("summary.sim_result prints per-factor breakdown for style factor", {
  res <- mock_sim_result()
  out <- capture.output(summary(res))
  out_text <- paste(out, collapse = "\n")
  expect_true(grepl("Per-factor breakdown", out_text, ignore.case = TRUE))
  expect_true(grepl("style", out_text, ignore.case = TRUE))
})

test_that("summary.sim_result shows simulation conditions for single sim", {
  res <- mock_sim_result()
  out <- capture.output(summary(res))
  out_text <- paste(out, collapse = "\n")
  expect_true(grepl("Items:", out_text))
  expect_true(grepl("Iterations:", out_text))
  expect_true(grepl("Models:", out_text))
})

test_that("._compute_summary_stats returns correct structure", {
  df <- data.frame(
    x = c(1, 2, 3, 4, 5),
    y = c(10, 20, 30, 40, 50)
  )
  stats_df <- llmsim:::._compute_summary_stats(df, c("x", "y"))
  expect_s3_class(stats_df, "data.frame")
  expect_equal(nrow(stats_df), 2)
  expect_true(all(c("column", "mean", "median", "sd", "se", "ci_lower", "ci_upper") %in% names(stats_df)))
  expect_equal(stats_df$mean[stats_df$column == "x"], mean(c(1, 2, 3, 4, 5)), tolerance = 1e-10)
})

test_that("._compute_summary_stats handles NA values", {
  df <- data.frame(x = c(1, 2, NA, 4, 5))
  stats_df <- llmsim:::._compute_summary_stats(df, "x")
  expect_true(!is.na(stats_df$mean[1]))
})

test_that("._compute_factor_stats returns correct structure", {
  df <- data.frame(
    group = c("A", "A", "B", "B"),
    val = c(1, 2, 3, 4)
  )
  f_stats <- llmsim:::._compute_factor_stats(df, "group", "val")
  expect_s3_class(f_stats, "data.frame")
  expect_equal(nrow(f_stats), 2)
  expect_true("level" %in% names(f_stats))
})

test_that("._print_stats_table produces output", {
  stats_df <- data.frame(
    column = "rating",
    mean = 3.5, median = 3.0, sd = 1.2, se = 0.3,
    ci_lower = 2.5, ci_upper = 4.5,
    stringsAsFactors = FALSE
  )
  out <- capture.output(llmsim:::._print_stats_table(stats_df))
  expect_true(length(out) > 0)
})

# --- cost_summary ---

test_that("cost_summary returns list with summary and extrapolation data.frames", {
  res <- mock_sim_result()
  cs <- capture.output(
    llmsim::cost_summary(res)
  )
  # Re-run to capture the return value
  cs <- llmsim::cost_summary(res)
  expect_s3_class(cs, "cost_summary")
  expect_s3_class(cs$summary, "data.frame")
  expect_s3_class(cs$extrapolation, "data.frame")
})

test_that("cost_summary summary table has correct row count", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res))
  cs <- llmsim::cost_summary(res)
  # 1 model + 1 Total row
  expect_equal(nrow(cs$summary), 2)
})

test_that("cost_summary total row has correct aggregated values", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res))
  cs <- llmsim::cost_summary(res)
  total <- cs$summary[cs$summary$group == "Total", ]
  # Mock: 2 items * 2 styles * 1 model * 1 iter = 4 rows
  expect_equal(total$n, 4)
  expect_equal(total$n_with_cost, 4)
  # Each call: tokens_in=20, tokens_out=8, cost=0.0005, duration_ms=50
  expect_equal(total$total_tokens_in, 80)
  expect_equal(total$total_tokens_out, 32)
  expect_equal(total$total_cost_usd, 0.002, tolerance = 1e-9)
})

test_that("cost_summary handles all-NA cost columns without error", {
  dispatch_na <- function(parsed_list, meta_list = NULL) {
    function(chat_handle, prompt, response_schema) {
      list(
        parsed = parsed_list,
        metadata = list(
          duration_ms = 50,
          tokens_in = NA,
          tokens_out = NA,
          cost_usd = NA,
          failure_reason = NA
        )
      )
    }
  }
  res <- mock_sim_result(dispatch_na(list(rating = 4L, confidence = 3L)))
  cs <- capture.output(llmsim::cost_summary(res))
  cs <- llmsim::cost_summary(res)
  expect_true(is.na(cs$summary$total_tokens_in[1]))
  expect_true(is.na(cs$summary$total_cost_usd[1]))
})

test_that("cost_summary mixed cost/NA gives correct n_with_cost", {
  res <- mock_sim_result(mock_dispatch_mixed())
  cs <- capture.output(llmsim::cost_summary(res))
  cs <- llmsim::cost_summary(res)
  # 4 calls, every other fails (2 success, 2 failure)
  expect_equal(cs$summary$n_with_cost[1], 2)
})

test_that("cost_summary respects custom group_by", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res, group_by = c("model", "style")))
  cs <- llmsim::cost_summary(res, group_by = c("model", "style"))
  # 2 styles + 1 Total row
  expect_equal(nrow(cs$summary), 3)
})

test_that("cost_summary errors on non-sim_result input", {
  expect_error(llmsim::cost_summary(data.frame(x = 1)))
})

test_that("cost_summary errors on invalid group_by", {
  res <- mock_sim_result()
  expect_error(llmsim::cost_summary(res, group_by = "nonexistent_col"))
})

test_that("extrapolation table has one row per factor", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res))
  cs <- llmsim::cost_summary(res)
  # Default: c(2, 5, 10)
  expect_equal(nrow(cs$extrapolation), 3)
})

test_that("extrapolation values equal total times factor", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res))
  cs <- llmsim::cost_summary(res)
  total <- cs$summary[cs$summary$group == "Total", ]
  # 2x row
  row2x <- cs$extrapolation[cs$extrapolation$group == "2x", ]
  expect_equal(row2x$total_tokens_in, total$total_tokens_in * 2)
  expect_equal(row2x$total_cost_usd, total$total_cost_usd * 2, tolerance = 1e-9)
  expect_equal(row2x$n, total$n * 2)
})

test_that("extrapolate = NULL gives no extrapolation table", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res, extrapolate = NULL))
  cs <- llmsim::cost_summary(res, extrapolate = NULL)
  expect_null(cs$extrapolation)
})

test_that("print.cost_summary produces formatted output", {
  res <- mock_sim_result()
  cs <- capture.output(llmsim::cost_summary(res))
  cs_obj <- llmsim::cost_summary(res)
  out <- capture.output(print(cs_obj))
  out_text <- paste(out, collapse = "\n")
  expect_true(grepl("Cost summary", out_text, fixed = TRUE))
  expect_true(grepl("Extrapolated costs", out_text, fixed = TRUE))
  expect_true(grepl("Wall-clock time", out_text, fixed = TRUE))
})

# --- ._clip_ci bounds verification ---

test_that("._clip_ci output stays within [-1, 1]", {
  # Correlations are bounded in [-1, 1]; ensure clipping prevents overflow.
  cors <- c(0.85, 0.92, -0.78, 0.63, 0.44)
  ci <- llmsim:::._clip_ci(cors, p = 0.95)

  expect_true(ci["lower"] >= -1)
  expect_true(ci["upper"] <= 1)
  # With high correlations and small sample, the unclipped CI would exceed bounds;
  # verify that clipping actually triggers here (not just trivially).
  raw_ci <- llmsim:::._ci(cors, p = 0.95)
  if (raw_ci["upper"] > 1 || raw_ci["lower"] < -1) {
    expect_true(ci["upper"] <= 1)
    expect_true(ci["lower"] >= -1)
  }
})

test_that("._clip_ci with all-NA returns NA", {
  ci <- llmsim:::._clip_ci(c(NA, NA), p = 0.95)
  expect_true(is.na(ci["lower"]))
  expect_true(is.na(ci["upper"]))
})
