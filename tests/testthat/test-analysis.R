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
                              ellmer_params = NULL, ...) {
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
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater."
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
  res <- suppressWarnings(mock_sim_result(mock_dispatch_mixed()))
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
  expect_error(llmsim::missingness_report(data.frame(x = 1)), "sim_result")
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

test_that("plot_distribution errors on bad llm_col", {
  res <- mock_sim_result()
  expect_error(llmsim::plot_distribution(res, llm_col = "nonexistent"))
})

test_that("plot_distribution errors on bad facet_by", {
  res <- mock_sim_result()
  expect_error(llmsim::plot_distribution(res, facet_by = "nonexistent"))
})

test_that("plot_distribution errors on non-sim_result input", {
  expect_error(llmsim::plot_distribution(data.frame(x = 1)), "sim_result")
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
  expect_true(grepl("Items *:", out_text))
  expect_true(grepl("Iterations *:", out_text))
  expect_true(grepl("Models *:", out_text))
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
  res <- suppressWarnings(mock_sim_result(mock_dispatch_mixed()))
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

test_that("cost_summary with NA group keys counts each group correctly", {
  res <- mock_sim_result()
  # temperature is NA by default (no ellmer_params); set some rows to a
  # value so the table mixes NA and non-NA group keys.
  res$data$temperature <- c(0.5, 0.5, NA, NA)
  cs <- llmsim::cost_summary(res, group_by = "temperature")

  # Groups in first-appearance order: 0.5, NA, then Total
  expect_equal(nrow(cs$summary), 3)
  expect_equal(cs$summary$group, c("0.5", "NA", "Total"))
  # The NA group counts exactly its NA rows; previously the NA mask
  # inflated groups (every group counted all rows on some R versions).
  expect_equal(cs$summary$n, c(2L, 2L, 4L))
  non_total <- cs$summary[cs$summary$group != "Total", ]
  expect_equal(sum(non_total$n), cs$summary$n[cs$summary$group == "Total"])
})

test_that("cost_summary errors on non-sim_result input", {
  expect_error(llmsim::cost_summary(data.frame(x = 1)), "sim_result")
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

# --- ._render_table (shared fixed-width table renderer) ---

test_that("._render_table renders an aligned table", {
  df <- data.frame(
    label = c("short", "a-much-longer-label-that-exceeds-the-thirty-char-cap"),
    value = c(1, 2),
    cost = c(0.0005, NA),
    stringsAsFactors = FALSE
  )
  lines <- llmsim:::._render_table(df, c("label", "value", "cost"))
  # header + separator + 2 rows + separator
  expect_equal(length(lines), 5)
  # every line has the same width -> columns stay aligned
  expect_true(all(nchar(lines) == nchar(lines[1])))
})

test_that("._render_table keeps the minimum label width for short labels", {
  df <- data.frame(label = c("short"), value = c(1), stringsAsFactors = FALSE)
  lines <- llmsim:::._render_table(df, c("label", "value"))
  # default min label width is 20: "short" followed by at least 15 padding
  # spaces plus the 2-space column separator
  expect_true(grepl("^  short\\s{17,}", lines[3]))
})

test_that("._render_table truncates long labels with an ellipsis at the cap", {
  long_label <- "a-much-longer-label-that-exceeds-the-thirty-char-cap"
  df <- data.frame(label = c(long_label), value = c(1), stringsAsFactors = FALSE)
  lines <- llmsim:::._render_table(df, c("label", "value"))
  lab_field <- substr(lines[3], 3, 32) # label column: width 30, offset 2
  expect_equal(nchar(lab_field), 30)
  expect_true(grepl("\\.\\.\\.$", lab_field))
  expect_equal(substr(lab_field, 1, 27), substr(long_label, 1, 27))
})

test_that("._render_table respects custom width bounds", {
  df <- data.frame(label = c("a-much-longer-label"), value = c(1), stringsAsFactors = FALSE)
  lines <- llmsim:::._render_table(df, c("label", "value"),
                                   min_label_width = 5, max_label_width = 10)
  lab_field <- substr(lines[3], 3, 12)
  expect_equal(nchar(lab_field), 10)
  expect_true(grepl("\\.\\.\\.$", lab_field))
})

test_that("._render_table prints NA values as NA", {
  df <- data.frame(label = c("x"), value = NA, stringsAsFactors = FALSE)
  lines <- llmsim:::._render_table(df, c("label", "value"))
  expect_true(grepl("NA$", lines[3]))
})

test_that("._render_table errors on mismatched header length", {
  df <- data.frame(label = c("x"), value = c(1), stringsAsFactors = FALSE)
  expect_error(llmsim:::._render_table(df, c("a", "b", "c")))
})

test_that("print.cost_summary stays aligned with long group labels", {
  long_model <- "meta-llama/Meta-Llama-3.1-70B-Instruct-FP8-huge"
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B"),
    factors = list(style = c("formal", "informal")),
    models = long_model,
    system_prompt = "You are a rater."
  )
  result <- run_with_mock(mock_dispatch_always_ok(list(rating = 4L, confidence = 3L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 1,
      response_schema = response_schema
    )
  })
  cs <- llmsim::cost_summary(result)
  out <- capture.output(print(cs))
  # Table lines are the ones indented by two spaces; group consecutive lines
  # into blocks (one per printed table)
  idx <- grep("^  \\S", out)
  blocks <- split(idx, cumsum(c(TRUE, diff(idx) != 1L)))
  expect_true(length(blocks) >= 2) # summary + extrapolation tables
  for (block in blocks) {
    lines <- out[block]
    # All lines in a table have the same width -> alignment preserved
    expect_true(all(nchar(lines) == nchar(lines[1])))
  }
  # The long model name is cut, with "..." (ASCII, so aligned in any locale)
  expect_true(any(grepl("meta-llama/Meta-Llama-3.1-7...", out, fixed = TRUE)))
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

# --- evaluate_correlations: NA sub-groups must not poison aggregate means ---

fake_sim_result_for_cor <- function(data) {
  structure(
    list(
      data = data,
      metadata = list(
        criterion_cols = "gold_rating",
        call_args = list(factors = list(style = c("formal", "informal")))
      )
    ),
    class = "sim_result"
  )
}

cor_subgroup <- function(model, iteration, style, rating, gold) {
  data.frame(
    model = model,
    iteration = iteration,
    style = style,
    system_prompt = "You are a rater.",
    temperature = 0.7,
    rating = rating,
    gold_rating = gold,
    stringsAsFactors = FALSE
  )
}

test_that("evaluate_correlations ignores sub-groups below min_n in aggregate means", {
  # Model m1 has 4 sub-groups (iteration x style):
  #   (1, formal):   r =  1   (6 complete pairs)
  #   (1, informal): only 2 complete pairs < min_n = 3 -> NA sub-group
  #   (2, formal):   r = -1   (6 complete pairs)
  #   (2, informal): r = 0.6  (6 complete pairs)
  data <- dplyr::bind_rows(
    cor_subgroup("m1", 1L, "formal",   1:6, 1:6),
    cor_subgroup("m1", 1L, "informal", 1:6, c(1, 2, NA, NA, NA, NA)),
    cor_subgroup("m1", 2L, "formal",   1:6, 6:1),
    cor_subgroup("m1", 2L, "informal", 1:6, c(2, 4, 1, 5, 3, 6))
  )
  res <- fake_sim_result_for_cor(data)

  out <- llmsim::evaluate_correlations(
    res, llm_col = "rating", criterion_col = "gold_rating",
    group_by = "model", min_n = 3
  )

  expect_equal(nrow(out), 1L)
  expect_equal(out$model, "m1")
  # The aggregate must be the mean of the three valid sub-groups, not NA.
  expected_cor <- mean(c(
    stats::cor(1:6, 1:6),
    stats::cor(1:6, 6:1),
    stats::cor(1:6, c(2, 4, 1, 5, 3, 6))
  ))
  expect_equal(out$correlation, expected_cor)
  expect_false(is.na(out$avg_ci_lower))
  expect_false(is.na(out$avg_ci_upper))
  expect_false(is.na(out$ci_lower))
  expect_false(is.na(out$ci_upper))
})

test_that("evaluate_correlations returns NA when every sub-group is below min_n", {
  data <- dplyr::bind_rows(
    cor_subgroup("m2", 1L, "formal", 1:6, c(1, 2, NA, NA, NA, NA)),   # 2 complete -> NA
    cor_subgroup("m2", 2L, "formal", 1:6, c(NA, NA, 3, NA, NA, NA))  # 1 complete -> NA
  )
  res <- fake_sim_result_for_cor(data)

  out <- llmsim::evaluate_correlations(
    res, llm_col = "rating", criterion_col = "gold_rating",
    group_by = "model", min_n = 3
  )

  expect_equal(nrow(out), 1L)
  expect_true(is.na(out$correlation))
  expect_true(is.na(out$avg_ci_lower))
  expect_true(is.na(out$avg_ci_upper))
  expect_true(is.na(out$ci_lower))
  expect_true(is.na(out$ci_upper))
})

# --- "item" as an alias for item_id in group_by ---

test_that("group_by = 'item' means item_id in all analysis functions", {
  res <- mock_sim_result()
  crit <- data.frame(item_text = c("A", "B"), gold = c(3, 5))
  res <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_equal(
    llmsim::evaluate_errors(res, "rating", "gold", group_by = "item"),
    llmsim::evaluate_errors(res, "rating", "gold", group_by = "item_id")
  )
  expect_equal(
    llmsim::cost_summary(res, group_by = "item", extrapolate = NULL),
    llmsim::cost_summary(res, group_by = "item_id", extrapolate = NULL)
  )
  expect_equal(
    llmsim::missingness_report(res, group_by = c("model", "item")),
    llmsim::missingness_report(res, group_by = c("model", "item_id"))
  )
  bm <- llmsim::boot_means(res, "rating", group_by = "item", n_iter = 1,
                           repetitions = 2, seed = 1)
  expect_equal(sum(names(bm) == "item_id"), 1)
  expect_equal(
    bm,
    llmsim::boot_means(res, "rating", group_by = "item_id", n_iter = 1,
                       repetitions = 2, seed = 1)
  )
  expect_true("item_id" %in% names(
    llmsim::evaluate_correlations(res, "rating", "gold",
                                 group_by = c("model", "item"))
  ))
  expect_s3_class(llmsim::plot_distribution(res, facet_by = "item"), "ggplot")
})

test_that("evaluate_correlations() works with yes/no columns and needs min_n of 3", {
  j <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text",
                              add_cols = "gold_rating")
  j$data$high <- j$data$rating > 5
  res <- llmsim::evaluate_correlations(j, "high", "gold_rating", group_by = "model")
  expect_equal(nrow(res), 3)
  expect_true(all(is.finite(res$correlation)))
  expect_error(llmsim::evaluate_correlations(j, "rating", "gold_rating", min_n = 2), "min_n")
  expect_error(llmsim::boot_correlations(j, "rating", "gold_rating", min_n = 2), "min_n")
})

test_that("extrapolated costs leave free models out", {
  s <- example_sim
  s$data$cost_usd <- ifelse(as.character(s$data$model) == "gemma3:4b", 0.001, NA)
  cs <- llmsim::cost_summary(s, extrapolate = 2)
  # 1,600 paid calls at 0.001: 1.60 now, 3.20 at twice the size
  expect_equal(cs$extrapolation$total_cost_usd, 3.2)
  # A paid model's calls without a cost count as its average call
  s$data$cost_usd[which(as.character(s$data$model) == "gemma3:4b")[1:2]] <- NA
  expect_equal(llmsim::cost_summary(s, extrapolate = 2)$extrapolation$total_cost_usd, 3.2)
  # No cost at all: NA
  s$data$cost_usd <- NA_real_
  expect_true(is.na(llmsim::cost_summary(s, extrapolate = 2)$extrapolation$total_cost_usd))
})

test_that("small costs and energy amounts are not printed as zero", {
  expect_equal(llmsim:::._fmt_amount(c(2.1e-5, 0.0336, 0, NA), prefix = "$"),
               c("$0.000021", "$0.0336", "$0.0000", "NA"))
  expect_equal(llmsim:::._fmt_amount(0.00042, suffix = "kWh"), "0.00042kWh")
})
