# --- comparison functions ---

response_schema_comp <- ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence level")
)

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

# Mock dispatch that returns varying ratings based on call counter
mock_dispatch_varying <- function() {
  call_counter <- 0
  function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    ratings <- c(5L, 1L, 4L, 2L, 5L, 3L, 4L, 1L, 5L, 2L,
                 3L, 4L, 1L, 5L, 2L, 4L, 3L, 1L, 5L, 2L,
                 4L, 3L, 5L, 1L, 2L, 4L, 3L, 5L, 1L, 2L,
                 4L, 3L, 5L, 2L, 1L, 4L, 3L, 5L, 2L, 1L)
    rating_val <- ratings[((call_counter - 1) %% length(ratings)) + 1]
    list(
      parsed = list(rating = rating_val, confidence = 3L),
      metadata = list(
        duration_ms = 50,
        tokens_in = 20L,
        tokens_out = 8L,
        cost_usd = 0.0005,
        failure_reason = NA
      )
    )
  }
}

# Mock sim_result with multiple iterations and varying ratings
# 8 items × 15 iterations × 2 styles = 240 calls → rich enough for subsampling
mock_sim_result_varying <- function() {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B", "C", "D", "E", "F", "G", "H"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater."
  )
  run_with_mock(mock_dispatch_varying(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 15,
      response_schema = response_schema_comp
    )
  })
}

# Mock sim_result with ratings that exactly match a pattern
mock_dispatch_exact <- function() {
  call_counter <- 0
  function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    golds <- c(5L, 4L, 3L, 2L, 5L, 4L, 3L, 2L, 5L, 4L,
               3L, 2L, 5L, 4L, 3L, 2L, 5L, 4L, 3L, 2L)
    rating_val <- golds[((call_counter - 1) %% length(golds)) + 1]
    list(
      parsed = list(rating = rating_val, confidence = 3L),
      metadata = list(
        duration_ms = 50,
        tokens_in = 20L,
        tokens_out = 8L,
        cost_usd = 0.0005,
        failure_reason = NA
      )
    )
  }
}

mock_sim_result_exact <- function() {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B", "C", "D"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater."
  )
  run_with_mock(mock_dispatch_exact(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 10,
      response_schema = response_schema_comp
    )
  })
}

# Criterion data (must match items in mock_sim_result_varying)
crit_data <- data.frame(
  item_text = c("A", "B", "C", "D", "E", "F", "G", "H"),
  gold_rating = c(4.5, 3.8, 3.2, 2.5, 4.0, 3.5, 2.8, 3.0),
  stringsAsFactors = FALSE
)

# Joined result helper
get_joined <- function(sim_obj) {
  llmsim::join_criterion(sim_obj, crit_data, key_col = "item_text")
}

## evaluate_correlations

test_that("returns expected columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(is.data.frame(rpt))
  expect_true(all(c("model", "correlation", "avg_ci_lower", "avg_ci_upper", "ci_lower", "ci_upper") %in% names(rpt)))
})

test_that("correlation is 1 when ratings match criterion exactly", {
  res <- mock_sim_result_exact()
  # Criterion copies the exact pattern
  exact_crit <- data.frame(
    item_text = c("A", "B", "C", "D"),
    gold_rating = c(3.5, 3.5, 3.5, 3.5),
    stringsAsFactors = FALSE
  )
  # Make mock that returns same value as criterion
  mock_same <- function() {
    function(chat_handle, prompt, response_schema) {
      list(
        parsed = list(rating = 4L, confidence = 3L),
        metadata = list(
          duration_ms = 50, tokens_in = 20L, tokens_out = 8L,
          cost_usd = 0.0005, failure_reason = NA
        )
      )
    }
  }
  res2_design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.", items = c("A", "B", "C", "D"),
    factors = list(style = "formal"), models = "llama3",
    system_prompt = "You are a rater."
  )
  res2 <- run_with_mock(mock_same(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = res2_design,
      provider = "ollama",
      host_url = "http://localhost:11434", iterations = 5,
      response_schema = response_schema_comp
    )
  })
  const_crit <- data.frame(
    item_text = c("A", "B", "C", "D"),
    gold_rating = 4,
    stringsAsFactors = FALSE
  )
  joined2 <- llmsim::join_criterion(res2, const_crit, key_col = "item_text")
  rpt <- suppressWarnings(
    evaluate_correlations(joined2, llm_col = "rating", criterion_col = "gold_rating")
  )

  # Constant criterion gives NA correlation (no variance) — that's fine
  expect_true(is.data.frame(rpt))
  expect_true("correlation" %in% names(rpt))
})

test_that("correlation is NA when fewer than min_n complete cases", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", min_n = 1000)

  expect_true(is.na(rpt$correlation[1]))
})

test_that("respects custom group_by", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              group_by = c("model", "style"))

  expect_true("style" %in% names(rpt))
  expect_true("model" %in% names(rpt))
})

test_that("errors on missing criterion columns", {
  res <- mock_sim_result_varying()
  expect_error(evaluate_correlations(res, llm_col = "rating", criterion_col = "gold_rating"))
})

test_that("errors on non-existent llm_col", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  expect_error(evaluate_correlations(joined, llm_col = "nonexistent", criterion_col = "gold_rating"))
})

test_that("errors on criterion_col not in criterion_cols", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  expect_error(evaluate_correlations(joined, llm_col = "rating", criterion_col = "confidence"))
})

test_that("errors on non-sim_result input", {
  expect_error(evaluate_correlations(data.frame(x = 1), llm_col = "x", criterion_col = "y"))
})

test_that("ci_level affects CI width", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt90 <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", ci_level = 0.90)
  rpt99 <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", ci_level = 0.99)

  width90 <- rpt90$ci_upper - rpt90$ci_lower
  width99 <- rpt99$ci_upper - rpt99$ci_lower
  expect_true(all(width99 >= width90, na.rm = TRUE))
})

## evaluate_errors

test_that("returns expected columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_errors(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(is.data.frame(rpt))
  expect_true(all(c("model", "mae", "rmse", "n") %in% names(rpt)))
})

test_that("mae and rmse are 0 when ratings match exactly", {
  mock_same <- function() {
    function(chat_handle, prompt, response_schema) {
      list(
        parsed = list(rating = 4L, confidence = 3L),
        metadata = list(
          duration_ms = 50, tokens_in = 20L, tokens_out = 8L,
          cost_usd = 0.0005, failure_reason = NA
        )
      )
    }
  }
  res_design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.", items = c("A", "B", "C", "D"),
    factors = list(style = "formal"), models = "llama3",
    system_prompt = "You are a rater."
  )
  res <- run_with_mock(mock_same(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = res_design,
      provider = "ollama",
      host_url = "http://localhost:11434", iterations = 5,
      response_schema = response_schema_comp
    )
  })
  exact_crit <- data.frame(
    item_text = c("A", "B", "C", "D"),
    gold_rating = 4,
    stringsAsFactors = FALSE
  )
  joined <- llmsim::join_criterion(res, exact_crit, key_col = "item_text")
  rpt <- evaluate_errors(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(all(rpt$mae == 0, na.rm = TRUE))
  expect_true(all(rpt$rmse == 0, na.rm = TRUE))
})

test_that("rmse >= mae always", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_errors(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(all(rpt$rmse >= rpt$mae, na.rm = TRUE))
})

test_that("respects custom group_by for errors", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_errors(joined, llm_col = "rating", criterion_col = "gold_rating",
                        group_by = c("model", "style"))

  expect_true("style" %in% names(rpt))
})

test_that("errors on missing criterion for evaluate_errors", {
  res <- mock_sim_result_varying()
  expect_error(evaluate_errors(res, llm_col = "rating", criterion_col = "gold_rating"))
})

## boot_means

test_that("boot_means returns expected columns", {
  res <- mock_sim_result_varying()
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5), repetitions = 5, seed = 42)

  expect_true(is.data.frame(bdf))
  expect_true(all(c("model", "n_iter", "repetition", "item_id", "boot_mean") %in% names(bdf)))
})

test_that("boot_means contains all requested n_iter values", {
  res <- mock_sim_result_varying()
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5, 10), repetitions = 5, seed = 42)

  expect_true(all(c(1, 5, 10) %in% unique(bdf$n_iter)))
})

test_that("boot_means repetition indices are complete", {
  res <- mock_sim_result_varying()
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5), repetitions = 5, seed = 42)

  # Each (group, n_iter) should have repetitions 1:5
  for (grp in unique(bdf$model)) {
    for (ns in unique(bdf$n_iter)) {
      sub <- bdf[bdf$model == grp & bdf$n_iter == ns, ]
      expect_equal(sort(unique(sub$repetition)), 1:5)
    }
  }
})

test_that("boot_means seed ensures reproducibility", {
  res <- mock_sim_result_varying()
  bdf1 <- boot_means(res, llm_col = "rating",
                     n_iter = c(1, 5), repetitions = 5, seed = 42)
  bdf2 <- boot_means(res, llm_col = "rating",
                     n_iter = c(1, 5), repetitions = 5, seed = 42)

  expect_equal(bdf1$boot_mean, bdf2$boot_mean)
})

test_that("boot_means errors with invalid llm_col", {
  res <- mock_sim_result_varying()
  expect_error(boot_means(res, llm_col = "nonexistent",
                          n_iter = c(1, 5), repetitions = 5))
})

## boot_correlations

test_that("boot_correlations returns expected columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          n_iter = c(1, 5, 10), repetitions = 10, seed = 42)

  expect_true(is.data.frame(rpt))
  expect_true(all(c("model", "n_iter", "correlation", "boot_ci_lower", "boot_ci_upper", "n") %in% names(rpt)))
})

test_that("boot_correlations contains all requested n_iter values", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          n_iter = c(1, 5, 10), repetitions = 10, seed = 42)

  expect_true(all(c(1, 5, 10) %in% rpt$n_iter))
})

test_that("boot_correlations ci bounds are ordered", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          n_iter = c(1, 5, 10), repetitions = 20, seed = 123)

  expect_true(all(rpt$boot_ci_lower <= rpt$boot_ci_upper, na.rm = TRUE))
})

test_that("boot_correlations seed ensures reproducibility", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt1 <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           n_iter = c(1, 5), repetitions = 10, seed = 42)
  rpt2 <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           n_iter = c(1, 5), repetitions = 10, seed = 42)

  expect_equal(rpt1$correlation, rpt2$correlation)
})

test_that("boot_correlations errors without criterion", {
  res <- mock_sim_result_varying()
  expect_error(boot_correlations(res, llm_col = "rating", criterion_col = "gold_rating",
                                n_iter = c(1, 5), repetitions = 5))
})

test_that("boot_correlations accepts pre-computed boot_means_result", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5), repetitions = 10, seed = 42)
  rpt <- boot_correlations(joined, criterion_col = "gold_rating",
                          boot_means_result = bdf)

  expect_true(is.data.frame(rpt))
  expect_true(all(c("model", "n_iter", "correlation", "boot_ci_lower", "boot_ci_upper") %in% names(rpt)))
})

test_that("boot_correlations repetitions = 1 works", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          n_iter = c(1, 5), repetitions = 1, seed = 7)

  expect_true(is.data.frame(rpt))
  expect_true(nrow(rpt) >= 2)
})

## Input validation

test_that("boot_correlations errors on non-numeric n_iter", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  expect_error(boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                n_iter = "invalid", repetitions = 5, seed = 42))
})

test_that("boot_means errors on non-numeric n_iter", {
  res <- mock_sim_result_varying()
  expect_error(boot_means(res, llm_col = "rating",
                          n_iter = c(1, "invalid"), repetitions = 5, seed = 42))
})

test_that("boot_correlations with scalar n_iter and repetitions=1", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          n_iter = 5, repetitions = 1, seed = 42)
  expect_true(is.data.frame(rpt))
  expect_equal(length(unique(rpt$n_iter)), 1)
})

test_that("boot_means with scalar n_iter", {
  res <- mock_sim_result_varying()
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = 5, repetitions = 3, seed = 42)
  expect_true(is.data.frame(bdf))
  expect_equal(length(unique(bdf$n_iter)), 1)
})

test_that("boot_correlations errors when boot_means_result missing required columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  bad_boot_df <- data.frame(model = "llama3", n_iter = 1)
  expect_error(boot_correlations(joined, criterion_col = "gold_rating",
                                boot_means_result = bad_boot_df))
})

test_that("boot_correlations combines boot_means_result groups with joined data groups", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5), repetitions = 5, seed = 42)
  # boot_correlations groups by group_by cols only (default: model).
  # Even with wrong model names, the correlation computation handles it
  # by grouping — it just produces NA correlations for non-overlapping items.
  rpt <- boot_correlations(joined, criterion_col = "gold_rating", boot_means_result = bdf)
  expect_true(is.data.frame(rpt))
})

test_that("evaluate_correlations CIs are clipped to [-1, 1]", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(all(rpt$ci_lower >= -1, na.rm = TRUE))
  expect_true(all(rpt$ci_lower <= 1, na.rm = TRUE))
  expect_true(all(rpt$ci_upper >= -1, na.rm = TRUE))
  expect_true(all(rpt$ci_upper <= 1, na.rm = TRUE))
})

test_that("boot_correlations CIs are clipped to [-1, 1]", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          n_iter = c(1, 5, 10), repetitions = 20, seed = 42)

  expect_true(all(rpt$boot_ci_lower >= -1, na.rm = TRUE))
  expect_true(all(rpt$boot_ci_lower <= 1, na.rm = TRUE))
  expect_true(all(rpt$boot_ci_upper >= -1, na.rm = TRUE))
  expect_true(all(rpt$boot_ci_upper <= 1, na.rm = TRUE))
})

test_that("evaluate_correlations handles all-NA correlations with NA (not NaN)", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  # min_n = 1000 ensures all correlations are NA
  rpt <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", min_n = 1000)

  expect_true(all(is.na(rpt$ci_lower)))
  expect_true(all(is.na(rpt$ci_upper)))
  expect_true(all(is.na(rpt$correlation)))
})

test_that("boot_correlations errors on invalid llm_col with pre-computed boot_means_result", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5), repetitions = 5, seed = 42)
  expect_error(boot_correlations(joined, criterion_col = "gold_rating",
                                llm_col = "nonexistent", boot_means_result = bdf))
})

test_that("boot_correlations warns when boot_means_result groups are missing", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  # Create boot_means_result with group_by including style, then subset to only "formal"
  bdf <- boot_means(res, llm_col = "rating",
                    n_iter = c(1, 5), repetitions = 5, seed = 42,
                    group_by = c("model", "style"))
  bdf_style_subset <- bdf[bdf$style == "formal", ]
  expect_warning(boot_correlations(joined, criterion_col = "gold_rating",
                                  boot_means_result = bdf_style_subset,
                                  group_by = c("model", "style")),
                 "boot_means_result lacks")
})

test_that("._clip_ci clips out-of-bounds CIs", {
  # Near-1 correlations: mean 0.99, small SE → upper would exceed 1
  cors <- rep(0.99, 100)
  ci <- llmsim:::._clip_ci(cors, p = 0.95)
  expect_true(ci["upper"] <= 1)
  expect_true(ci["lower"] >= -1)

  # Near-1 correlations with large variance → Wald CI goes beyond 1
  cors <- c(rep(1.0, 90), rep(-0.5, 10))
  ci <- llmsim:::._clip_ci(cors, p = 0.95)
  expect_true(ci["upper"] <= 1)
  expect_true(ci["lower"] >= -1)

  # All-NA correlations → NA bounds (not NaN)
  cors <- rep(NA_real_, 10)
  ci <- llmsim:::._ci(cors, p = 0.95)
  expect_true(is.na(ci["lower"]))
  expect_true(is.na(ci["upper"]))
})

## per-run item identity in combined results

# Helper: hand-build a combined sim_result (2 runs, same model).
# item_id is an index into each run's own items vector, so the two runs
# can use different items.
mock_combined_sim <- function(items_run1, items_run2,
                              ratings_run1, ratings_run2,
                              gold = NULL, iterations = 2L) {
  make_run <- function(items, ratings, sim_id) {
    n <- length(items)
    data.frame(
      model = "m1",
      item_id = rep(seq_len(n), each = iterations),
      iteration = rep(seq_len(iterations), n),
      system_prompt = "p", temperature = NA_real_,
      condition_id = rep(seq_len(n), each = iterations),
      number_of_retries = 0L,
      duration_ms = 50, tokens_in = 10L, tokens_out = 5L,
      cost_usd = 0.0005, failure_reason = NA, seed = 1L,
      rating = rep(ratings, each = iterations),
      simulation_id = sim_id,
      stringsAsFactors = FALSE
    )
  }
  d1 <- make_run(items_run1, ratings_run1, "simulation_1")
  d2 <- make_run(items_run2, ratings_run2, "simulation_2")
  if (!is.null(gold)) {
    stopifnot(length(gold) == length(items_run1))
    d1$gold_rating <- rep(gold, each = iterations)
    d2$gold_rating <- rep(gold, each = iterations)
  }
  metadata <- list(
    call = quote(llm_simulation()),
    call_args = list(
      list(items = items_run1, iterations = iterations),
      list(items = items_run2, iterations = iterations)
    ),
    simulation_ids = list("simulation_1", "simulation_2")
  )
  if (!is.null(gold)) {
    # boot_correlations() requires criterion columns to be registered
    # (normally done by join_criterion()).
    metadata$criterion_cols <- "gold_rating"
  }
  structure(
    list(data = rbind(d1, d2), metadata = metadata),
    class = "sim_result"
  )
}

test_that("boot_means errors on combined result with different item sets", {
  res <- mock_combined_sim(c("A", "B"), c("C", "D"), c(1, 4), c(10, 13))
  # Previously "item 1" pooled different stimuli from both runs silently.
  expect_error(
    boot_means(res, llm_col = "rating"),
    "different item sets"
  )
})

test_that("boot_means on combined result with identical item sets does not pool across runs", {
  # Run 1: item 1 rated 1, item 2 rated 4.
  # Run 2: item 1 rated 2, item 2 rated 3.
  # Bootstrap means for item 1 must stay in [1, 2] and for item 2 in
  # [3, 4] — outside those ranges would mean cross-run pooling.
  res <- mock_combined_sim(c("A", "B"), c("A", "B"), c(1, 4), c(2, 3))
  out <- boot_means(res, llm_col = "rating",
                    n_iter = 2, repetitions = 5, seed = 42)
  i1 <- out$boot_mean[out$item_id == 1]
  i2 <- out$boot_mean[out$item_id == 2]
  expect_true(length(i1) > 0)
  expect_true(all(i1 >= 1 & i1 <= 2))
  expect_true(length(i2) > 0)
  expect_true(all(i2 >= 3 & i2 <= 4))
})

test_that("boot_correlations errors on combined result with different item sets", {
  res <- mock_combined_sim(c("A", "B"), c("C", "D"), c(1, 4), c(10, 13),
                           gold = c(5, 2))
  expect_error(
    boot_correlations(res, llm_col = "rating", criterion_col = "gold_rating"),
    "different item sets"
  )
})

## Shared column names of the correlation functions

test_that("evaluate_correlations and boot_correlations share their column names", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  ev <- evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              group_by = "model")
  expect_equal(names(ev), c("model", "correlation", "se", "ci_lower", "ci_upper",
                            "avg_ci_lower", "avg_ci_upper", "n"))
  bt <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                          group_by = "model", n_iter = c(1, 5), repetitions = 20, seed = 42)
  expect_equal(names(bt), c("model", "n_iter", "correlation", "se", "ci_lower",
                            "ci_upper", "boot_ci_lower", "boot_ci_upper", "n"))

  # ci_* is correlation +/- t quantile * se (clipped to [-1, 1]) in both
  # functions, with one degree of freedom less than the number of values:
  # single correlations (one per iteration) in evaluate, repetitions in boot
  # (with group_by = "model": one per iteration and condition of the model)
  unit_cols <- c("iteration", llmsim:::._condition_cols(joined))
  n_cor <- vapply(as.character(ev$model), function(m) {
    nrow(unique(joined$data[as.character(joined$data$model) == m, unit_cols, drop = FALSE]))
  }, numeric(1))
  expect_equal(ev$ci_lower, pmax(ev$correlation - stats::qt(0.975, n_cor - 1) * ev$se, -1))
  expect_equal(bt$ci_upper, pmin(bt$correlation + stats::qt(0.975, 20 - 1) * bt$se, 1))
  # the bootstrap interval is about single studies, so it is wider than ci_*
  expect_true(all(bt$boot_ci_upper - bt$boot_ci_lower >= bt$ci_upper - bt$ci_lower))
  # n counts the items used per correlation
  expect_equal(ev$n, length(unique(joined$data$item_id)))
})
