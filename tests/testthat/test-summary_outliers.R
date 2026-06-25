# --- Outlier removal in summary.sim_result ---

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
)

# Helper: mock dispatch + chat handle, run a call, restore afterward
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

# --- Helper: build a sim_result with known outlier values ---
# Note: A single extreme outlier inflates the SD, so with few items the outlier
# may not exceed a high n_sd threshold. We use many items so the outlier is
# detectable even at n_sd=10.
build_sim_with_outliers <- function() {
  call_count <- 0
  n_items <- 200L  # With 199 normals + 1 outlier, z ≈ sqrt(199)/sqrt(200) * (d/sd)/199
                   # Large n ensures the outlier exceeds 10 SD.
  dispatch_with_outlier <- function(parsed_list, meta_list = NULL) {
    function(chat_handle, prompt, response_schema) {
      call_count <<- call_count + 1
      # Return rating = 3 for most calls, rating = 9999 for the last call (outlier)
      rating <- if (call_count == n_items) 9999L else 3L
      list(
        parsed = list(rating = rating),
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

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = paste0("item_", seq_len(n_items)),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )

  run_with_mock(dispatch_with_outlier(list(rating = 3L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design          = design,
      n_iter          = 1,
      provider        = "ollama",
      host_url        = "http://localhost:11434",
      response_schema = response_schema
    )
  })
}

# --- ._remove_outliers helper tests ---

# Note: a single extreme outlier inflates SD so much that it may not exceed
# a high n_sd threshold (Chebyshev bound). We use n_sd=5 in unit tests where
# sample sizes are small, and verify the helper works correctly.

test_that("._remove_outliers removes extreme values", {
  # 100 normal values + 1 outlier. With n=100 normals the outlier z-score
  # can exceed ~9.5 SD, so n_sd=5 is safe.
  normal_vals <- rep(5L, 100)
  df <- data.frame(
    model = rep("m1", length(normal_vals) + 1),
    rating = c(normal_vals, 500L),
    stringsAsFactors = FALSE
  )

  result <- llmsim:::._remove_outliers(df, "rating", n_sd = 5)

  expect_true(result$n_removed >= 1L)
  expect_equal(nrow(result$data), length(normal_vals))
  expect_false(any(result$data$rating == 500L))
})

test_that("._remove_outliers keeps all rows when no outliers", {
  df <- data.frame(
    model = rep("m1", 10),
    rating = rep(5L, 10),
    stringsAsFactors = FALSE
  )

  result <- llmsim:::._remove_outliers(df, "rating", n_sd = 10)

  expect_equal(result$n_removed, 0L)
  expect_equal(nrow(result$data), 10L)
})

test_that("._remove_outliers works per-model grouping", {
  # m1: 20 identical values (SD=0, skipped).
  # m2: 100 varied normals + 1 outlier (z ≈ 5.65 > 5, so it's flagged)
  m1_vals <- rep(4L, 20)
  m2_normal <- c(rep(4L, 50), rep(5L, 50))
  m2_outlier <- 500L

  df <- data.frame(
    model = c(rep("m1", 20), rep("m2", 101)),
    rating = c(m1_vals, m2_normal, m2_outlier),
    stringsAsFactors = FALSE
  )

  result <- llmsim:::._remove_outliers(df, "rating", n_sd = 5)

  expect_equal(result$n_removed, 1L)
  # m1 rows should all remain (SD=0 → skipped)
  expect_equal(nrow(result$data[result$data$model == "m1", ]), 20L)
  # m2 should lose 1 row
  expect_equal(nrow(result$data[result$data$model == "m2", ]), 100L)
})

test_that("._remove_outliers handles empty content_cols", {
  df <- data.frame(
    model = c("m1", "m1", "m2"),
    rating = c(3L, 9999L, 4L),
    stringsAsFactors = FALSE
  )

  result <- llmsim:::._remove_outliers(df, character(0), n_sd = 10)

  expect_equal(result$n_removed, 0L)
  expect_equal(nrow(result$data), 3L)
})

# --- summary.sim_result with remove_outliers ---

test_that("summary.sim_result with remove_outliers = TRUE does not crash", {
  sim <- build_sim_with_outliers()

  # Should not error — print/summary produce output by design, so use expect_output
  expect_output(summary(sim, remove_outliers = TRUE))
})

test_that("summary.sim_result with remove_outliers prints outlier count", {
  sim <- build_sim_with_outliers()

  # Capture output
  output <- capture.output(summary(sim, remove_outliers = TRUE))

  # Check that outlier message appears in output
  outlier_lines <- grep("Outliers removed", output, value = TRUE)
  expect_true(length(outlier_lines) >= 1)
  expect_true(grepl("[0-9]+ row", outlier_lines[1]))
  expect_true(grepl("SD from per-model group mean", outlier_lines[1]))
})

test_that("summary.sim_result default remove_outliers = FALSE includes outliers", {
  sim <- build_sim_with_outliers()

  # Default behavior: no outlier removal
  output <- capture.output(summary(sim, remove_outliers = FALSE))

  # Should NOT have outlier message
  outlier_lines <- grep("Outliers removed", output, value = TRUE)
  expect_equal(length(outlier_lines), 0)
})
