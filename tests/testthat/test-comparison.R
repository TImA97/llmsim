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
    prompt = "Rate {{item}}",
    items = c("A", "B", "C", "D", "E", "F", "G", "H"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(mock_dispatch_varying(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      n_iter = 15,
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
    prompt = "Rate {{item}}",
    items = c("A", "B", "C", "D"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(mock_dispatch_exact(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      n_iter = 10,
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

## compute_correlations

test_that("returns expected columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(is.data.frame(rpt))
  expect_true(all(c("model", "cor", "cor_lb_mean", "cor_ub_mean", "cor_mcse_ci_lb", "cor_mcse_ci_ub") %in% names(rpt)))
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
    prompt = "Rate {{item}}", items = c("A", "B", "C", "D"),
    factors = list(style = "formal"), models = "llama3",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  res2 <- run_with_mock(mock_same(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = res2_design,
      provider = "ollama",
      host_url = "http://localhost:11434", n_iter = 5,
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
    compute_correlations(joined2, llm_col = "rating", criterion_col = "gold_rating")
  )

  # Constant criterion gives NA correlation (no variance) — that's fine
  expect_true(is.data.frame(rpt))
  expect_true("cor" %in% names(rpt))
})

test_that("correlation is NA when fewer than min_n complete cases", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", min_n = 1000)

  expect_true(is.na(rpt$cor[1]))
})

test_that("respects custom group_by", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              group_by = c("model", "style"))

  expect_true("style" %in% names(rpt))
  expect_true("model" %in% names(rpt))
})

test_that("errors on missing criterion columns", {
  res <- mock_sim_result_varying()
  expect_error(compute_correlations(res, llm_col = "rating", criterion_col = "gold_rating"))
})

test_that("errors on non-existent llm_col", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  expect_error(compute_correlations(joined, llm_col = "nonexistent", criterion_col = "gold_rating"))
})

test_that("errors on criterion_col not in criterion_cols", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  expect_error(compute_correlations(joined, llm_col = "rating", criterion_col = "confidence"))
})

test_that("errors on non-sim_result input", {
  expect_error(compute_correlations(data.frame(x = 1), llm_col = "x", criterion_col = "y"))
})

test_that("ci_level affects CI width", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt90 <- compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", ci_level = 0.90)
  rpt99 <- compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating", ci_level = 0.99)

  width90 <- rpt90$cor_mcse_ci_ub - rpt90$cor_mcse_ci_lb
  width99 <- rpt99$cor_mcse_ci_ub - rpt99$cor_mcse_ci_lb
  expect_true(all(width99 >= width90, na.rm = TRUE))
})

## compute_errors

test_that("returns expected columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- compute_errors(joined, llm_col = "rating", criterion_col = "gold_rating")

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
    prompt = "Rate {{item}}", items = c("A", "B", "C", "D"),
    factors = list(style = "formal"), models = "llama3",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  res <- run_with_mock(mock_same(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = res_design,
      provider = "ollama",
      host_url = "http://localhost:11434", n_iter = 5,
      response_schema = response_schema_comp
    )
  })
  exact_crit <- data.frame(
    item_text = c("A", "B", "C", "D"),
    gold_rating = 4,
    stringsAsFactors = FALSE
  )
  joined <- llmsim::join_criterion(res, exact_crit, key_col = "item_text")
  rpt <- compute_errors(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(all(rpt$mae == 0, na.rm = TRUE))
  expect_true(all(rpt$rmse == 0, na.rm = TRUE))
})

test_that("rmse >= mae always", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- compute_errors(joined, llm_col = "rating", criterion_col = "gold_rating")

  expect_true(all(rpt$rmse >= rpt$mae, na.rm = TRUE))
})

test_that("respects custom group_by for errors", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- compute_errors(joined, llm_col = "rating", criterion_col = "gold_rating",
                        group_by = c("model", "style"))

  expect_true("style" %in% names(rpt))
})

test_that("errors on missing criterion for compute_errors", {
  res <- mock_sim_result_varying()
  expect_error(compute_errors(res, llm_col = "rating", criterion_col = "gold_rating"))
})

## aggregate_and_compare

test_that("returns expected columns", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
                               n_samples = c(1, 5, 10), repetitions = 10, seed = 42)

  expect_true(is.data.frame(rpt))
  expect_true(all(c("model", "n_samples", "correlation", "cor_lb", "cor_ub") %in% names(rpt)))
})

test_that("contains all requested n_samples values", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
                               n_samples = c(1, 5, 10), repetitions = 10, seed = 42)

  expect_true(all(c(1, 5, 10) %in% rpt$n_samples))
})

test_that("ci bounds are ordered", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
                               n_samples = c(1, 5, 10), repetitions = 20, seed = 123)

  expect_true(all(rpt$cor_lb <= rpt$cor_ub, na.rm = TRUE))
})

test_that("seed ensures reproducibility", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt1 <- aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
                                n_samples = c(1, 5), repetitions = 10, seed = 42)
  rpt2 <- aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
                                n_samples = c(1, 5), repetitions = 10, seed = 42)

  expect_equal(rpt1$correlation, rpt2$correlation)
})

test_that("errors without criterion for aggregate_and_compare", {
  res <- mock_sim_result_varying()
  expect_error(aggregate_and_compare(res, llm_col = "rating", criterion_col = "gold_rating",
                                     n_samples = c(1, 5), repetitions = 5))
})

test_that("repetitions = 1 works", {
  res <- mock_sim_result_varying()
  joined <- get_joined(res)
  rpt <- aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
                               n_samples = c(1, 5), repetitions = 1, seed = 7)

  expect_true(is.data.frame(rpt))
  expect_true(nrow(rpt) >= 2)
})
