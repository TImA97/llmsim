# --- plot_boot_correlations tests ---

response_schema_plot <- ellmer::type_object(
  rating = ellmer::type_integer("Rating"),
  confidence = ellmer::type_integer("Confidence level")
)

default_mock_chat_pa <- function(provider, model, host_url, system_prompt, seed,
                                 ellmer_params = NULL, ...) {
  function(messages) NULL
}

run_with_mock_pa <- function(mock_dispatch_fn, sim_call,
                             mock_chat_fn = default_mock_chat_pa) {
  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch_fn, ns = "llmsim")
  assignInNamespace("._create_chat_handle", mock_chat_fn, ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))
  force(sim_call)
}

mock_dispatch_varying_pa <- function() {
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
        duration_ms = 50, tokens_in = 20L, tokens_out = 8L,
        cost_usd = 0.0005, failure_reason = NA
      )
    )
  }
}

mock_sim_result_pa <- function() {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B", "C", "D", "E", "F", "G", "H"),
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater."
  )
  run_with_mock_pa(mock_dispatch_varying_pa(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 15,
      response_schema = response_schema_plot
    )
  })
}

crit_data_pa <- data.frame(
  item_text = c("A", "B", "C", "D", "E", "F", "G", "H"),
  gold_rating = c(4.5, 3.8, 3.2, 2.5, 4.0, 3.5, 2.8, 3.0),
  stringsAsFactors = FALSE
)

get_joined_pa <- function(sim_obj) {
  llmsim::join_criterion(sim_obj, crit_data_pa, key_col = "item_text")
}

## Basic tests

test_that("returns a ggplot object", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        n_iter = c(1, 5, 10), repetitions = 5, seed = 42)
  expect_s3_class(p, "gg")
})

test_that("contains line, point and errorbar layers", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        n_iter = c(1, 5, 10), repetitions = 5, seed = 42)
  layer_geoms <- sapply(p$layers, function(l) class(l$geom)[1])
  expect_true(any(grepl("Line", layer_geoms)))
  expect_true(any(grepl("Point", layer_geoms)))
  expect_true(any(grepl("Errorbar", layer_geoms)))
})

test_that("log_x = TRUE gives log-scaled x axis", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        n_iter = c(1, 5, 10), repetitions = 5, seed = 42)
  x_scale <- p$scales$get_scales("x")
  expect_equal(x_scale$trans$name, "log-10")
})

test_that("log_x = FALSE gives identity x axis", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        n_iter = c(1, 5, 10), repetitions = 5, seed = 42,
                        log_x = FALSE)
  x_scale <- p$scales$get_scales("x")
  expect_false(identical(x_scale$trans$name, "log-10"))
})

test_that("colors = NULL auto-generates palette", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_no_error(plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                   n_iter = c(1, 5), repetitions = 5, seed = 42,
                                   colors = NULL))
})

test_that("single color string is recycled", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_no_error(plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                   n_iter = c(1, 5), repetitions = 5, seed = 42,
                                   colors = "blue"))
})

test_that("colors by first group_by column automatically", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        group_by = c("model", "style"),
                        n_iter = c(1, 5), repetitions = 5, seed = 42)
  # Color aesthetic should map to "model" (group_by[1])
  expect_equal(names(p$mapping)[3], "colour")
})

test_that("errors on missing criterion columns", {
  res <- mock_sim_result_pa()
  expect_error(plot_boot_correlations(res, llm_col = "rating", criterion_col = "gold_rating",
                                n_iter = c(1, 5), repetitions = 5, seed = 42))
})

test_that("respects custom group_by", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        group_by = c("model", "style"),
                        n_iter = c(1, 5), repetitions = 5, seed = 42)
  expect_s3_class(p, "gg")
})

test_that("works with multi-column group_by and facets", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_no_error(plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                   group_by = c("model", "style"),
                                   n_iter = c(1, 5), repetitions = 5, seed = 42))
})

test_that("repetitions = 1 works", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        n_iter = c(1, 5), repetitions = 1, seed = 7)
  expect_s3_class(p, "gg")
})

test_that("colors length mismatch warns", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_warning(plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                  n_iter = c(1, 5), repetitions = 5, seed = 42,
                                  colors = c("red", "blue", "green")),
                 "does not match number of groups")
})


test_that("y_limits defaults to c(-1, 1)", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                        n_iter = c(1, 5), repetitions = 5, seed = 42)
  y_scale <- p$scales$get_scales("y")
  expect_equal(y_scale$limits, c(-1, 1))
})

# --- Multiple criterion columns ---

crit_data_multi <- data.frame(
  item_text = c("A", "B", "C", "D", "E", "F", "G", "H"),
  gold_rating = c(4.5, 3.8, 3.2, 2.5, 4.0, 3.5, 2.8, 3.0),
  gold_quality = c(8, 7, 6, 5, 7, 6, 5, 5),
  stringsAsFactors = FALSE
)

get_joined_multi <- function(sim_obj) {
  llmsim::join_criterion(sim_obj, crit_data_multi, key_col = "item_text")
}

test_that("plot_boot_correlations auto-picks first criterion column when multiple exist", {
  res <- mock_sim_result_pa()
  joined <- get_joined_multi(res)
  expect_message(
    p <- plot_boot_correlations(joined, llm_col = "rating",
                                n_iter = c(1, 5), repetitions = 5, seed = 42),
    "Auto-selected criterion column: gold_rating"
  )
  expect_s3_class(p, "gg")
})

test_that("plot_boot_correlations respects explicit criterion_col with multiple columns", {
  res <- mock_sim_result_pa()
  joined <- get_joined_multi(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_quality",
                              n_iter = c(1, 5), repetitions = 5, seed = 42)
  expect_s3_class(p, "gg")
})

# --- Scalar n_iter ---

test_that("plot_boot_correlations works with scalar n_iter", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              n_iter = 5, repetitions = 5, seed = 42)
  expect_s3_class(p, "gg")
})
