# --- plot_correlations tests ---

response_schema_plot <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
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

mock_dispatch_varying <- function() {
  call_counter <- 0
  function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    ratings <- c(5L, 1L, 4L, 2L, 5L, 3L, 4L, 1L, 5L, 2L,
                 3L, 4L, 1L, 5L, 2L, 4L, 3L, 1L, 5L, 2L)
    rating_val <- ratings[((call_counter - 1) %% length(ratings)) + 1]
    list(
      parsed = list(rating = rating_val),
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

build_joined <- function() {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("A", "B", "C", "D", "E", "F", "G", "H"),
    models = "llama3",
    system_prompt = "You are a rater.",
    factors = list(style = c("formal", "informal"))
  )
  res <- run_with_mock(mock_dispatch_varying(), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 5,
      response_schema = response_schema_plot
    )
  })
  crit <- data.frame(
    item_text = c("A", "B", "C", "D", "E", "F", "G", "H"),
    gold_rating = c(4.5, 3.8, 3.2, 2.5, 4.0, 3.5, 2.8, 3.0),
    stringsAsFactors = FALSE
  )
  llmsim::join_criterion(res, crit, key_col = "item_text")
}

## Basic tests

test_that("plot_correlations returns a ggplot object", {
  joined <- build_joined()
  p <- plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
  expect_s3_class(p, "gg")
})

test_that("plot_correlations works with default group_by", {
  joined <- build_joined()
  p <- plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
  expect_s3_class(p, "gg")
})

test_that("plot_correlations works with group_by including a factor", {
  joined <- build_joined()
  p <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    group_by = c("model", "style")
  )
  expect_s3_class(p, "gg")
})

test_that("plot_correlations respects custom facet_by", {
  joined <- build_joined()
  p <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    group_by = c("model", "style"),
    facet_by = "style"
  )
  expect_s3_class(p, "gg")
  expect_s3_class(p$facet, "FacetWrap")
  expect_equal(names(p$facet$params$facets), "style")

  # No panels when facet_by is empty: both styles share one panel
  p_flat <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    group_by = c("model", "style"),
    facet_by = character(0)
  )
  expect_s3_class(p_flat$facet, "FacetNull")
})

test_that("plot_correlations rejects facet_by columns outside group_by", {
  joined <- build_joined()
  expect_error(
    plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                      group_by = "model", facet_by = "style"),
    "must be part of group_by"
  )
})

test_that("plot_correlations throws when color_by not in group_by", {
  joined <- build_joined()
  expect_error(
    plot_correlations(
      joined,
      llm_col = "rating",
      criterion_col = "gold_rating",
      group_by = c("model", "style"),
      color_by = "temperature"
    )
  )
})

test_that("plot_correlations throws on missing facet_by column", {
  joined <- build_joined()
  expect_error(
    plot_correlations(
      joined,
      llm_col = "rating",
      criterion_col = "gold_rating",
      facet_by = c("nonexistent_col")
    )
  )
})

test_that("plot_correlations accepts custom colors", {
  joined <- build_joined()
  p <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    colors = "blue"
  )
  expect_s3_class(p, "gg")
})

test_that("plot_correlations accepts custom y_limits and y_breaks", {
  joined <- build_joined()
  p <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    y_limits = c(0, 1),
    y_breaks = seq(0, 1, by = 0.25)
  )
  expect_s3_class(p, "gg")
})

test_that("plot_correlations respects min_n parameter", {
  joined <- build_joined()
  p <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    min_n = 2
  )
  expect_s3_class(p, "gg")
})

test_that("plot_correlations respects ci_level parameter", {
  joined <- build_joined()
  p <- plot_correlations(
    joined,
    llm_col = "rating",
    criterion_col = "gold_rating",
    ci_level = 0.99
  )
  expect_s3_class(p, "gg")
})

## Validation delegation

test_that("plot_correlations throws on non-sim_result input", {
  expect_error(
    plot_correlations(
      "not a result",
      llm_col = "rating",
      criterion_col = "gold"
    )
  )
})

test_that("plot_correlations throws on missing llm_col", {
  joined <- build_joined()
  expect_error(
    plot_correlations(
      joined,
      llm_col = "nonexistent",
      criterion_col = "gold_rating"
    )
  )
})

test_that("panels are unchanged by the shared facet helper", {
  joined <- join_criterion(example_sim, example_criterion,
                           key_col = "item_text", add_cols = "gold_rating")
  one <- plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           group_by = c("model", "example"))
  expect_s3_class(one$facet, "FacetWrap")
  expect_equal(names(one$facet$params$facets), "example")
  # Two panel columns form a grid: rows from the first, columns from the second
  joined$data$half <- ifelse(joined$data$item_id <= 10, "first", "second")
  two <- plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           group_by = c("model", "example", "half"))
  expect_s3_class(two$facet, "FacetGrid")
  expect_equal(names(two$facet$params$rows), "example")
  expect_equal(names(two$facet$params$cols), "half")
  none <- plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                            group_by = "model")
  expect_s3_class(none$facet, "FacetNull")
})

test_that("narrowed y_limits keep error bars and tiles that reach past them", {
  joined <- llmsim::join_criterion(example_sim, example_criterion,
                                   key_col = "item_text", add_cols = "gold_rating")
  # llama3.1:8b: ci_lower about 0.48, avg_ci_lower about 0.12
  p <- llmsim::plot_correlations(joined, llm_col = "rating",
                                 criterion_col = "gold_rating",
                                 group_by = "model", y_limits = c(0.6, 1))
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  layer_types <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  tiles <- built$data[[which(layer_types == "GeomTile")]]
  bars <- built$data[[which(layer_types == "GeomErrorbar")]]
  expect_equal(nrow(tiles), 3)
  expect_equal(nrow(bars), 3)
  expect_false(anyNA(bars$ymin))
  expect_false(anyNA(tiles$ymin))
})
