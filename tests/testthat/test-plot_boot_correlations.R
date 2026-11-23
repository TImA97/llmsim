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

test_that("x_scale sets the axis and the ticks are the n_iter values", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  plot_with <- function(x_scale) {
    plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           n_iter = c(1, 2, 5, 10), repetitions = 5, seed = 42,
                           x_scale = x_scale)
  }
  trans_name <- function(p) p$scales$get_scales("x")$get_transformation()$name
  breaks <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()

  p_lin <- plot_with("linear")
  expect_equal(trans_name(p_lin), "identity")
  expect_equal(as.numeric(breaks(p_lin)), c(1, 2, 5, 10))
  expect_equal(p_lin$scales$get_scales("x")$name, "Number of iterations averaged")

  p_log2 <- plot_with("log2")
  expect_equal(trans_name(p_log2), "log-2")
  expect_equal(as.numeric(breaks(p_log2)), c(1, 2, 5, 10))
  expect_match(p_log2$scales$get_scales("x")$name, "log scale")

  p_log10 <- plot_with("log10")
  expect_equal(trans_name(p_log10), "log-10")
  expect_equal(as.numeric(breaks(p_log10)), c(1, 2, 5, 10))

  p_cat <- plot_with("categorical")
  expect_true(p_cat$scales$get_scales("x")$is_discrete())
  expect_equal(levels(p_cat$data$n_iter), c("1", "2", "5", "10"))

  expect_error(plot_with("log"), "should be one of")
})

test_that("the default x axis is linear and x_label sets its title", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              n_iter = c(1, 5), repetitions = 5, seed = 42,
                              x_label = "Iterations")
  x_scale <- p$scales$get_scales("x")
  expect_equal(x_scale$get_transformation()$name, "identity")
  expect_equal(x_scale$name, "Iterations")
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
                 "3 colors given for \\d groups; the last \\d are not used")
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


## color_by, facet_by, lines

test_that("color_by and facet_by follow plot_correlations()", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  # Default: color by the first group_by column, panels from the others
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              group_by = c("model", "style"),
                              n_iter = c(1, 5), repetitions = 5, seed = 1)
  expect_s3_class(p$facet, "FacetWrap")
  colour_values <- ggplot2::ggplot_build(p)$plot$scales$get_scales("colour")$get_limits()
  expect_equal(colour_values, as.character(unique(joined$data$model)))

  # Color by style, one panel: one line per model x style
  p2 <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                               group_by = c("model", "style"), color_by = "style",
                               facet_by = character(0),
                               n_iter = c(1, 5), repetitions = 5, seed = 1)
  expect_s3_class(p2$facet, "FacetNull")
  expect_equal(nlevels(p2$data$.line), 2)

  expect_error(
    plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           group_by = "model", color_by = "style",
                           n_iter = 1, repetitions = 2, seed = 1),
    "color_by must be one of the group_by columns"
  )
  expect_error(
    plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           group_by = "model", facet_by = "style",
                           n_iter = 1, repetitions = 2, seed = 1),
    "facet_by columns must be part of group_by"
  )
})

test_that("dodge_width shifts lines sideways and 0 switches it off", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  x_of <- function(dodge) {
    p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                group_by = c("model", "style"), facet_by = character(0),
                                color_by = "style", n_iter = c(1, 5, 10),
                                repetitions = 5, seed = 1, dodge_width = dodge)
    ggplot2::layer_data(p, 2)$x   # the points
  }
  expect_setequal(unique(x_of(0)), c(1, 5, 10))
  shifted <- x_of(0.5)
  expect_false(all(shifted %in% c(1, 5, 10)))
  # The shift stays within the given share of the smallest gap (4)
  expect_true(all(abs(shifted - round(shifted)) <= 0.5 * 4 / 2 + 1e-9))
})

## n_iter default, min_n, boot_correlations_result

test_that("n_iter = NULL uses steps up to the available iterations without a warning", {
  res <- mock_sim_result_pa()   # 15 iterations
  joined <- get_joined_pa(res)
  expect_no_warning(
    p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                repetitions = 3, seed = 1)
  )
  expect_equal(sort(unique(p$data$n_iter)), c(1, 2, 5, 10, 15))
})

test_that("min_n is passed on to boot_correlations()", {
  res <- mock_sim_result_pa()   # 8 items
  joined <- get_joined_pa(res)
  tab <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           n_iter = c(1, 5), repetitions = 3, seed = 1, min_n = 9)
  expect_true(all(is.na(tab$correlation)))
  p <- suppressWarnings(
    plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           n_iter = c(1, 5), repetitions = 3, seed = 1, min_n = 9)
  )
  expect_true(all(is.na(p$data$correlation)))
})

test_that("boot_correlations_result plots a precomputed table unchanged", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  tab <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           group_by = c("model", "style"),
                           n_iter = c(1, 5), repetitions = 5, seed = 1)
  p <- plot_boot_correlations(boot_correlations_result = tab, group_by = c("model", "style"))
  expect_equal(p$data$correlation, tab$correlation)
  expect_equal(p$data$boot_ci_lower, tab$boot_ci_lower)

  # Settings of the computation are ignored with a warning
  expect_warning(
    p2 <- plot_boot_correlations(boot_correlations_result = tab, group_by = c("model", "style"),
                                 repetitions = 10, min_n = 3),
    "arguments are ignored: repetitions, min_n"
  )
  expect_equal(p2$data$correlation, tab$correlation)
  # A group_by that does not match the table
  expect_error(plot_boot_correlations(boot_correlations_result = tab, group_by = "model"),
               "several rows per group_by combination")
  expect_error(plot_boot_correlations(boot_correlations_result = tab, group_by = "temperature"),
               "boot_correlations_result: column 'temperature' not found in the table")
  # Neither input
  expect_error(plot_boot_correlations(), "Supply sim_result")
})

test_that("named colors are matched by value", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_no_warning(
    p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                n_iter = c(1, 5), repetitions = 3, seed = 1,
                                colors = c(llama3 = "orange", other = "blue"))
  )
  expect_equal(unique(ggplot2::layer_data(p, 2)$colour), "orange")
})

## Compatibility and type stability

test_that("the first eight arguments keep their positions", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_equal(
    names(formals(plot_boot_correlations))[1:8],
    c("sim_result", "llm_col", "criterion_col", "group_by", "n_iter",
      "repetitions", "seed", "ci_level")
  )
  p <- plot_boot_correlations(joined, "rating", "gold_rating", "model", c(1, 5), 3, 1)
  expect_equal(sort(unique(p$data$n_iter)), c(1, 5))
})

test_that("named colors that leave out values give a warning", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  expect_warning(
    plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           group_by = c("model", "style"), color_by = "style",
                           n_iter = c(1, 5), repetitions = 3, seed = 1,
                           colors = c(formal = "red")),
    "No color given for: informal"
  )
})

test_that("n_iter has the same type with and without the default", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  given <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                             n_iter = c(1, 5), repetitions = 2, seed = 1)
  default <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                               repetitions = 2, seed = 1)
  expect_identical(class(given$n_iter), class(default$n_iter))
})

test_that("error bar caps are the same share of the axis on every scale", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  tab <- boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                           n_iter = c(1, 2, 5, 10), repetitions = 3, seed = 1)
  cap_share <- function(x_scale, axis_length) {
    p <- plot_boot_correlations(boot_correlations_result = tab, x_scale = x_scale,
                                errorbar_width = 0.05)
    bars <- ggplot2::layer_data(p, 3)   # the error bars
    unique(round((bars$xmax - bars$xmin) / axis_length, 10))
  }
  expect_equal(cap_share("linear", 10 - 1), 0.05)
  expect_equal(cap_share("log2", log2(10)), 0.05)
  expect_equal(cap_share("log10", log10(10)), 0.05)
  expect_equal(cap_share("categorical", 4 - 1), 0.05)
})

test_that("one line per panel when every group_by column is a panel", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              group_by = "style", facet_by = "style",
                              n_iter = c(1, 5), repetitions = 3, seed = 1)
  expect_s3_class(p$facet, "FacetWrap")
  built <- ggplot2::ggplot_build(p)
  lines <- built$data[[1]]
  # one group per panel, each with one point per n_iter value
  expect_equal(nrow(unique(lines[, c("PANEL", "group")])), 2)
  expect_true(all(table(lines$PANEL) == 2))
})

test_that("wide error bar caps are limited to the gap between x positions", {
  res <- mock_sim_result_pa()
  joined <- get_joined_pa(res)
  p <- plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                              n_iter = c(1, 2, 5, 10), repetitions = 3, seed = 1,
                              errorbar_width = 0.3)
  # without the limit 0.3 * 9 = 2.7; the smallest gap is 1
  expect_no_warning(bars <- ggplot2::layer_data(p, 3))
  expect_equal(unique(round(bars$xmax - bars$xmin, 10)), 0.9)
})

test_that("narrowed y_limits keep error bars that reach past them", {
  joined <- llmsim::join_criterion(example_sim, example_criterion,
                                   key_col = "item_text", add_cols = "gold_rating")
  # llama3.1:8b at n_iter = 1: boot_ci_lower about 0.38
  p <- llmsim::plot_boot_correlations(joined, llm_col = "rating",
                                      criterion_col = "gold_rating",
                                      group_by = "model", n_iter = c(1, 5),
                                      repetitions = 50, seed = 1, y_limits = c(0.6, 1))
  expect_no_warning(built <- ggplot2::ggplot_build(p))
  layer_types <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  bars <- built$data[[which(layer_types == "GeomErrorbar")]]
  expect_equal(nrow(bars), 6)
  expect_false(anyNA(bars$ymin))
})
