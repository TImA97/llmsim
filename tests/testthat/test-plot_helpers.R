# Helpers of plot_boot_correlations() and plot_correlations()

test_that("._iteration_x_axis spaces positions and caps per scale", {
  n <- c(1, 2, 4, 8, 1, 2, 4, 8)
  lin <- llmsim:::._iteration_x_axis(n, "linear", NULL, 0.25, 0.1)
  expect_identical(lin$values, n)
  expect_equal(lin$scale$name, "Number of iterations averaged")
  expect_equal(lin$cap_width, min(0.1 * 7, 0.9 * 1))   # axis 1..8, smallest gap 1
  log2_axis <- llmsim:::._iteration_x_axis(n, "log2", NULL, 0.25, 0.1)
  expect_equal(log2_axis$scale$name, "Number of iterations averaged (log scale)")
  expect_equal(log2_axis$cap_width, 0.1 * 3)           # log2 positions 0..3, gap 1
  cat_axis <- llmsim:::._iteration_x_axis(n, "categorical", "Runs", 0.25, 0.5)
  expect_s3_class(cat_axis$values, "factor")
  expect_equal(levels(cat_axis$values), c("1", "2", "4", "8"))
  expect_equal(cat_axis$scale$name, "Runs")
  expect_equal(cat_axis$cap_width, 0.9)                 # capped at 90 percent of a gap
  one <- llmsim:::._iteration_x_axis(c(5, 5), "linear", NULL, 0.25, 0.1)
  expect_equal(one$cap_width, 0.1)
})

test_that("._line_groups gives one line per combination, or one for all", {
  df <- data.frame(model = c("a", "a", "b"), ex = c("x", "y", "x"))
  expect_equal(levels(llmsim:::._line_groups(df, c("model", "ex"))), c("a.x", "a.y", "b.x"))
  expect_equal(as.character(llmsim:::._line_groups(df, character(0))), "all")
})

test_that("._correlation_y_scale labels every 0.2 by default and keeps outside values", {
  s <- llmsim:::._correlation_y_scale("r", c(0, 1), NULL)
  expect_equal(s$breaks, seq(-1, 1, by = 0.2))
  # values outside the limits come back unchanged instead of NA
  expect_equal(s$oob(c(-0.5, 0.5, 1.5), c(0, 1)), c(-0.5, 0.5, 1.5))
  expect_equal(llmsim:::._correlation_y_scale("r", c(0, 1), c(0, 0.5))$breaks, c(0, 0.5))
})

test_that("._check_boot_correlations_table reads the grouping from the table", {
  tab <- data.frame(model = c("a", "a", "b", "b"), ex = c("x", "y", "x", "y"), n_iter = 1,
                    correlation = 0.5, se = 0.1, ci_lower = 0.4, ci_upper = 0.6,
                    boot_ci_lower = 0.3, boot_ci_upper = 0.7, n = 10)
  expect_equal(llmsim:::._check_boot_correlations_table(tab, "model", FALSE)$group_by,
               c("model", "ex"))
  expect_error(llmsim:::._check_boot_correlations_table(tab, "model", TRUE),
               "grouped by model, ex")
  expect_error(llmsim:::._check_boot_correlations_table(tab[, -4], NULL, FALSE),
               "column 'correlation' not found in the table")
})

test_that("._check_color_by and ._check_facet_by accept only group_by columns", {
  expect_null(llmsim:::._check_color_by("model", c("model", "ex")))
  expect_error(llmsim:::._check_color_by("ex", "model"), "color_by must be one of the group_by")
  expect_null(llmsim:::._check_facet_by(character(0), "model"))
  expect_error(llmsim:::._check_facet_by("ex", "model"), "facet_by columns must be part of group_by: ex")
  expect_null(llmsim:::._check_facet_by(c("a", "b", "c"), c("a", "b", "c")))
})

test_that("._as_groups turns numbers into groups and leaves text alone", {
  expect_equal(levels(llmsim:::._as_groups(c(10, 2, 2))), c("2", "10"))
  expect_s3_class(llmsim:::._as_groups(c(TRUE, FALSE)), "factor")
  expect_identical(llmsim:::._as_groups(c("b", "a")), c("b", "a"))
  f <- factor(c("z", "a"), levels = c("z", "a"))
  expect_identical(llmsim:::._as_groups(f), f)
})

test_that("a numeric color_by column works in both correlation plots", {
  joined <- llmsim::join_criterion(example_sim, example_criterion,
                                   key_col = "item_text", add_cols = "gold_rating")
  boot <- llmsim::plot_boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                         group_by = c("model", "item"), color_by = "item",
                                         facet_by = "model", n_iter = c(1, 5), repetitions = 5)
  built <- ggplot2::ggplot_build(boot)
  expect_equal(length(unique(built$data[[1]]$colour)), 20)
  expect_equal(nrow(built$layout$layout), 3)

  cor <- llmsim::plot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
                                   group_by = c("model", "item"), color_by = "item")
  expect_equal(length(unique(ggplot2::ggplot_build(cor)$data[[4]]$colour)), 20)
})

test_that("plot_correlations() averages over models when model is not in group_by", {
  joined <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  p <- llmsim::plot_correlations(joined, "rating", "gold_rating", group_by = "example")
  expect_equal(ggplot2::get_labs(p)$colour, "example")
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[4]]), 4)
  # with model in group_by, model keeps the color
  p2 <- llmsim::plot_correlations(joined, "rating", "gold_rating", group_by = c("example", "model"))
  expect_equal(ggplot2::get_labs(p2)$colour, "model")
})

test_that("a numeric x column gives one position per value", {
  joined <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  joined$data$temperature <- ifelse(joined$data$iteration <= 10, 0.2, 0.3)
  b <- ggplot2::ggplot_build(llmsim::plot_correlations(joined, "rating", "gold_rating",
                                                       group_by = c("temperature", "model")))
  tiles <- b$data[[1]]
  expect_equal(sort(unique(tiles$x)), c(1, 2))
  expect_true(all(tiles$xmax[tiles$x == 1] < tiles$xmin[tiles$x == 2]))
})

test_that("too few colors stop with a clear error, too many warn", {
  joined <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  expect_error(llmsim::plot_correlations(joined, "rating", "gold_rating", colors = c("red", "blue")),
               "2 colors given for 3 groups \\(gemma3:4b, gemma3:12b, llama3.1:8b\\)")
  expect_warning(llmsim::plot_correlations(joined, "rating", "gold_rating",
                                           colors = c("red", "blue", "green", "black")),
                 "the last 1 are not used")
  expect_no_warning(llmsim::plot_correlations(joined, "rating", "gold_rating", colors = "black"))
})

test_that("plot_distribution() refuses a text column up front", {
  e <- example_sim
  e$data$label <- "a"
  expect_error(llmsim::plot_distribution(e, llm_col = "label"),
               "llm_col 'label' must hold numbers")
})

test_that("NA in a line column is a line of its own", {
  df <- data.frame(model = c("a", "a", "b", "b"), temperature = c(1, NA, 1, NA))
  groups <- llmsim:::._line_groups(df, c("model", "temperature"))
  expect_equal(length(unique(groups)), 4)
  expect_false(anyNA(groups))
})

test_that("NA becomes the group \"NA\" for colors and axes", {
  expect_equal(levels(llmsim:::._as_groups(c(1, NA, 0.5))), c("0.5", "1", "NA"))
  expect_equal(llmsim:::._as_groups(c("x", NA)), c("x", "NA"))
  expect_equal(levels(llmsim:::._as_groups(factor(c("b", NA, "a"), levels = c("b", "a")))),
               c("b", "a", "NA"))
  # Without NA nothing changes
  expect_equal(levels(llmsim:::._as_groups(c(2, 1))), c("1", "2"))
  expect_equal(llmsim:::._as_groups(c("x", "y")), c("x", "y"))
})

test_that("the NA group can be given a color by name", {
  j <- llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text",
                              add_cols = "gold_rating")
  j$data$temperature <- ifelse(as.character(j$data$model) == "gemma3:4b", NA, 1)
  p <- llmsim::plot_correlations(j, "rating", "gold_rating",
                                 group_by = c("model", "temperature"),
                                 color_by = "temperature", facet_by = character(0),
                                 colors = c("1" = "red", "NA" = "blue"))
  layers <- ggplot2::ggplot_build(p)$data
  cols <- unique(unlist(lapply(layers, function(d) d$colour)))
  expect_true(all(c("red", "blue") %in% cols))
  expect_false("grey50" %in% cols)
})
