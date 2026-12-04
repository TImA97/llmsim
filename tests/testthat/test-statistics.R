# Tests for the statistical behavior of the analysis functions: what is
# resampled, what is pooled, and what the reported intervals mean.

schema <- ellmer::type_object(rating = ellmer::type_integer())

# Runs a design with a fake model whose rating is computed from the prompt.
run_rated <- function(items, rate, factors = list(), iterations = 2,
                      models = "m1", prompt = "{{item}}", env = parent.frame()) {
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = as.integer(rate(prompt))),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = NA, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(prompt = prompt, items = items, models = models,
                                  system_prompt = "", factors = factors)
  llmsim::llm_simulation(design, iterations = iterations, verbose = FALSE,
                         response_schema = schema)
}

items6 <- c("a", "b", "c", "d", "e", "f")
crit6 <- data.frame(item_text = items6, gold = c(1, 2, 3, 4, 5, 6))
value_of <- function(prompt) match(substr(prompt, 1, 1), items6)

test_that("boot_means returns the rating itself when an item has one rating", {
  res <- run_rated(items6, value_of, iterations = 1)
  bm <- llmsim::boot_means(res, "rating", n_iter = 1, repetitions = 5, seed = 1)
  expect_equal(bm$boot_mean, bm$item_id)
})

test_that("evaluate_correlations works with exactly three items", {
  res <- run_rated(items6[1:3], value_of, iterations = 3)
  joined <- llmsim::join_criterion(res, crit6[1:3, ], key_col = "item_text")
  out <- llmsim::evaluate_correlations(joined, "rating", "gold")
  expect_equal(out$correlation, 1)
  expect_true(is.na(out$avg_ci_lower))
  expect_false(inherits(out, "grouped_df"))
})

test_that("n_iter above the available iterations is dropped", {
  res <- run_rated(items6, value_of, iterations = 3)
  expect_warning(
    bm <- llmsim::boot_means(res, "rating", n_iter = c(1, 3, 10), repetitions = 2),
    "10 exceed the 3 iterations"
  )
  expect_setequal(unique(bm$n_iter), c(1, 3))
  # The default sample sizes fit the data, so there is no warning
  expect_silent(bm2 <- llmsim::boot_means(res, "rating", repetitions = 2))
  expect_setequal(unique(bm2$n_iter), c(1, 2, 3))
})

test_that("boot_means keeps factor levels apart", {
  rate <- function(prompt) if (grepl("pos", prompt)) 9 else 1
  res <- run_rated(items6, rate, factors = list(tone = c("pos", "neg")),
                   prompt = "{{item}} {{tone}}", iterations = 4)
  bm <- llmsim::boot_means(res, "rating", n_iter = 2, repetitions = 10, seed = 1)
  expect_true("tone" %in% names(bm))
  expect_true(all(bm$boot_mean[bm$tone == "pos"] == 9))
  expect_true(all(bm$boot_mean[bm$tone == "neg"] == 1))
})

test_that("boot_means seed leaves the session's random numbers unchanged", {
  res <- run_rated(items6, value_of, iterations = 2)
  withr::local_seed(10); expected <- runif(1)
  set.seed(10)
  a <- llmsim::boot_means(res, "rating", n_iter = 1, repetitions = 3, seed = 99)
  expect_equal(runif(1), expected)
  b <- llmsim::boot_means(res, "rating", n_iter = 1, repetitions = 3, seed = 99)
  expect_equal(a, b)
})

test_that("grouping columns with missing values are handled", {
  res <- run_rated(items6, value_of, iterations = 2)
  expect_true(all(is.na(res$data$temperature)))
  bm <- llmsim::boot_means(res, "rating", group_by = c("model", "temperature"),
                           n_iter = 1, repetitions = 2)
  expect_equal(nrow(bm), 6 * 2)
  expect_false(anyNA(bm$boot_mean))
})

test_that("boot_correlations reports a spread that does not shrink with repetitions", {
  withr::local_seed(3)
  noisy <- function(prompt) value_of(prompt) + sample(-3:3, 1)
  res <- run_rated(items6, noisy, iterations = 10)
  joined <- llmsim::join_criterion(res, crit6, key_col = "item_text")
  few <- llmsim::boot_correlations(joined, "rating", "gold", n_iter = 1,
                                   repetitions = 50, seed = 1)
  many <- llmsim::boot_correlations(joined, "rating", "gold", n_iter = 1,
                                    repetitions = 400, seed = 1)
  width <- function(x) x$boot_ci_upper - x$boot_ci_lower
  # Bootstrap interval: about the same width; the standard error shrinks
  expect_lt(abs(width(many) - width(few)), 0.5 * width(few))
  expect_lt(many$se, few$se)
  expect_true(all(c("correlation", "boot_ci_lower", "boot_ci_upper", "se", "n") %in% names(many)))
})

test_that("evaluate_correlations does not pool the runs of a combined result", {
  rate_a <- function(prompt) value_of(prompt)
  rate_b <- function(prompt) 7 - value_of(prompt)
  a <- run_rated(items6, rate_a, iterations = 2)
  b <- run_rated(items6, rate_b, iterations = 2)
  combined <- llmsim::combine_simulations(a, b)
  joined <- llmsim::join_criterion(combined, crit6, key_col = "item_text")
  out <- llmsim::evaluate_correlations(joined, "rating", "gold")
  # Run a correlates +1, run b -1; pooled would be about 0 with 12 items
  expect_equal(out$correlation, 0)
  by_run <- llmsim::evaluate_correlations(joined, "rating", "gold",
                                         group_by = c("model", "simulation_id"))
  expect_equal(sort(by_run$correlation), c(-1, 1))
})

test_that("group_by on a criterion column correlates within its groups", {
  res <- run_rated(items6, value_of, iterations = 2)
  crit <- transform(crit6, half = rep(c("low", "high"), each = 3))
  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")
  out <- llmsim::evaluate_correlations(joined, "rating", "gold",
                                      group_by = c("model", "half"))
  expect_setequal(out$half, c("low", "high"))
  expect_equal(out$correlation, c(1, 1))
})

test_that("criterion columns are not treated as model output", {
  res <- run_rated(items6, value_of, iterations = 2)
  expect_warning(
    joined <- llmsim::join_criterion(res, crit6[1:4, ], key_col = "item_text",
                                     drop_unmatched = FALSE),
    "have no row in the criterion data"
  )
  agg <- llmsim::aggregate_simulation(joined, group_by = "model")
  expect_true("rating_agg" %in% names(agg))
  expect_false("gold_agg" %in% names(agg))
  mr <- llmsim::missingness_report(joined)
  expect_equal(mr$na_rate, 0)
  out <- paste(capture.output(summary(joined)), collapse = "\n")
  expect_false(grepl("\\bgold\\b", out))
})

test_that("join_criterion rejects duplicated criterion keys", {
  res <- run_rated(items6, value_of, iterations = 1)
  dup <- rbind(crit6, data.frame(item_text = "a", gold = 9))
  expect_error(llmsim::join_criterion(res, dup, key_col = "item_text"),
               "duplicated values.*a")
})

test_that("._ci() uses the t quantile with n - 1 degrees of freedom", {
  x <- c(0.6, 0.7, 0.8)
  ci <- llmsim:::._ci(x)
  half <- stats::qt(0.975, df = 2) * stats::sd(x) / sqrt(3)
  expect_equal(unname(ci), mean(x) + c(-1, 1) * half)
  # NA values do not count, fewer than two values give no interval
  expect_equal(llmsim:::._ci(c(x, NA)), ci)
  expect_true(all(is.na(llmsim:::._ci(0.5))))
})
