# --- remove_items / strip_items tests ---
#
# Regression coverage for redacting the verbatim item text from a sim_result
# while keeping the integer item_id index intact. Covers the post-hoc
# remove_items() helper, the combine/analysis interplay (n_items bookkeeping,
# ._assert_identical_item_sets), and the join_criterion(by/items) escape hatch.

make_strip_sim <- function(items, model = "m1") {
  n <- length(items)
  df <- data.frame(
    model = rep(model, n),
    item_id = seq_len(n),
    iteration = rep(1, n),
    system_prompt = "test",
    temperature = 0.7,
    condition_id = rep(1, n),
    number_of_retries = 0,
    seed = 42L
  )
  df$rating <- seq_len(n) %% 5 + 1
  structure(
    list(
      data = df,
      metadata = list(
        call = quote(llm_simulation()),
        call_args = list(items = items, iterations = 1),
        call_args_hash = "abc123",
        condition_grid = data.frame(model = model, condition_id = 1L),
        seeds = seq_len(n) + 100L,
        start_time = as.POSIXct("2025-01-01 10:00:00", tz = "UTC"),
        end_time = as.POSIXct("2025-01-01 10:05:00", tz = "UTC"),
        total_seconds = 300,
        package_version = "0.0.1",
        r_version = R.version.string,
        session_info = as.list(utils::sessionInfo()),
        factor_labels = list(),
        factor_mappings = list()
      )
    ),
    class = "sim_result"
  )
}

## --- remove_items() core behavior ---

test_that("remove_items redacts items but records the count", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  stripped <- remove_items(sim)

  expect_null(stripped$metadata$call_args$items)
  # Key is retained (so length(call_args) and structure are stable)
  expect_true("items" %in% names(stripped$metadata$call_args))
  # Item count is preserved for display / verification
  expect_equal(stripped$metadata$n_items, 3L)
})

test_that("remove_items leaves the data's item_id untouched", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  stripped <- remove_items(sim)
  expect_equal(stripped$data$item_id, 1:3)
})

test_that("remove_items does not modify the input in place", {
  sim <- make_strip_sim(c("Apple", "Banana"))
  before <- sim$metadata$call_args$items
  remove_items(sim)
  expect_equal(sim$metadata$call_args$items, before)
})

test_that("remove_items is idempotent", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  once <- remove_items(sim)
  twice <- remove_items(once)
  expect_null(twice$metadata$call_args$items)
  expect_equal(twice$metadata$n_items, once$metadata$n_items)
})

test_that("remove_items errors on non-sim_result input", {
  expect_error(remove_items(list(a = 1)), "sim_result")
})

## --- print / summary on stripped results ---

test_that("print and summary work on a stripped result", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  expect_output(print(stripped))
  expect_output(summary(stripped))
})

test_that("print shows the recorded item count, not 0, for stripped results", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  out <- paste(capture.output(print(stripped)), collapse = "\n")
  # The true count (3) must be reported; length(NULL) would misleadingly give 0
  expect_true(grepl("3", out))
})

## --- join_criterion with a stripped result ---

test_that("join_criterion by = 'item_id' works on a stripped result", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  crit <- data.frame(item_id = 1:3, gold = c(4.2, 3.1, 2.0), stringsAsFactors = FALSE)
  joined <- join_criterion(stripped, crit, key_col = "item_id", by = "item_id")
  expect_true("gold" %in% names(joined$data))
  # item_text must not be reintroduced
  expect_false("item_text" %in% names(joined$data))
})

test_that("join_criterion by = 'item_text' with items override works on stripped", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  crit <- data.frame(fruit = c("Apple", "Banana", "Cherry"), gold = c(4.2, 3.1, 2.0),
                     stringsAsFactors = FALSE)
  joined <- join_criterion(stripped, crit, key_col = "fruit", by = "item_text",
                           items = c("Apple", "Banana", "Cherry"))
  expect_true("gold" %in% names(joined$data))
})

test_that("join_criterion by = 'item_text' without items errors clearly on stripped", {
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry")))
  crit <- data.frame(fruit = c("Apple", "Banana", "Cherry"), gold = c(4.2, 3.1, 2.0),
                     stringsAsFactors = FALSE)
  expect_error(
    join_criterion(stripped, crit, key_col = "fruit", by = "item_text"),
    "item text"
  )
})

test_that("join_criterion default (item_text) still works on a non-stripped result", {
  sim <- make_strip_sim(c("Apple", "Banana", "Cherry"))
  crit <- data.frame(fruit = c("Apple", "Banana", "Cherry"), gold = c(4.2, 3.1, 2.0),
                     stringsAsFactors = FALSE)
  joined <- join_criterion(sim, crit, key_col = "fruit")
  expect_true("gold" %in% names(joined$data))
})

test_that("join_criterion rejects an invalid by value", {
  sim <- make_strip_sim(c("Apple", "Banana"))
  crit <- data.frame(x = 1:2, gold = 1:2, stringsAsFactors = FALSE)
  expect_error(join_criterion(sim, crit, key_col = "x", by = "bogus"), "by must be")
})

## --- combine_simulations n_items bookkeeping ---

test_that("combine_simulations carries n_items through for stripped runs", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y", "Z"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))

  expect_length(combined$metadata$n_items, 2)
  expect_equal(unlist(combined$metadata$n_items), c(3L, 3L))
})

test_that("combine_simulations records differing counts for stripped runs", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_equal(unlist(combined$metadata$n_items), c(3L, 2L))
})

## --- ._assert_identical_item_sets drives boot_means ---

test_that("boot_means runs when all runs are stripped with equal item counts", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y", "Z"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_silent(boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1))
})

test_that("boot_means errors when stripped runs have different item counts", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- remove_items(make_strip_sim(c("X", "Y"), model = "m2"))
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_error(
    boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1),
    "different item counts"
  )
})

test_that("boot_means errors when some runs are stripped and others are not", {
  a <- remove_items(make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1"))
  b <- make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m2")
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_error(
    boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1),
    "stripped"
  )
})

test_that("boot_means still runs on a combined non-stripped result with identical items", {
  a <- make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m1")
  b <- make_strip_sim(c("Apple", "Banana", "Cherry"), model = "m2")
  combined <- combine_simulations(a, b, names = c("A", "B"))
  expect_silent(boot_means(combined, llm_col = "rating", repetitions = 10, seed = 1))
})

## --- ._fmt_n_items display helper ---

test_that("._fmt_n_items reports count, stripped label, or NA gracefully", {
  # Single-run result with items
  with_items <- make_strip_sim(c("Apple", "Banana"))
  expect_equal(llmsim:::._fmt_n_items(with_items$metadata), "2")

  # Single-run result stripped
  stripped <- remove_items(make_strip_sim(c("Apple", "Banana")))
  expect_equal(llmsim:::._fmt_n_items(stripped$metadata), "2")

  # No items and no recorded count -> "(stripped)"
  bare <- with_items$metadata
  bare$call_args$items <- NULL
  expect_equal(llmsim:::._fmt_n_items(bare), "(stripped)")
})
