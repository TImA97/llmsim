# --- combine_simulations tests ---

make_mock_sim <- function(model, rows, extra_col = NULL) {
  df <- data.frame(
    model = rep(model, rows),
    item_id = 1:rows,
    iteration = rep(1, rows),
    system_prompt = "test",
    temperature = 0.7,
    condition_id = 1,
    number_of_retries = 0,
    seed = 42L
  )
  if (!is.null(extra_col)) {
    df$extra_col <- seq_len(rows)
  }
  structure(
    list(
      data = df,
      metadata = list(
        call = quote(llm_simulation()),
        call_args = list(items = paste0("item_", seq_len(rows)), iterations = 1),
        call_args_hash = digest::digest(model),
        condition_grid = data.frame(model = model, condition_id = 1L),
        seeds = seq_len(rows) + 100L,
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

## Basic combine tests

test_that("combines two sim_results with correct row count", {
  a <- make_mock_sim("m1", 5)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(a, b)
  expect_equal(nrow(combined[["data"]]), 8)
})

test_that("simulation_id column exists with correct values", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(a, b)
  expect_true("simulation_id" %in% names(combined[["data"]]))
  expect_equal(unique(combined[["data"]]$simulation_id), c("simulation_1", "simulation_2"))
})

test_that("named inputs preserve names as simulation_id", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(a, b, names = c("first", "second"))
  expect_equal(unique(combined[["data"]]$simulation_id), c("first", "second"))
})

test_that("accepts list input", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(list(a, b))
  expect_equal(nrow(combined[["data"]]), 6)
  expect_equal(length(unique(combined[["data"]]$simulation_id)), 2)
})

## Metadata merge tests

test_that("metadata fields are lists of length N for combined result", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(a, b)
  meta <- combined[["metadata"]]

  expect_equal(length(meta$call_args), 2)
  expect_equal(length(meta$call), 2)
  expect_equal(length(meta$call_args_hash), 2)
  expect_equal(length(meta$condition_grid), 2)
  expect_equal(length(meta$start_time), 2)
  expect_equal(length(meta$end_time), 2)
  expect_equal(length(meta$total_seconds), 2)
  expect_equal(length(meta$package_version), 2)
  expect_equal(length(meta$r_version), 2)
  expect_equal(length(meta$session_info), 2)
  expect_equal(length(meta$factor_mappings), 2)
})

test_that("seeds are concatenated matching combined data rows", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 4)
  combined <- combine_simulations(a, b)
  expect_equal(length(combined[["metadata"]]$seeds), 7)
})

## Column mismatch tests

test_that("errors when columns differ and force_join is FALSE", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3, extra_col = "yes")
  expect_error(combine_simulations(a, b), "different column sets")
})

test_that("force_join = TRUE proceeds with column mismatch", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3, extra_col = "yes")
  combined <- combine_simulations(a, b, force_join = TRUE)
  expect_equal(nrow(combined[["data"]]), 6)
  expect_true("extra_col" %in% names(combined[["data"]]))
  # Rows from sim_a should have NA for extra_col
  sim_a_rows <- combined[["data"]][combined[["data"]]$simulation_id == "simulation_1", ]
  expect_true(all(is.na(sim_a_rows$extra_col)))
})

## Validation tests

test_that("errors on non-sim_result input", {
  expect_error(combine_simulations(data.frame(x = 1), data.frame(x = 2)), "sim_result")
})

test_that("errors on single input", {
  a <- make_mock_sim("m1", 3)
  expect_error(combine_simulations(a), "At least two")
})

## Print and summary tests

test_that("print.sim_result works on combined result without error", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(a, b)
  expect_output(print(combined), "Simulations *: 2")
})

test_that("summary.sim_result works on combined result without error", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  combined <- combine_simulations(a, b)
  expect_output(summary(combined), "Summary of simulation")
})

## Chained combine tests: call_args and factor_mappings stay flat

test_that("chained combine produces flat call_args of correct length", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  # combine_simulations(combine_simulations(a, b), c)
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)

  ca <- abc[["metadata"]]$call_args
  expect_equal(length(ca), 3)
  # Each element should be a single call object with an "items" key
  for (i in seq_along(ca)) {
    expect_true(is.list(ca[[i]]))
    expect_true("items" %in% names(ca[[i]]))
    expect_true(is.character(ca[[i]]$items))
  }
})

test_that("deeply nested combine flattens call_args correctly", {
  a <- make_mock_sim("m1", 2)
  b <- make_mock_sim("m2", 2)
  c <- make_mock_sim("m3", 2)
  d <- make_mock_sim("m4", 2)
  # combine_simulations(combine_simulations(a, b), combine_simulations(c, d))
  ab <- combine_simulations(a, b)
  cd <- combine_simulations(c, d)
  abcd <- combine_simulations(ab, cd)

  ca <- abcd[["metadata"]]$call_args
  expect_equal(length(ca), 4)
  for (i in seq_along(ca)) {
    expect_true(is.list(ca[[i]]))
    expect_true("items" %in% names(ca[[i]]))
  }
})

test_that("chained combine preserves empty factor_mappings", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  # All have empty factor_mappings = list()
  # Chained combine needs force_join since ab has simulation_id col but c doesn't
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)

  fm <- abc[["metadata"]]$factor_mappings
  expect_equal(length(fm), 3)
  # Each should be an empty list (no slimmed factors)
  for (i in seq_along(fm)) {
    expect_true(is.list(fm[[i]]))
    expect_equal(length(fm[[i]]), 0)
  }
})

test_that("chained combine with non-empty factor_mappings preserves mappings", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  # Give b a non-empty factor mapping
  b[["metadata"]]$factor_mappings <- list(
    some_factor = data.frame(id = c("fa_1"), level = c("long factor level text"), stringsAsFactors = FALSE)
  )
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)

  fm <- abc[["metadata"]]$factor_mappings
  expect_equal(length(fm), 3)
  expect_equal(length(fm[[1]]), 0)   # a had empty
  expect_equal(length(fm[[2]]), 1)   # b had one mapping
  expect_equal(names(fm[[2]]), "some_factor")
  expect_equal(length(fm[[3]]), 0)   # c had empty
})

test_that("print and summary work on triple-combined result", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)
  expect_output(print(abc), "Simulations *: 3")
  expect_output(summary(abc), "Summary of simulation")
})

## Slim factor mappings: short factor levels should still produce mappings

test_that("._slim_factor_levels produces mapping for short factor levels", {
  df <- data.frame(
    model = "m1",
    item_id = 1:3,
    iteration = 1:3,
    system_prompt = "test",
    temperature = 0.7,
    condition_id = 1:3,
    number_of_retries = 0,
    seed = 42L,
    example = c("short", "also short", "")
  )
  factors <- list(example = c("short", "also short", ""))
  factor_labels <- list(example = c("ex_1", "ex_2", "ex_3"))
  result <- llmsim:::._slim_factor_levels(df, factors, factor_labels, max_text_length = 20)

  # Should have a mapping for example even though all levels are short
  expect_true("example" %in% names(result$factor_mappings))
  # Data frame should be unchanged (no slimming needed)
  expect_equal(result$result_df$example, c("short", "also short", ""))
})

test_that("._slim_factor_levels uses provided names regardless of length", {
  df <- data.frame(
    model = "m1",
    item_id = 1:2,
    iteration = 1:2,
    system_prompt = "test",
    temperature = 0.7,
    condition_id = 1:2,
    number_of_retries = 0,
    seed = 42L,
    example = c("short", paste("very long level text that exceeds limit ", 1))
  )
  factors <- list(example = c(short_label = "short", long_label = df$example[2]))
  factor_labels <- list(example = c("short_label", "long_label"))
  result <- llmsim:::._slim_factor_levels(df, factors, factor_labels, max_text_length = 20)

  # Names are used for ALL levels (even short ones)
  expect_true("example" %in% names(result$factor_mappings))
  expect_equal(result$result_df$example, c("short_label", "long_label"))
  expect_equal(result$factor_mappings$example$id, c("short_label", "long_label"))
  expect_equal(result$factor_mappings$example$level, df$example)
})

test_that("._slim_factor_levels still slims long factor levels", {
  df <- data.frame(
    model = "m1",
    item_id = 1:2,
    iteration = 1:2,
    system_prompt = "test",
    temperature = 0.7,
    condition_id = 1:2,
    number_of_retries = 0,
    seed = 42L,
    example = c("short", paste("very long level text that exceeds limit ", 1))
  )
  factors <- list(example = df$example)
  factor_labels <- list(example = c("example_1", "example_2"))
  result <- llmsim:::._slim_factor_levels(df, factors, factor_labels, max_text_length = 20)

  # Should have a mapping for example
  expect_true("example" %in% names(result$factor_mappings))
  # Data frame should have slimmed IDs
  expect_true(all(grepl("^example_", result$result_df$example)))
})

test_that("._slim_factor_levels treats NULL and 0 as disabling slimming", {
  df <- data.frame(
    model = "m1",
    item_id = 1:2,
    iteration = 1:2,
    system_prompt = "test",
    temperature = 0.7,
    condition_id = 1:2,
    number_of_retries = 0,
    seed = 42L,
    example = c("short", paste("very long level text that exceeds limit ", 1))
  )
  factors <- list(example = df$example)
  factor_labels <- list(example = c("example_1", "example_2"))

  # NULL disables slimming (previously crashed: "argument is of length zero")
  res_null <- llmsim:::._slim_factor_levels(df, factors, factor_labels, max_text_length = NULL)
  expect_equal(res_null$result_df$example, df$example)
  expect_identical(res_null$factor_mappings, list())

  # 0 also disables slimming
  res_zero <- llmsim:::._slim_factor_levels(df, factors, factor_labels, max_text_length = 0)
  expect_equal(res_zero$result_df$example, df$example)
  expect_identical(res_zero$factor_mappings, list())
})

## Chained combine: session_info flattening

test_that("chained combine produces flat session_info", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)

  si <- abc[["metadata"]]$session_info
  expect_equal(length(si), 3)
  for (i in seq_along(si)) {
    expect_true(is.list(si[[i]]))
    expect_true("platform" %in% names(si[[i]]))
  }
})

test_that("deeply nested combine flattens session_info", {
  a <- make_mock_sim("m1", 2)
  b <- make_mock_sim("m2", 2)
  c <- make_mock_sim("m3", 2)
  d <- make_mock_sim("m4", 2)
  ab <- combine_simulations(a, b)
  cd <- combine_simulations(c, d)
  abcd <- combine_simulations(ab, cd)

  si <- abcd[["metadata"]]$session_info
  expect_equal(length(si), 4)
  for (i in seq_along(si)) {
    expect_true("platform" %in% names(si[[i]]))
  }
})

## Chained combine: call flattening

test_that("chained combine produces flat call metadata", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)

  calls <- abc[["metadata"]]$call
  expect_equal(length(calls), 3)
  for (i in seq_along(calls)) {
    expect_true(is.null(calls[[i]]) || is.language(calls[[i]]))
  }
})

## Chained combine: condition_grid flattening

test_that("chained combine produces flat condition_grid metadata", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  ab <- combine_simulations(a, b)
  abc <- combine_simulations(ab, c, force_join = TRUE)

  cg <- abc[["metadata"]]$condition_grid
  expect_equal(length(cg), 3)
  for (i in seq_along(cg)) {
    expect_true(is.data.frame(cg[[i]]))
  }
})

## collision-free simulation_id in chained combines

test_that("chained combine produces unique simulation_ids without force_join", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  # Previously: required force_join = TRUE (simulation_id compared as a
  # regular column) and produced a duplicate "simulation_2".
  abc <- combine_simulations(combine_simulations(a, b), c)
  expect_equal(sort(unique(abc[["data"]]$simulation_id)),
               paste0("simulation_", 1:3))
  expect_equal(length(abc[["metadata"]]$call_args), 3)
})

test_that("combining a fresh result with a combined result works without force_join", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  ab <- combine_simulations(a, b)
  # c (fresh) + ab (combined): only column difference is simulation_id
  cab <- combine_simulations(c, ab)
  expect_equal(length(unique(cab[["data"]]$simulation_id)), 3)
  # Auto names continue the numeric sequence across ALL inputs
  expect_true("simulation_3" %in% unique(cab[["data"]]$simulation_id))
  expect_true(all(c("simulation_1", "simulation_2") %in%
                    unique(cab[["data"]]$simulation_id)))
})

test_that("symmetric combine renumbers the second combined input", {
  a <- make_mock_sim("m1", 2)
  b <- make_mock_sim("m2", 2)
  c <- make_mock_sim("m3", 2)
  d <- make_mock_sim("m4", 2)
  abcd <- combine_simulations(combine_simulations(a, b),
                              combine_simulations(c, d))
  # First input keeps its IDs; the second input's overlapping sequence
  # is shifted to continue after them.
  expect_equal(sort(unique(abcd[["data"]]$simulation_id)),
               paste0("simulation_", 1:4))
  expect_equal(length(abcd[["metadata"]]$call_args), 4)
})

test_that("simulation_ids metadata maps one-to-one to flattened call_args", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  abc <- combine_simulations(combine_simulations(a, b), c)
  expect_equal(abc[["metadata"]]$simulation_ids,
               list("simulation_1", "simulation_2", "simulation_3"))

  # Per-sim rows in print() must sum to the total row count (previously
  # one row mapped to a phantom NA simulation_id).
  out <- capture.output(print(abc))
  lines <- grep("sim [0-9]+:", out, value = TRUE)
  expect_length(lines, 3)
  row_counts <- as.integer(sub(".*iterations, ", "", sub(" rows$", "", lines)))
  expect_equal(sum(row_counts), nrow(abc[["data"]]))
})

test_that("list input mixing fresh and combined results continues the sequence", {
  a <- make_mock_sim("m1", 2)
  b <- make_mock_sim("m2", 2)
  x <- make_mock_sim("mx", 2)
  y <- make_mock_sim("my", 2)
  ab <- combine_simulations(a, b)
  all4 <- combine_simulations(list(x, ab, y))
  expect_equal(sort(unique(all4[["data"]]$simulation_id)),
               paste0("simulation_", 1:4))
})

test_that("names applies only to inputs without simulation_id", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  ab <- combine_simulations(a, b)
  # Only c is fresh, so names must have length 1 (previously it had to
  # have length 2 and the entry for ab was silently ignored).
  expect_error(combine_simulations(c, ab, names = c("x", "y")),
               "Must have length 1")
  renamed <- combine_simulations(c, ab, names = "myrun")
  expect_true("myrun" %in% unique(renamed[["data"]]$simulation_id))
  # Existing IDs of the combined input are preserved
  expect_true(all(c("simulation_1", "simulation_2") %in%
                    unique(renamed[["data"]]$simulation_id)))
})

test_that("an explicit user name keeps priority; the other input is shifted", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  # c (fresh) keeps the user-assigned ID; the combined input's sequence
  # is shifted to stay unique.
  f <- combine_simulations(c, combine_simulations(a, b),
                           names = "simulation_2")
  expect_equal(sort(unique(f[["data"]]$simulation_id)),
               paste0("simulation_", 2:4))
})

test_that("colliding custom names between two combined inputs error clearly", {
  a <- make_mock_sim("m1", 3)
  b <- make_mock_sim("m2", 3)
  c <- make_mock_sim("m3", 3)
  d <- make_mock_sim("m4", 3)
  ab <- combine_simulations(a, b, names = c("batch_a", "batch_b"))
  cd <- combine_simulations(c, d, names = c("batch_a", "batch_c"))
  expect_error(combine_simulations(ab, cd), "custom simulation_id")
})

test_that("slimmed factor IDs refer to the same text across combined runs", {
  long_a <- "A very long example text number one"
  long_b <- "Completely different example text two"
  make_run <- function(levels) {
    design <- llmsim::create_design(
      prompt = "Rate {{item}}. {{ex}}", items = c("x", "y"), models = "m1",
      system_prompt = "", factors = list(ex = levels)
    )
    llmsim::llm_simulation(design, iterations = 1, verbose = FALSE,
                           response_schema = ellmer::type_object(rating = ellmer::type_integer()))
  }
  local_mocked_bindings(
    ._create_chat_handle = function(...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = NA, failure_reason = NA))
    },
    .package = "llmsim"
  )
  a <- make_run(c(long_a, long_b))
  b <- make_run(c(long_b, long_a))   # same texts, opposite order
  expect_equal(a$metadata$factor_mappings$ex$level[1], long_a)
  expect_equal(b$metadata$factor_mappings$ex$level[1], long_b)

  combined <- llmsim::combine_simulations(a, b)
  # Each ID stands for one text in both runs
  text_of <- function(run_idx, id) {
    m <- combined$metadata$factor_mappings[[run_idx]]$ex
    m$level[m$id == id]
  }
  rows_b <- combined$data[combined$data$simulation_id == "simulation_2", ]
  expect_true(all(vapply(rows_b$ex, function(id) text_of(2, id), "") %in% c(long_a, long_b)))
  expect_equal(text_of(1, "ex_1"), long_a)
  expect_equal(text_of(2, "ex_1"), long_a)
  # Grouping by the factor no longer mixes the two texts
  agg <- llmsim::aggregate_simulation(combined, group_by = "ex")
  expect_equal(nrow(agg), 2)
  expect_equal(agg$rating_n, c(4, 4))
})

test_that("names given to the inputs become their IDs and stay out of the metadata", {
  combined <- llmsim::combine_simulations(pilot = example_sim, main = example_sim)
  expect_equal(sort(unique(as.character(combined$data$simulation_id))), c("main", "pilot"))
  expect_null(names(combined$metadata$call_args))
  # The value range is still read per run
  expect_equal(llmsim:::._recorded_value_range(combined, "rating")$range, c(1, 9))
  # `names` takes precedence; a list works the same way
  combined <- llmsim::combine_simulations(list(a = example_sim, b = example_sim),
                                          names = c("x", "y"))
  expect_equal(sort(unique(as.character(combined$data$simulation_id))), c("x", "y"))
})

test_that("columns with different kinds of values are named in the error", {
  b <- example_sim
  b$data$rating <- as.character(b$data$rating)
  expect_error(llmsim::combine_simulations(example_sim, b),
               "rating: number \\(simulation_1\\), text \\(simulation_2\\)")
})
