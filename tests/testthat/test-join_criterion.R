# --- join_criterion ---

# Shared fixtures (mirrored from test-analysis.R)
response_schema <- ellmer::type_object(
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

mock_sim_result <- function(dispatch_fn = mock_dispatch_always_ok(list(rating = 4L, confidence = 3L)),
                            items = c("A", "B")) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = items,
    factors = list(style = c("formal", "informal")),
    models = "llama3",
    system_prompt = "You are a rater."
  )
  run_with_mock(dispatch_fn, {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      provider = "ollama",
      host_url = "http://localhost:11434",
      iterations = 1,
      response_schema = response_schema
    )
  })
}

test_that("join_criterion appends criterion columns to results", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_s3_class(joined, "sim_result")
  # All original result columns present
  expect_true(all(c("model", "item_id", "rating") %in% names(joined$data)))
  # Criterion column added
  expect_true("gold_rating" %in% names(joined$data))
  # Same number of rows (left join on item_id)
  expect_equal(nrow(joined$data), nrow(res$data))
  # Criterion columns tracked in metadata
  expect_true("criterion_cols" %in% names(joined$metadata))
  expect_true("gold_rating" %in% joined$metadata$criterion_cols)
})

test_that("join_criterion adds only selected add_cols", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    category = c("fruit", "fruit"),
    notes = c("long text here", "more text"),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text",
                                   add_cols = "gold_rating")

  expect_true("gold_rating" %in% names(joined$data))
  expect_false("category" %in% names(joined$data))
  expect_false("notes" %in% names(joined$data))
})

test_that("join_criterion adds multiple add_cols", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    category = c("fruit", "fruit"),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text",
                                   add_cols = c("gold_rating", "category"))

  expect_true("gold_rating" %in% names(joined$data))
  expect_true("category" %in% names(joined$data))
})

test_that("join_criterion suffixes duplicate column names", {
  res <- mock_sim_result()
  # 'style' column exists in both results and criterion
  crit <- data.frame(
    item_text = c("A", "B"),
    style = c("gold_formal", "gold_informal"),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_true("style" %in% names(joined$data))         # original result column
  expect_true("style.criterion" %in% names(joined$data))   # criterion column suffixed
})

test_that("join_criterion preserves row count when all items match", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")
  expect_equal(nrow(joined$data), nrow(res$data))
})

test_that("join_criterion drops NA rows when criterion misses items", {
  res <- mock_sim_result()
  # Only item "A" in criterion, "B" missing
  crit <- data.frame(
    item_text = c("A"),
    gold_rating = c(4.2),
    stringsAsFactors = FALSE
  )

  expect_warning(
    joined <- llmsim::join_criterion(res, crit, key_col = "item_text"),
    "1 of 2 items of the result have no row.*\"B\".*removed"
  )
  # Rows for item "B" get NA gold_rating from the merge and are dropped
  expect_true(nrow(joined$data) < nrow(res$data))
})

test_that("join_criterion keeps unmatched rows when drop_unmatched = FALSE", {
  res <- mock_sim_result()
  # Only item "A" in criterion, "B" missing
  crit <- data.frame(
    item_text = c("A"),
    gold_rating = c(4.2),
    stringsAsFactors = FALSE
  )

  expect_warning(
    joined <- llmsim::join_criterion(res, crit, key_col = "item_text",
                                     drop_unmatched = FALSE),
    "kept with NA criterion values"
  )
  # All original rows kept
  expect_equal(nrow(joined$data), nrow(res$data))
  # Item "B" rows have NA gold_rating
  b_rows <- joined$data$item_id == 2
  expect_true(any(b_rows))
  expect_true(all(is.na(joined$data$gold_rating[b_rows])))
  # Item "A" rows have gold_rating
  a_rows <- joined$data$item_id == 1
  expect_true(all(!is.na(joined$data$gold_rating[a_rows])))
})

test_that("join_criterion errors on bad key_col", {
  res <- mock_sim_result()
  crit <- data.frame(x = 1, y = 2)
  expect_error(llmsim::join_criterion(res, crit, key_col = "nonexistent"))
})

test_that("join_criterion errors on bad add_cols", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )
  expect_error(llmsim::join_criterion(res, crit, key_col = "item_text",
                                      add_cols = "nonexistent"))
})

test_that("join_criterion errors on non-sim_result input", {
  crit <- data.frame(item_text = c("A", "B"), gold = 1:2)
  expect_error(llmsim::join_criterion(data.frame(x = 1), crit, key_col = "item_text"))
})

test_that("join_criterion tracks criterion_cols in metadata", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    category = c("fruit", "fruit"),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_true("criterion_cols" %in% names(joined$metadata))
  expect_true("gold_rating" %in% joined$metadata$criterion_cols)
  expect_true("category" %in% joined$metadata$criterion_cols)
  # key_col should not be in criterion_cols
  expect_false("item_text" %in% joined$metadata$criterion_cols)
})

test_that("join_criterion criterion_cols reflects renamed columns", {
  res <- mock_sim_result()
  # 'style' exists in both results and criterion -> becomes 'style.criterion'
  crit <- data.frame(
    item_text = c("A", "B"),
    style = c("gold_formal", "gold_informal"),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_true("style.criterion" %in% joined$metadata$criterion_cols)
  expect_false("style" %in% joined$metadata$criterion_cols)
})

test_that("join_criterion preserves original sim_result metadata", {
  res <- mock_sim_result()
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_equal(joined$metadata$call_args, res$metadata$call_args)
  expect_equal(joined$metadata$start_time, res$metadata$start_time)
  expect_equal(joined$metadata$seeds, res$metadata$seeds)
})

# --- Combined results (2.2 — option b: per-simulation join) ---
# item_id is only meaningful relative to each run's own items vector, so a
# combined result (simulation_id column) is joined by resolving each row's
# item text from that run's stored call_args.

test_that("join_criterion joins combined results (identical items across runs)", {
  combined <- llmsim::combine_simulations(
    mock_sim_result(), mock_sim_result(), names = c("a", "b")
  )
  expect_true("simulation_id" %in% names(combined$data))

  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(combined, crit, key_col = "item_text")

  expect_s3_class(joined, "sim_result")
  # All rows kept (every item matches the criterion)
  expect_equal(nrow(joined$data), nrow(combined$data))
  # Criterion column added and tracked in metadata
  expect_true("gold_rating" %in% names(joined$data))
  expect_true("gold_rating" %in% joined$metadata$criterion_cols)
  # Each run's rows resolved against its own items vector
  expect_true(all(joined$data$gold_rating[joined$data$item_id == 1] == 4.2))
  expect_true(all(joined$data$gold_rating[joined$data$item_id == 2] == 3.1))
  # Per-run call_args preserved
  expect_equal(length(joined$metadata$call_args), 2L)
})

test_that("join_criterion resolves items per run when item sets differ", {
  res_a <- mock_sim_result(items = c("A", "B"))
  res_b <- mock_sim_result(items = c("C", "D"))
  combined <- llmsim::combine_simulations(res_a, res_b, names = c("a", "b"))

  crit <- data.frame(
    item_text = c("A", "B", "C", "D"),
    gold_rating = c(1.1, 2.2, 3.3, 4.4),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(combined, crit, key_col = "item_text")

  expect_equal(nrow(joined$data), nrow(combined$data))
  a_rows <- joined$data$simulation_id == "a"
  b_rows <- joined$data$simulation_id == "b"
  # Run "a": item_id 1 -> "A" -> 1.1, item_id 2 -> "B" -> 2.2
  expect_true(all(joined$data$gold_rating[a_rows & joined$data$item_id == 1] == 1.1))
  expect_true(all(joined$data$gold_rating[a_rows & joined$data$item_id == 2] == 2.2))
  # Run "b": item_id 1 -> "C" -> 3.3, item_id 2 -> "D" -> 4.4
  expect_true(all(joined$data$gold_rating[b_rows & joined$data$item_id == 1] == 3.3))
  expect_true(all(joined$data$gold_rating[b_rows & joined$data$item_id == 2] == 4.4))
})

test_that("join_criterion drops unmatched runs' rows when drop_unmatched = TRUE", {
  res_a <- mock_sim_result(items = c("A", "B"))
  res_b <- mock_sim_result(items = c("C", "D"))
  combined <- llmsim::combine_simulations(res_a, res_b, names = c("a", "b"))

  # Criterion covers only run "a"'s items
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(1.1, 2.2),
    stringsAsFactors = FALSE
  )

  expect_warning(
    joined <- llmsim::join_criterion(combined, crit, key_col = "item_text"),
    "2 of 4 items .*\"C\", \"D\""
  )

  expect_equal(nrow(joined$data), nrow(res_a$data))
  expect_true(all(joined$data$simulation_id == "a"))
})

test_that("join_criterion keeps unmatched runs' rows (NA-filled) when drop_unmatched = FALSE", {
  res_a <- mock_sim_result(items = c("A", "B"))
  res_b <- mock_sim_result(items = c("C", "D"))
  combined <- llmsim::combine_simulations(res_a, res_b, names = c("a", "b"))

  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(1.1, 2.2),
    stringsAsFactors = FALSE
  )

  expect_warning(
    joined <- llmsim::join_criterion(combined, crit, key_col = "item_text",
                                     drop_unmatched = FALSE),
    "have no row in the criterion data"
  )

  expect_equal(nrow(joined$data), nrow(combined$data))
  b_rows <- joined$data$simulation_id == "b"
  expect_true(any(b_rows))
  expect_true(all(is.na(joined$data$gold_rating[b_rows])))
  a_rows <- joined$data$simulation_id == "a"
  expect_true(all(!is.na(joined$data$gold_rating[a_rows])))
})

test_that("join_criterion suffixes duplicate column names on combined results", {
  combined <- llmsim::combine_simulations(
    mock_sim_result(), mock_sim_result(), names = c("a", "b")
  )
  # 'style' exists in both the results and the criterion
  crit <- data.frame(
    item_text = c("A", "B"),
    style = c("gold_formal", "gold_informal"),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(combined, crit, key_col = "item_text")

  expect_true("style" %in% names(joined$data))
  expect_true("style.criterion" %in% names(joined$data))
  expect_true("style.criterion" %in% joined$metadata$criterion_cols)
})

test_that("join_criterion errors name the offending run for bad item_ids", {
  combined <- llmsim::combine_simulations(
    mock_sim_result(), mock_sim_result(), names = c("a", "b")
  )
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  # Out of range in run "a" (first rows belong to run "a")
  bad <- combined
  bad$data$item_id[1] <- 99
  expect_error(
    llmsim::join_criterion(bad, crit, key_col = "item_text"),
    "simulation 'a'"
  )

  # NA in run "a"
  bad_na <- combined
  bad_na$data$item_id[1] <- NA
  expect_error(
    llmsim::join_criterion(bad_na, crit, key_col = "item_text"),
    "simulation 'a'"
  )
})

test_that("join_criterion errors on combined results whose call_args cannot be mapped", {
  combined <- llmsim::combine_simulations(
    mock_sim_result(), mock_sim_result(), names = c("a", "b")
  )
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  # Malformed: fewer call_args entries than distinct simulation IDs
  bad <- combined
  bad$metadata$call_args <- combined$metadata$call_args[1:1]
  expect_error(
    llmsim::join_criterion(bad, crit, key_col = "item_text"),
    "Cannot match the runs of this combined result to their item lists"
  )
})

test_that("join_criterion handles a single-run result carrying a simulation_id column", {
  res <- mock_sim_result()
  res$data$simulation_id <- "only"
  crit <- data.frame(
    item_text = c("A", "B"),
    gold_rating = c(4.2, 3.1),
    stringsAsFactors = FALSE
  )

  joined <- llmsim::join_criterion(res, crit, key_col = "item_text")

  expect_equal(nrow(joined$data), nrow(res$data))
  expect_true("gold_rating" %in% names(joined$data))
})


test_that("join_criterion reports unmatched entries in both directions", {
  res <- mock_sim_result()                      # items "A" and "B"
  crit <- data.frame(item_text = c("A", "b ", "C", "D"), gold_rating = 1:4,
                     stringsAsFactors = FALSE)
  msgs <- character()
  expect_warning(
    withCallingHandlers(
      llmsim::join_criterion(res, crit, key_col = "item_text"),
      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
    ),
    "only in upper/lower case or spaces: \"B\""
  )
  expect_match(msgs, "3 of 4 rows of the criterion data match no item", all = FALSE)
  expect_match(msgs, "\"b \", \"C\", \"D\"", all = FALSE)
})

test_that("join_criterion is silent when all items match, also by item_id", {
  expect_no_warning(expect_no_message(
    llmsim::join_criterion(example_sim, example_criterion, key_col = "item_text")
  ))
  crit_id <- data.frame(item_id = 1:21, gold_rating = c(example_criterion$gold_rating, 5))
  expect_message(
    expect_no_warning(llmsim::join_criterion(example_sim, crit_id, key_col = "item_id",
                                             by = "item_id")),
    "1 of 21 rows of the criterion data match no item.*\"21\""
  )
})
