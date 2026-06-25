# --- extend_simulation tests ---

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

# Helper: build a mock sim_result for use as the "original"
mock_sim_result <- function(dispatch_fn = mock_dispatch_always_ok(list(rating = 4L))) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(dispatch_fn, {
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

# ---- Input validation ----

test_that("extend_simulation errors on non-sim_result input", {
  expect_error(
    llmsim::extend_simulation(data.frame(x = 1)),
    "sim_result"
  )
})

# ---- Happy path: extend with new n_iter ----

test_that("extend_simulation returns sim_result with combined rows", {
  original <- mock_sim_result()
  orig_rows <- nrow(original$data)

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      n_iter = 2,
      verbose = FALSE
    )
  })

  expect_s3_class(extended, "sim_result")
  # Original: 2 items * 1 model * 1 iter = 2 rows
  # Extended: 2 items * 1 model * 2 iter = 4 rows
  # Total: 6 rows
  expect_equal(nrow(extended$data), orig_rows + 2 * orig_rows)
})

# ---- Simulation ID column ----

test_that("extend_simulation adds simulation_id with original/extended labels", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(original, n_iter = 1, verbose = FALSE)
  })

  expect_true("simulation_id" %in% names(extended$data))
  expect_equal(
    sort(unique(extended$data$simulation_id)),
    c("extended", "original")
  )
})

# ---- Parameter preservation ----

test_that("extend_simulation preserves original provider and host_url", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 3L)), {
    extended <- llmsim::extend_simulation(original, n_iter = 1, verbose = FALSE)
  })

  # The extended run's call_args should still have original provider/host_url
  # Since combine_sims stores metadata as lists, check the extended portion
  ext_call_args <- extended$metadata$call_args[[2]]
  expect_equal(ext_call_args$provider, "ollama")
  expect_equal(ext_call_args$host_url, "http://localhost:11434")
})

# ---- Parameter override: changing items ----

test_that("extend_simulation applies new items parameter", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      items = c("X", "Y", "Z"),
      n_iter = 1,
      verbose = FALSE
    )
  })

  # Original: 2 rows (2 items), Extended: 3 rows (3 items)
  expect_equal(nrow(extended$data), 5)
})

# ---- Parameter override: changing models ----

test_that("extend_simulation applies new models parameter", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      models = c("m1", "m2"),
      n_iter = 1,
      verbose = FALSE
    )
  })

  # Original: 2 items * 1 model = 2 rows
  # Extended: 2 items * 2 models = 4 rows
  expect_equal(nrow(extended$data), 6)
})

# ---- Parameter override: changing temperature ----

test_that("extend_simulation applies new temperature parameter", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      temperature = 0.2,
      n_iter = 1,
      verbose = FALSE
    )
  })

  # Extended portion should have temperature = 0.2
  ext_rows <- extended$data[extended$data$simulation_id == "extended", ]
  expect_true(all(ext_rows$temperature == 0.2))
  # Original portion should still have temperature = 0.7
  orig_rows <- extended$data[extended$data$simulation_id == "original", ]
  expect_true(all(orig_rows$temperature == 0.7))
})

# ---- Column mismatch: different response_schema uses force_join ----

test_that("extend_simulation handles schema change via force_join", {
  original <- mock_sim_result()

  new_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating"),
    detail = ellmer::type_string("Detail")
  )

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L, detail = "good")), {
    extended <- llmsim::extend_simulation(
      original,
      response_schema = new_schema,
      n_iter = 1,
      verbose = FALSE
    )
  })

  # Should not error — force_join = TRUE handles column mismatch
  expect_s3_class(extended, "sim_result")
  expect_true("detail" %in% names(extended$data))
  # Original rows should have NA for the new column
  orig_rows <- extended$data[extended$data$simulation_id == "original", ]
  expect_true(all(is.na(orig_rows$detail)))
})

# ---- No parameter changes: should still run and combine ----

test_that("extend_simulation with no changes re-runs and combines", {
  original <- mock_sim_result()
  orig_rows <- nrow(original$data)

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(original, verbose = FALSE)
  })

  # Same design, same n_iter = 1, so extended has same row count
  expect_equal(nrow(extended$data), 2 * orig_rows)
})

# ---- Nested extend: extending an already-extended result ----

test_that("extend_simulation handles already-extended sim_result", {
  original <- mock_sim_result()
  orig_rows <- nrow(original$data)

  # First extend
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    first_ext <- llmsim::extend_simulation(original, n_iter = 1, verbose = FALSE)
  })

  # Second extend — this is the critical path: metadata$call_args is a list of lists
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    second_ext <- llmsim::extend_simulation(
      first_ext,
      items = c("X", "Y"),
      n_iter = 1,
      verbose = FALSE
    )
  })

  # First extend: 2 orig + 2 extended = 4 rows total
  # Second extend: re-runs with 2 items ("X", "Y") → 2 new rows
  # Total: 4 + 2 = 6
  expect_equal(nrow(second_ext$data), 6)
  expect_s3_class(second_ext, "sim_result")
})
