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

# Helper: build a mock sim_result for use as the "original"
mock_sim_result <- function(dispatch_fn = mock_dispatch_always_ok(list(rating = 4L))) {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  run_with_mock(dispatch_fn, {
    llmsim::llm_simulation(
      verbose = FALSE,
      design          = design,
      iterations          = 1,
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
      iterations = 2,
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

test_that("extend_simulation adds simulation_id with numerical labels", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  expect_true("simulation_id" %in% names(extended$data))
  expect_equal(
    sort(unique(extended$data$simulation_id)),
    c("simulation_1", "simulation_2")
  )
})

# ---- Parameter preservation ----

test_that("extend_simulation preserves original provider and host_url", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 3L)), {
    extended <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  # The extended run's call_args should still have original provider/host_url
  # Since combine_simulations stores metadata as lists, check the extended portion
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
      iterations = 1,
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
      iterations = 1,
      verbose = FALSE
    )
  })

  # Original: 2 items * 1 model = 2 rows
  # Extended: 2 items * 2 models = 4 rows
  expect_equal(nrow(extended$data), 6)
})

# ---- Parameter override: changing ellmer_params (temperature) ----

test_that("extend_simulation applies new ellmer_params", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      ellmer_params = list(temperature = 0.2),
      iterations = 1,
      verbose = FALSE
    )
  })

  # Extended portion should have temperature = 0.2
  ext_rows <- extended$data[extended$data$simulation_id == "simulation_2", ]
  expect_true(all(ext_rows$temperature == 0.2))
  # Original portion was run without ellmer_params -> temperature is NA
  orig_rows <- extended$data[extended$data$simulation_id == "simulation_1", ]
  expect_true(all(is.na(orig_rows$temperature)))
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
      iterations = 1,
      verbose = FALSE
    )
  })

  # Should not error — force_join = TRUE handles column mismatch
  expect_s3_class(extended, "sim_result")
  expect_true("detail" %in% names(extended$data))
  # Original rows should have NA for the new column
  orig_rows <- extended$data[extended$data$simulation_id == "simulation_1", ]
  expect_true(all(is.na(orig_rows$detail)))
})

# ---- No parameter changes: should still run and combine ----

test_that("extend_simulation with no changes re-runs and combines", {
  original <- mock_sim_result()
  orig_rows <- nrow(original$data)

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(original, verbose = FALSE)
  })

  # Same design, same iterations = 1, so extended has same row count
  expect_equal(nrow(extended$data), 2 * orig_rows)
})

# ---- Nested extend: extending an already-extended result ----

test_that("extend_simulation handles already-extended sim_result", {
  original <- mock_sim_result()
  orig_rows <- nrow(original$data)

  # First extend
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    first_ext <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  # Second extend — this is the critical path: metadata$call_args is a list of lists
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    second_ext <- llmsim::extend_simulation(
      first_ext,
      items = c("X", "Y"),
      iterations = 1,
      verbose = FALSE
    )
  })

  # First extend: 2 orig + 2 extended = 4 rows total
  # Second extend: re-runs with 2 items ("X", "Y") → 2 new rows
  # Total: 4 + 2 = 6
  expect_equal(nrow(second_ext$data), 6)
  expect_s3_class(second_ext, "sim_result")
})

# ---- Chained extend: 3x extend, print and summary must not crash ----

test_that("chained 3x extend_simulation does not crash print or summary", {
  original <- mock_sim_result()

  # First extend
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext1 <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  # Second extend
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext2 <- llmsim::extend_simulation(ext1, iterations = 1, verbose = FALSE)
  })

  # Third extend
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext3 <- llmsim::extend_simulation(ext2, iterations = 1, verbose = FALSE)
  })

  # print() must handle the metadata of a chained extension
  expect_output(print(ext3))

  # summary() must not crash
  expect_output(summary(ext3))

  # summary with outlier removal must not crash
  expect_output(summary(ext3, remove_outliers = TRUE))
})

# ---- Metadata flattening: total_seconds must be a flat list after chained combine ----

test_that("chained extend produces flat metadata not nested lists", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext1 <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext2 <- llmsim::extend_simulation(ext1, iterations = 1, verbose = FALSE)
  })

  # total_seconds should be a flat list of numeric scalars, not nested lists
  ts <- ext2$metadata$total_seconds
  expect_true(is.list(ts))
  expect_true(all(vapply(ts, function(x) !is.list(x), logical(1))))
  expect_equal(length(ts), 3)  # original + 2 extended runs
})

test_that("chained extend call_args are flat call objects not nested", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext1 <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext2 <- llmsim::extend_simulation(ext1, iterations = 1, verbose = FALSE)
  })

  ca <- ext2$metadata$call_args
  expect_equal(length(ca), 3)
  for (i in seq_along(ca)) {
    expect_true(is.list(ca[[i]]), info = paste("call_args[[", i, "]] is a list"))
    expect_true("items" %in% names(ca[[i]]), info = paste("call_args[[", i, "]] has items key"))
    expect_true(is.character(ca[[i]]$items), info = paste("call_args[[", i, "]]$items is character"))
  }
})

test_that("chained 3x extend call_args structure is flat", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext1 <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext2 <- llmsim::extend_simulation(ext1, iterations = 1, verbose = FALSE)
  })

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext3 <- llmsim::extend_simulation(ext2, iterations = 1, verbose = FALSE)
  })

  ca <- ext3$metadata$call_args
  expect_equal(length(ca), 4)  # original + 3 extended
  for (i in seq_along(ca)) {
    expect_true(is.list(ca[[i]]))
    expect_true("items" %in% names(ca[[i]]))
    expect_true(is.character(ca[[i]]$items))
  }
})

test_that("print output after chained extend shows correct simulation count", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext1 <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext2 <- llmsim::extend_simulation(ext1, iterations = 1, verbose = FALSE)
  })

  output <- capture.output(print(ext2))
  expect_true(any(grepl("Simulations *: 3", output)))
})

test_that("extend_simulation derives next_id from custom-named combined results", {
  # Custom simulation_id names are not part of the numeric
  # "simulation_<n>" sequence, so the new run must not get "simulation_NA".
  res_a <- mock_sim_result()
  res_b <- mock_sim_result()
  combined <- llmsim::combine_simulations(
    res_a, res_b, names = c("batch_a", "batch_b")
  )

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      combined, iterations = 1, verbose = FALSE
    )
  })

  # Custom names are preserved; the new run gets the next count-based ID.
  expect_equal(
    sort(unique(extended$data$simulation_id)),
    c("batch_a", "batch_b", "simulation_3")
  )
})

# ---- Checkpointing of the extended run ----

test_that("extend_simulation checkpoints the extended run when checkpoint_dir is set", {
  original <- mock_sim_result()
  ckpt_dir <- tempfile("extend_ckpt")
  on.exit(unlink(ckpt_dir, recursive = TRUE))

  extended <- run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    llmsim::extend_simulation(
      original,
      iterations = 2,
      verbose = FALSE,
      checkpoint = checkpoint_options(dir = ckpt_dir, interval = 1, cleanup = FALSE))
  })

  # A checkpoint of the extended run was written and retained
  expect_true(file.exists(file.path(ckpt_dir, "checkpoint.rds")))
  # And the combined result is complete
  expect_equal(nrow(extended$data), 6L)
})

test_that("re-running extend_simulation with the same checkpoint resumes without new calls", {
  original <- mock_sim_result()
  ckpt_dir <- tempfile("extend_ckpt_resume")
  on.exit(unlink(ckpt_dir, recursive = TRUE))

  dispatch_count <- 0L
  counting_dispatch <- function() {
    base_fn <- mock_dispatch_always_ok(list(rating = 5L))
    function(chat_handle, prompt, response_schema) {
      dispatch_count <<- dispatch_count + 1L
      base_fn(chat_handle, prompt, response_schema)
    }
  }

  ext_args <- list(
    iterations = 2, verbose = FALSE,
    checkpoint = checkpoint_options(dir = ckpt_dir, interval = 1, cleanup = FALSE)
  )

  run_with_mock(counting_dispatch(), {
    extended1 <- do.call(llmsim::extend_simulation,
                         c(list(original), ext_args))
  })
  first_count <- dispatch_count
  expect_true(first_count > 0L)

  # Same arguments + same checkpoint_dir: the extended run is already
  # complete, so the resume must not dispatch a single new call.
  dispatch_count <- 0L
  run_with_mock(counting_dispatch(), {
    extended2 <- do.call(llmsim::extend_simulation,
                         c(list(original), ext_args))
  })
  expect_equal(dispatch_count, 0L)
  expect_equal(nrow(extended2$data), nrow(extended1$data))
})

# ---- extend on top of a chained combine ----

test_that("extend_simulation on a chained combine keeps all simulation_ids unique", {
  original <- mock_sim_result()

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext1 <- llmsim::extend_simulation(original, iterations = 1, verbose = FALSE)
  })

  # Extend the already-combined result once more. Previously the new run
  # collided with an existing simulation_id (duplicate IDs in the data).
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    ext2 <- llmsim::extend_simulation(ext1, iterations = 1, verbose = FALSE)
  })

  expect_equal(sort(unique(ext2$data$simulation_id)),
               paste0("simulation_", 1:3))
  expect_equal(length(ext2$metadata$call_args), 3)
  # The explicit per-run mapping is stored and aligned with call_args
  expect_equal(ext2$metadata$simulation_ids,
               list("simulation_1", "simulation_2", "simulation_3"))
  # print() must map each run to exactly its own rows
  out <- capture.output(print(ext2))
  lines <- grep("sim [0-9]+:", out, value = TRUE)
  expect_length(lines, 3)
  row_counts <- as.integer(sub(".*iterations, ", "", sub(" rows$", "", lines)))
  expect_equal(sum(row_counts), nrow(ext2$data))
})

test_that("extend_simulation drops per-model settings of removed models and accepts a new endpoint", {
  local_mocked_bindings(
    ._create_chat_handle = function(provider, model, host_url, ...) list(),
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      list(parsed = list(rating = 1L),
           metadata = list(duration_ms = 1, tokens_in = 1L, tokens_out = 1L,
                           cost_usd = NA, failure_reason = NA))
    },
    .package = "llmsim"
  )
  design <- llmsim::create_design(prompt = "Rate {{item}}.", items = c("A", "B"),
                                  models = c("m1", "m2"), system_prompt = "")
  base <- llmsim::llm_simulation(
    design, iterations = 1, verbose = FALSE,
    response_schema = ellmer::type_object(rating = ellmer::type_integer()),
    ellmer_params = list(temperature = 0.5, m2 = list(temperature = 0.9))
  )
  ext <- llmsim::extend_simulation(base, models = "m3", verbose = FALSE,
                                   host_url = "http://other:11434")
  run2 <- ext$metadata$call_args[[2]]
  expect_equal(run2$ellmer_params, list(temperature = 0.5))
  expect_equal(run2$host_url, "http://other:11434")
  expect_equal(as.character(unique(ext$data$model[ext$data$simulation_id == "simulation_2"])), "m3")
})

test_that("a new column type stops extend_simulation() before any call", {
  original <- mock_sim_result()
  calls <- 0
  count <- function(chat_handle, prompt, response_schema) {
    calls <<- calls + 1
    mock_dispatch_always_ok(list(rating = "high"))(chat_handle, prompt, response_schema)
  }
  run_with_mock(count, {
    expect_error(
      llmsim::extend_simulation(original, verbose = FALSE,
                                response_schema = ellmer::type_object(rating = ellmer::type_string())),
      "rating \\(number before, text now\\)")
  })
  expect_equal(calls, 0)
})

test_that("a numeric factor that becomes text stops extend_simulation() before any call", {
  design <- llmsim::create_design("Rate {{item}} from 1 to {{n}}.", items = "A",
                                  models = "m1", system_prompt = "", factors = list(n = c(5, 7)))
  original <- run_with_mock(mock_dispatch_always_ok(list(rating = 4L)),
                            llmsim::llm_simulation(design, iterations = 1, verbose = FALSE,
                                                   response_schema = response_schema))
  calls <- 0
  count <- function(chat_handle, prompt, response_schema) {
    calls <<- calls + 1
    mock_dispatch_always_ok(list(rating = 4L))(chat_handle, prompt, response_schema)
  }
  run_with_mock(count, {
    expect_error(llmsim::extend_simulation(original, verbose = FALSE,
                                           factors = list(n = c("five", "seven"))),
                 "n \\(number before, text now\\)")
    # Same kind of value: fine
    expect_no_error(llmsim::extend_simulation(original, verbose = FALSE,
                                              factors = list(n = c(9, 10))))
  })
  expect_equal(calls, 2)
})

test_that("a new provider does not inherit the old provider's stored address", {
  original <- mock_sim_result()
  seen <- NULL
  record <- function(provider, model, host_url, ...) {
    seen <<- c(seen, if (is.null(host_url)) "none" else host_url)
    function(messages) NULL
  }
  run_with_mock(mock_dispatch_always_ok(list(rating = 3L)), mock_chat_fn = record, {
    extended <- llmsim::extend_simulation(original, provider = "openai",
                                          models = "gpt-4.1-nano", verbose = FALSE)
  })
  expect_true(all(seen == "none"))
  expect_null(extended$metadata$call_args[[2]]$host_url)
  # An address given with the new provider is used
  seen <- NULL
  run_with_mock(mock_dispatch_always_ok(list(rating = 3L)), mock_chat_fn = record, {
    llmsim::extend_simulation(original, provider = "openai_compatible", models = "x",
                              host_url = "http://other:8000/v1", verbose = FALSE)
  })
  expect_true(all(seen == "http://other:8000/v1"))
})
