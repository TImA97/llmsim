# --- ellmer_params tests ---

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
)

# Reuse helper from extend_simulation tests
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

default_mock_chat <- function(provider, model, host_url, system_prompt,
                              seed, ellmer_params = NULL, ...) {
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
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema
    )
  })
}

# ---- Default NULL ----

test_that("ellmer_params defaults to NULL and does not error", {
  result <- mock_sim_result()
  expect_s3_class(result, "sim_result")
  # call_args should have ellmer_params = NULL
  expect_null(result$metadata$call_args$ellmer_params)
})

# ---- Unnamed list applied to all models ----

test_that("unnamed ellmer_params is accepted and stored in call_args", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = list(top_p = 0.9, max_tokens = 100)
    )
  })
  expect_s3_class(result, "sim_result")
  expect_equal(result$metadata$call_args$ellmer_params$top_p, 0.9)
  expect_equal(result$metadata$call_args$ellmer_params$max_tokens, 100)
})

# ---- Named list per model ----

test_that("named ellmer_params dispatches per model", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = c("m1", "m2"),
    system_prompt = "You are a rater."
  )
  received <- list()
  capture_chat <- function(provider, model, host_url, system_prompt, seed,
                           ellmer_params = NULL, ...) {
    received[[model]] <<- ellmer_params
    function(messages) NULL
  }
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = list(
        m1 = list(top_p = 0.9),
        m2 = list(top_p = 0.5)
      )
    )
  }, mock_chat_fn = capture_chat)
  expect_s3_class(result, "sim_result")
  ca <- result$metadata$call_args$ellmer_params
  expect_equal(ca[["m1"]]$top_p, 0.9)
  expect_equal(ca[["m2"]]$top_p, 0.5)
  # Each model's chat received its own parameters
  expect_equal(received$m1, list(top_p = 0.9))
  expect_equal(received$m2, list(top_p = 0.5))
})

# ---- Named list with unknown model name ----

test_that("ellmer_params errors on unknown model name", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  expect_error(
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = list(unknown_model = list(top_p = 0.9))
    ),
    "unknown model name"
  )
})

# ---- Named list with subset of models is OK ----

test_that("ellmer_params named list can cover only some models", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = c("m1", "m2"),
    system_prompt = "You are a rater."
  )
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = list(m1 = list(top_p = 0.9))
    )
  })
  expect_s3_class(result, "sim_result")
  ca <- result$metadata$call_args$ellmer_params
  expect_true("m1" %in% names(ca))
  expect_false("m2" %in% names(ca))
})

# ---- temperature in ellmer_params ----

test_that("ellmer_params can set temperature globally", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = list(temperature = 1.0, top_p = 0.9)
    )
  })
  expect_s3_class(result, "sim_result")
  expect_true(all(result$data$temperature == 1.0))
})

test_that("ellmer_params can set temperature per model", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = c("m1", "m2"),
    system_prompt = "You are a rater."
  )
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = list(
        m1 = list(temperature = 0.5),
        m2 = list(temperature = 1.5)
      )
    )
  })
  expect_s3_class(result, "sim_result")
  expect_true(all(result$data[result$data$model == "m1", ]$temperature == 0.5))
  expect_true(all(result$data[result$data$model == "m2", ]$temperature == 1.5))
})

test_that("ellmer_params temperature outside [0, 2] warns and is passed through", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  # Out-of-range temperature warns (no longer errors); the value is still
  # recorded and passed to the backend, which decides on clamping/rejection.
  expect_warning(
    result <- run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "ollama",
        host_url = "http://localhost:11434",
        response_schema = response_schema,
        ellmer_params = list(temperature = 3)
      )
    }),
    "in \\Q[0, 2]\\E"
  )
  expect_s3_class(result, "sim_result")
  expect_true(all(result$data$temperature == 3))
})

test_that("ellmer_params errors when not a list", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater."
  )
  expect_error(
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      ellmer_params = "not a list"
    ),
    "must be NULL"
  )
})

# ---- extend_simulation preserves ellmer_params ----

test_that("extend_simulation preserves ellmer_params from original run", {
  original <- mock_sim_result()

  # Set ellmer_params on the original run's call_args
  original$metadata$call_args$ellmer_params <- list(top_p = 0.9)

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      iterations = 1,
      verbose = FALSE
    )
  })

  # The extended run's call_args should preserve ellmer_params
  ext_call_args <- extended$metadata$call_args[[2]]
  expect_equal(ext_call_args$ellmer_params$top_p, 0.9)
})

# ---- extend_simulation can override ellmer_params ----

test_that("extend_simulation can override ellmer_params", {
  original <- mock_sim_result()
  original$metadata$call_args$ellmer_params <- list(top_p = 0.9)

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    extended <- llmsim::extend_simulation(
      original,
      iterations = 1,
      ellmer_params = list(top_p = 0.5, max_tokens = 50),
      verbose = FALSE
    )
  })

  ext_call_args <- extended$metadata$call_args[[2]]
  expect_equal(ext_call_args$ellmer_params$top_p, 0.5)
  expect_equal(ext_call_args$ellmer_params$max_tokens, 50)
})
