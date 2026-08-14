# --- delay tests ---

response_schema <- ellmer::type_object(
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
                              temperature, ellmer_params = NULL, ...) {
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

# ---- Validation ----

test_that("delay defaults to 0", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(mock_dispatch_always_ok(list(rating = 4L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema
    )
  })
  expect_equal(result$metadata$call_args$delay, 0)
})

test_that("delay must be non-negative", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  expect_error(
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      delay = -1
    ),
    "delay"
  )
})

# ---- Storage ----

test_that("delay is stored in call_args", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )
  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    result <- llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      delay = 2.5
    )
  })
  expect_equal(result$metadata$call_args$delay, 2.5)
})

# ---- Sleep actually runs ----

test_that("._apply_delay is called with the delay value per call", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )

  sleep_calls <- list()
  mock_delay <- function(seconds) {
    sleep_calls[[length(sleep_calls) + 1]] <<- seconds
  }

  orig_delay <- llmsim:::._apply_delay
  assignInNamespace("._apply_delay", mock_delay, ns = "llmsim")
  withr::defer(assignInNamespace("._apply_delay", orig_delay, ns = "llmsim"))

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema,
      delay = 1.5
    )
  })

  # Two items, 1 iteration → 2 calls → 2 delay calls
  expect_equal(length(sleep_calls), 2)
  expect_equal(sleep_calls, list(1.5, 1.5))
})

test_that("._apply_delay receives 0 when delay defaults to 0", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "You are a rater.",
    temperature = 0.7
  )

  sleep_calls <- list()
  mock_delay <- function(seconds) {
    sleep_calls[[length(sleep_calls) + 1]] <<- seconds
  }

  orig_delay <- llmsim:::._apply_delay
  assignInNamespace("._apply_delay", mock_delay, ns = "llmsim")
  withr::defer(assignInNamespace("._apply_delay", orig_delay, ns = "llmsim"))

  run_with_mock(mock_dispatch_always_ok(list(rating = 5L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 1,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema
    )
  })

  # delay = 0, so _apply_delay should still be called but with 0
  expect_equal(length(sleep_calls), 1)
  expect_equal(sleep_calls[[1]], 0)
})
