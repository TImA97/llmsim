# Tests for NULL host_url resolution per provider.
# Regression: provider = "lmstudio" must default to LM Studio's port 1234,
# not Ollama's port 11434.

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
                              ellmer_params = NULL, ...) {
  function(messages) NULL
}

mock_dispatch_ok <- function() {
  function(chat_handle, prompt, response_schema) {
    list(
      parsed = list(rating = 4L),
      metadata = list(
        duration_ms = 50,
        tokens_in = 10L,
        tokens_out = 5L,
        cost_usd = 0.0001,
        failure_reason = NA
      )
    )
  }
}

minimal_design <- function() {
  llmsim::create_design(
    prompt = "Rate {{item}}",
    items = "A",
    models = "m1",
    system_prompt = "You are a rater."
  )
}

test_that("lmstudio with NULL host_url resolves to LM Studio's default port 1234", {
  design <- minimal_design()
  result <- run_with_mock(mock_dispatch_ok(), {
    llmsim::llm_simulation(
      verbose = FALSE, design = design, iterations = 1,
      provider = "lmstudio", host_url = NULL,
      response_schema = response_schema
    )
  })
  expect_equal(result$metadata$call_args$host_url, "http://localhost:1234")
})

test_that("ollama with NULL host_url resolves to Ollama's default port 11434", {
  design <- minimal_design()
  result <- run_with_mock(mock_dispatch_ok(), {
    llmsim::llm_simulation(
      verbose = FALSE, design = design, iterations = 1,
      provider = "ollama", host_url = NULL,
      response_schema = response_schema
    )
  })
  expect_equal(result$metadata$call_args$host_url, "http://localhost:11434")
})

test_that("explicit host_url is kept unchanged for lmstudio", {
  design <- minimal_design()
  result <- run_with_mock(mock_dispatch_ok(), {
    llmsim::llm_simulation(
      verbose = FALSE, design = design, iterations = 1,
      provider = "lmstudio", host_url = "http://127.0.0.1:9999",
      response_schema = response_schema
    )
  })
  expect_equal(result$metadata$call_args$host_url, "http://127.0.0.1:9999")
})

test_that("openai_compatible with NULL host_url errors", {
  design <- minimal_design()
  expect_error(
    llmsim::llm_simulation(
      verbose = FALSE, design = design, iterations = 1,
      provider = "openai_compatible", host_url = NULL,
      response_schema = response_schema
    ),
    "host_url is required"
  )
})

test_that("commercial providers keep host_url NULL", {
  design <- minimal_design()
  result <- run_with_mock(mock_dispatch_ok(), {
    llmsim::llm_simulation(
      verbose = FALSE, design = design, iterations = 1,
      provider = "openai", host_url = NULL,
      response_schema = response_schema
    )
  })
  expect_null(result$metadata$call_args$host_url)
})
