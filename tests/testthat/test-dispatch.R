# Uses mock_chat_handle() from helper-mocks.R

test_that("returns parsed result on success", {
  handle <- mock_chat_handle(success = TRUE)
  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_true(result$metadata$duration_ms > 0)
  expect_equal(result$metadata$tokens_in, 10L)
  expect_equal(result$metadata$tokens_out, 5L)
  expect_type(result$metadata$tokens_in, "integer")
  expect_type(result$metadata$tokens_out, "integer")
  expect_true(is.na(result$metadata$failure_reason))
})

test_that("returns NULL parsed and NA metadata on error", {
  handle <- mock_chat_handle(success = FALSE)
  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_null(result$parsed)
  expect_true(is.na(result$metadata$duration_ms))
  expect_true(is.na(result$metadata$tokens_in))
  expect_true(is.na(result$metadata$tokens_out))
  expect_true(is.na(result$metadata$cost_usd))
  expect_true(grepl("mock LLM error", result$metadata$failure_reason))
})

test_that("returns a list with the expected structure", {
  handle <- mock_chat_handle(success = TRUE)
  result <- llmsim:::._dispatch_llm(handle, "prompt", NULL)

  expect_type(result, "list")
  expect_named(result, c("parsed", "metadata"))
  expect_type(result$metadata, "list")
  expect_named(result$metadata, c("duration_ms", "tokens_in", "tokens_out", "cost_usd", "failure_reason"))
})

test_that("a 0-row get_tokens() records success with NA usage (B7)", {
  # A provider response without a tracked assistant turn yields an empty
  # usage table. Previously the success path crashed building the
  # result row and the call was mis-recorded as a failure.
  handle <- mock_chat_handle(success = TRUE)
  handle$get_tokens <- function() {
    data.frame(input = integer(0), output = integer(0), cost = numeric(0))
  }

  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_true(!is.null(result$parsed))
  expect_equal(result$parsed$rating, 5L)
  expect_true(is.na(result$metadata$tokens_in))
  expect_true(is.na(result$metadata$tokens_out))
  expect_true(is.na(result$metadata$cost_usd))
  expect_true(is.na(result$metadata$failure_reason))
})

test_that("lmstudio provider maps to openai_compatible and adds /v1 to host_url", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "lmstudio",
    model = "qwen/model_name",
    host_url = "http://127.0.0.1:1234",
    system_prompt = "",
    seed = 42
  )

  expect_equal(handle$base_url, "http://127.0.0.1:1234/v1")
})

test_that("lmstudio provider does not duplicate /v1 if already present", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "lmstudio",
    model = "qwen/model_name",
    host_url = "http://127.0.0.1:1234/v1",
    system_prompt = "",
    seed = 42
  )

  expect_equal(handle$base_url, "http://127.0.0.1:1234/v1")
})

test_that("non-lmstudio providers pass through unchanged", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt, params, base_url, ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  handle <- llmsim:::._create_chat_handle(
    provider = "ollama",
    model = "gemma3:4b",
    host_url = "http://localhost:11434",
    system_prompt = "",
    seed = 42
  )

  expect_equal(handle$name, "ollama/gemma3:4b")
  expect_equal(handle$base_url, "http://localhost:11434")
})

test_that("._create_chat_handle omits base_url when host_url is NULL", {
  testthat::local_mocked_bindings(
    chat = function(name, system_prompt = NULL, params = NULL,
                    base_url = "NOT_PASSED", ...) {
      structure(list(name = name, base_url = base_url), class = "mock_chat")
    },
    .package = "ellmer"
  )

  # Commercial provider with NULL host_url: base_url must not be forwarded
  handle <- llmsim:::._create_chat_handle(
    provider = "openai",
    model = "gpt-4o",
    host_url = NULL,
    system_prompt = "",
    seed = 42
  )
  expect_equal(handle$base_url, "NOT_PASSED")

  # An explicit host_url is still forwarded
  handle2 <- llmsim:::._create_chat_handle(
    provider = "ollama",
    model = "llama3",
    host_url = "http://localhost:11434",
    system_prompt = "",
    seed = 42
  )
  expect_equal(handle2$base_url, "http://localhost:11434")
})

test_that("lmstudio without host_url raises a clear error", {
  expect_error(
    llmsim:::._create_chat_handle(
      provider = "lmstudio",
      model = "qwen/model_name",
      host_url = NULL,
      system_prompt = "",
      seed = 42
    ),
    "host_url is required"
  )
})

test_that("openai_compatible without host_url raises a clear error", {
  expect_error(
    llmsim:::._create_chat_handle(
      provider = "openai_compatible",
      model = "m1",
      host_url = NULL,
      system_prompt = "",
      seed = 42
    ),
    "host_url is required"
  )
})
