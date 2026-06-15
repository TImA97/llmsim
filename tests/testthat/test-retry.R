# ---- classify errors ----

test_that("retryable errors are detected", {
  expect_true(._is_retryable_error("Rate limit exceeded"))
  expect_true(._is_retryable_error("Request timed out"))
  expect_true(._is_retryable_error("500 Internal Server Error"))
  expect_true(._is_retryable_error("Connection refused"))
  expect_true(._is_retryable_error("temporary failure"))
  expect_true(._is_retryable_error("llm_api_error: content_too_long"))
  expect_true(._is_retryable_error("parse error: premature EOF"))
})

test_that("non-retryable errors are not flagged", {
  expect_false(._is_retryable_error("invalid model: unknown/xyz"))
  expect_false(._is_retryable_error("authentication failed"))
  expect_false(._is_retryable_error("api key missing"))
  expect_false(._is_retryable_error("object not found"))
})

# ---- backoff delay ----

test_that("backoff doubles each attempt", {
  expect_equal(._compute_backoff_delay(1, 1, 60), 1)
  expect_equal(._compute_backoff_delay(2, 1, 60), 2)
  expect_equal(._compute_backoff_delay(3, 1, 60), 4)
  expect_equal(._compute_backoff_delay(4, 1, 60), 8)
})

test_that("backoff caps at max_delay", {
  expect_equal(._compute_backoff_delay(10, 1, 30), 30)
  expect_equal(._compute_backoff_delay(20, 1, 30), 30)
})

test_that("backoff uses custom base", {
  expect_equal(._compute_backoff_delay(1, 2, 60), 2)
  expect_equal(._compute_backoff_delay(3, 2, 60), 8)
})

# ---- retry dispatch ----

test_that("successful first call does not retry", {
  local_mocked_bindings(
    ._create_chat_handle = function(...) mock_chat_handle_success()
  )
  res <- ._dispatch_with_retry(
    mock_chat_handle_success(),
    "test prompt",
    ellmer::type_object(rating = ellmer::type_integer("Rating")),
    max_retries = 3, backoff_base = 0.01, backoff_max = 0.05
  )
  expect_true(!is.null(res$parsed))
})

test_that("retryable errors are retried and succeed", {
  res <- ._dispatch_with_retry(
    mock_chat_handle_retry_succeeds(),
    "test prompt",
    ellmer::type_object(rating = ellmer::type_integer("Rating")),
    max_retries = 3, backoff_base = 0.01, backoff_max = 0.05
  )
  expect_true(!is.null(res$parsed))
  expect_true(is.na(res$metadata$failure_reason))
})

test_that("non-retryable errors fail immediately", {
  res <- ._dispatch_with_retry(
    mock_chat_handle_non_retryable(),
    "test prompt",
    ellmer::type_object(rating = ellmer::type_integer("Rating")),
    max_retries = 3, backoff_base = 0.01, backoff_max = 0.05
  )
  expect_true(is.null(res$parsed))
  expect_false(is.na(res$metadata$failure_reason))
})

test_that("max_retries is respected", {
  res <- ._dispatch_with_retry(
    mock_chat_handle_always_timeout(),
    "test prompt",
    ellmer::type_object(rating = ellmer::type_integer("Rating")),
    max_retries = 2, backoff_base = 0.01, backoff_max = 0.05
  )
  expect_true(is.null(res$parsed))
})
