# ---- classify errors ----

test_that("retryable errors are detected", {
  expect_true(._is_retryable_error("Rate limit exceeded"))
  expect_true(._is_retryable_error("Request timed out"))
  expect_true(._is_retryable_error("500 Internal Server Error"))
  expect_true(._is_retryable_error("Connection refused"))
  expect_true(._is_retryable_error("temporary failure"))
  expect_true(._is_retryable_error("llm_api_error: content_too_long"))
  # Truncated JSON would be truncated again on a retry
  expect_false(._is_retryable_error("parse error: premature EOF"))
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
    mock_chat_handle_retry_succeeds(failures = 2),
    "test prompt",
    ellmer::type_object(rating = ellmer::type_integer("Rating")),
    max_retries = 3, backoff_base = 0.01, backoff_max = 0.05
  )
  expect_true(!is.null(res$parsed))
  expect_true(is.na(res$metadata$failure_reason))
  expect_equal(res$metadata$number_of_retries, 2)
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
  expect_equal(res$metadata$number_of_retries, 0)
})

test_that("max_retries is respected", {
  handle <- mock_chat_handle_always_timeout()
  res <- ._dispatch_with_retry(
    handle,
    "test prompt",
    ellmer::type_object(rating = ellmer::type_integer("Rating")),
    max_retries = 2, backoff_base = 0.01, backoff_max = 0.05
  )
  expect_true(is.null(res$parsed))
  expect_equal(handle$get_call_count(), 3)
  expect_equal(res$metadata$number_of_retries, 2)
  expect_null(res$metadata$retryable)

  handle0 <- mock_chat_handle_always_timeout()
  res0 <- ._dispatch_with_retry(handle0, "p",
                                ellmer::type_object(rating = ellmer::type_integer()),
                                max_retries = 0)
  expect_equal(handle0$get_call_count(), 1)
  expect_equal(res0$metadata$number_of_retries, 0)
})

http_error <- function(status, body = NULL) {
  resp <- if (!is.null(body)) list(body = charToRaw(body))
  structure(
    class = c(paste0("httr2_http_", status), "httr2_http", "httr2_error",
              "rlang_error", "error", "condition"),
    list(message = paste("HTTP", status), call = NULL, status = status, resp = resp)
  )
}

test_that("HTTP errors are classified by status code", {
  for (status in c(408, 429, 500, 502, 503, 504, 529)) {
    expect_true(llmsim:::._is_retryable_condition(http_error(status)), info = status)
  }
  for (status in c(400, 401, 403, 404, 413, 422)) {
    expect_false(llmsim:::._is_retryable_condition(http_error(status)), info = status)
  }
  failure <- structure(class = c("httr2_failure", "httr2_error", "error", "condition"),
                       list(message = "Failed to perform HTTP request.", call = NULL))
  expect_true(llmsim:::._is_retryable_condition(failure))
  # Plain errors fall back to message patterns
  expect_true(llmsim:::._is_retryable_condition(simpleError("HTTP 503 Service Unavailable")))
  expect_true(llmsim:::._is_retryable_condition(simpleError("529 Overloaded")))
  expect_false(llmsim:::._is_retryable_condition(simpleError("content_too_long")))
})

test_that("an account without credit is recognized and not retried", {
  quota <- '{"error": {"message": "You exceeded your current quota.", "type": "insufficient_quota", "code": "insufficient_quota"}}'
  rate_limit <- '{"error": {"message": "Rate limit reached.", "type": "requests", "code": "rate_limit_exceeded"}}'

  # OpenAI reports an empty account as 429 with code insufficient_quota
  expect_true(llmsim:::._is_out_of_credit(http_error(429, quota)))
  expect_false(llmsim:::._is_retryable_condition(http_error(429, quota)))
  # 402 Payment Required
  expect_true(llmsim:::._is_out_of_credit(http_error(402)))
  expect_false(llmsim:::._is_retryable_condition(http_error(402)))

  # Every other 429 is a rate limit and is retried
  for (e in list(http_error(429, rate_limit), http_error(429, "not json"), http_error(429))) {
    expect_false(llmsim:::._is_out_of_credit(e))
    expect_true(llmsim:::._is_retryable_condition(e))
  }
  # Other statuses and non-HTTP errors
  expect_false(llmsim:::._is_out_of_credit(http_error(400, quota)))
  expect_false(llmsim:::._is_out_of_credit(simpleError("insufficient_quota")))
})

test_that("error code and type are read from an OpenAI-style error body", {
  expect_equal(
    llmsim:::._http_error_codes(http_error(429, '{"error": {"code": "a", "type": "b"}}')),
    c("a", "b"))
  # Missing parts, null values, other shapes and no body give no codes
  expect_equal(llmsim:::._http_error_codes(http_error(429, '{"error": {"type": "b"}}')), "b")
  expect_equal(llmsim:::._http_error_codes(http_error(429, '{"error": {"code": null, "type": "b"}}')), "b")
  expect_equal(llmsim:::._http_error_codes(http_error(429, '{"error": "text"}')), character(0))
  expect_equal(llmsim:::._http_error_codes(http_error(429, "<html>")), character(0))
  expect_equal(llmsim:::._http_error_codes(http_error(429)), character(0))
})

test_that("an account without credit fails at once, without retries", {
  quota <- '{"error": {"code": "insufficient_quota"}}'
  calls <- 0L
  handle <- list(clone = function() handle)
  local_mocked_bindings(
    ._dispatch_llm = function(chat_handle, prompt, response_schema) {
      calls <<- calls + 1L
      e <- http_error(429, quota)
      list(parsed = NULL,
           metadata = list(failure_reason = "HTTP 429",
                           retryable = llmsim:::._is_retryable_condition(e),
                           out_of_credit = llmsim:::._is_out_of_credit(e)))
    },
    .package = "llmsim"
  )
  res <- llmsim:::._dispatch_with_retry(handle, "p", NULL, max_retries = 3,
                                        backoff_base = 0, backoff_max = 0)
  expect_equal(calls, 1L)
  expect_equal(res$metadata$number_of_retries, 0)
  expect_true(res$metadata$out_of_credit)
})

test_that("each retry uses a fresh copy of the chat", {
  Base <- R6::R6Class("Base", public = list(
    turns = 0,
    attempt = 0,
    chat_structured = function(prompt, type, echo = "none") {
      self$turns <- self$turns + 1
      shared$calls <- shared$calls + 1
      shared$turns_seen <- c(shared$turns_seen, self$turns)
      if (shared$calls < 3) stop(http_error(503))
      list(rating = 1L)
    },
    get_tokens = function() data.frame(input = 1L, output = 1L, cost = 0)
  ))
  shared <- new.env()
  shared$calls <- 0
  shared$turns_seen <- integer()
  res <- ._dispatch_with_retry(Base$new(), "p",
                               ellmer::type_object(rating = ellmer::type_integer()),
                               max_retries = 3, backoff_base = 0, backoff_max = 0)
  expect_equal(res$metadata$number_of_retries, 2)
  # Every attempt started from an empty conversation
  expect_equal(shared$turns_seen, c(1, 1, 1))
})
