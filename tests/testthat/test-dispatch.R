# Uses mock_chat_handle() from helper-mocks.R

test_that("returns parsed result on success", {
  handle <- mock_chat_handle(success = TRUE)
  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_true(llmsim:::._validate_response(result$parsed))
  expect_true(is.list(result$raw))
  expect_true(result$metadata$duration_ms > 0)
  expect_equal(result$metadata$tokens_in, 10L)
  expect_equal(result$metadata$tokens_out, 5L)
  expect_type(result$metadata$tokens_in, "integer")
  expect_type(result$metadata$tokens_out, "integer")
  expect_null(result$metadata$failure_reason)
})

test_that("returns NULL parsed and NA metadata on error", {
  handle <- mock_chat_handle(success = FALSE)
  result <- llmsim:::._dispatch_llm(handle, "Rate this", NULL)

  expect_null(result$parsed)
  expect_true(grepl("mock LLM error", result$raw))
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
  expect_named(result, c("parsed", "raw", "metadata"))
  expect_type(result$metadata, "list")
  expect_named(result$metadata, c("duration_ms", "tokens_in", "tokens_out", "cost_usd", "failure_reason"))
})
