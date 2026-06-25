test_that("returns NA columns for NULL parsed response when response_schema is provided", {
  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating"),
    confidence = ellmer::type_integer("Confidence")
  )
  result <- llmsim:::._extract_schema_fields(NULL, response_schema)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 1)
  expect_equal(names(result), c("rating", "confidence"))
  expect_true(is.na(result$rating))
  expect_true(is.na(result$confidence))
})

test_that("returns empty data.frame for NULL parsed response without response_schema", {
  result <- llmsim:::._extract_schema_fields(NULL)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 0)
})

test_that("handles a list response", {
  parsed <- list(rating = 5L, confidence = "high")
  result <- llmsim:::._extract_schema_fields(parsed)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 1)
  expect_equal(result$rating, 5L)
  expect_equal(result$confidence, "high")
})

test_that("handles a single-row data.frame response", {
  parsed <- data.frame(rating = 3L, note = "a", stringsAsFactors = FALSE)
  result <- llmsim:::._extract_schema_fields(parsed)
  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 1)
  expect_equal(result$rating, 3L)
  expect_equal(result$note, "a")
})

test_that("warns when data.frame has multiple rows", {
  parsed <- data.frame(rating = 1:3, stringsAsFactors = FALSE)
  expect_warning(llmsim:::._extract_schema_fields(parsed), "more than one row")
})

test_that("handles a scalar response", {
  result <- llmsim:::._extract_schema_fields(42L)
  expect_true(is.data.frame(result))
  expect_equal(names(result), "response")
  expect_equal(result$response, "42")
})

test_that("handles a list response with multiple fields", {
  parsed <- list(rating = 5L, explanation = "good item", confidence = 3L)
  result <- llmsim:::._extract_schema_fields(parsed)
  expect_true(is.data.frame(result))
  expect_equal(names(result), c("rating", "explanation", "confidence"))
  expect_equal(result$rating, 5L)
  expect_equal(result$explanation, "good item")
})

test_that("preserves character columns in list response", {
  parsed <- list(rating = 5L, note = "very good")
  result <- llmsim:::._extract_schema_fields(parsed)
  expect_equal(result$note, "very good")
})
