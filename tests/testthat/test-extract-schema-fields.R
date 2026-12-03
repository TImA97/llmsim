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

test_that("a required field missing from a successful answer is reported", {
  schema <- ellmer::type_object(rating = ellmer::type_integer(),
                                note = ellmer::type_string(required = FALSE))
  out <- llmsim:::._extract_schema_fields(list(note = "x"), schema)
  expect_true(is.na(out$rating))
  expect_equal(attr(out, "problems"), "Field 'rating': missing from the answer")
  # JSON null counts as missing
  out <- llmsim:::._extract_schema_fields(list(rating = NA, note = "x"), schema)
  expect_equal(attr(out, "problems"), "Field 'rating': missing from the answer")
  # An optional field may be left out; a failed call (NULL) adds no problem
  expect_null(attr(llmsim:::._extract_schema_fields(list(rating = 3L), schema), "problems"))
  expect_null(attr(llmsim:::._extract_schema_fields(NULL, schema), "problems"))
})

test_that("arrays keep their brackets, also with one element", {
  schema <- ellmer::type_object(
    tags = ellmer::type_array(ellmer::type_string()),
    nest = ellmer::type_object(a = ellmer::type_integer(),
                               b = ellmer::type_array(ellmer::type_string()))
  )
  out <- llmsim:::._extract_schema_fields(list(tags = "x", nest = list(a = 1L, b = "q")), schema)
  expect_equal(out$tags, '["x"]')
  expect_equal(out$nest, '{"a":1,"b":["q"]}')
  out <- llmsim:::._extract_schema_fields(list(tags = c("x", "y"), nest = list(a = 1L, b = character(0))), schema)
  expect_equal(out$tags, '["x","y"]')
  expect_equal(out$nest, '{"a":1,"b":[]}')
  # An empty array is an answer, not a missing field
  expect_null(attr(llmsim:::._extract_schema_fields(list(tags = character(0), nest = list(a = 1L, b = "q")), schema),
                   "problems"))
})

test_that("fields of types without an R mapping are stored as JSON text", {
  schema <- ellmer::type_object(score = ellmer::type_from_schema('{"type": "integer"}'))
  ok <- llmsim:::._extract_schema_fields(list(score = 5L), schema)
  failed <- llmsim:::._extract_schema_fields(NULL, schema)
  expect_equal(ok$score, "5")
  expect_identical(failed$score, NA_character_)
  # Rows of successful and failed calls can be bound
  expect_equal(nrow(dplyr::bind_rows(ok, failed)), 2)
})
