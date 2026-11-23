test_that("._check_response_schema accepts NULL and a valid type_object", {
  expect_null(llmsim:::._check_response_schema(NULL, list()))

  schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))
  expect_null(llmsim:::._check_response_schema(schema, list(example = "a")))
})

test_that("._check_response_schema rejects non-type_object schemas", {
  expect_error(llmsim:::._check_response_schema("rating", list()),
               "response_schema must be NULL or an ellmer type_object")
  expect_error(llmsim:::._check_response_schema(
    ellmer::type_object(rating = ellmer::type_integer()), list()
  ), NA)
})

test_that("._check_response_schema rejects a schema without fields", {
  expect_error(llmsim:::._check_response_schema(ellmer::type_object(), list()),
               "response_schema has no fields")
})

test_that("._check_response_schema rejects clashes with result columns", {
  schema <- ellmer::type_object(item_id = ellmer::type_integer())
  expect_error(llmsim:::._check_response_schema(schema, list()),
               "clash with built-in result columns or factor names")
})

test_that("._check_response_schema rejects clashes with factor names", {
  schema <- ellmer::type_object(example = ellmer::type_integer())
  expect_error(llmsim:::._check_response_schema(schema, list(example = "a")),
               "clash with built-in result columns or factor names")
  # a factor of another name is fine
  expect_null(llmsim:::._check_response_schema(schema, list(style = "x")))
})

test_that("._default_response_schema warns and gives one integer rating field", {
  expect_warning(schema <- llmsim:::._default_response_schema(),
                 "defaulting to a single integer rating")
  expect_s3_class(schema, "ellmer::TypeObject")
  expect_identical(names(schema@properties), "rating")
  expect_identical(llmsim:::._schema_r_type(schema@properties$rating), "integer")
})
