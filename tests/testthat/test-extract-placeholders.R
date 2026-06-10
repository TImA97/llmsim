test_that("extracts simple placeholders", {
  tmpl <- "Rate {{item}} on a scale of {{scale}}."
  result <- llmsim:::._extract_placeholders(tmpl)
  expect_equal(result, c("item", "scale"))
})

test_that("returns unique placeholder names", {
  tmpl <- "{{item}} is the {{item}} to rate."
  result <- llmsim:::._extract_placeholders(tmpl)
  expect_equal(result, "item")
})

test_that("returns character(0) when no placeholders present", {
  tmpl <- "No placeholders here."
  result <- llmsim:::._extract_placeholders(tmpl)
  expect_equal(result, character(0))
})

test_that("handles multi-line templates", {
  tmpl <- "Line one: {{a}}\nLine two: {{b}}\nLine three: {{c}}"
  result <- llmsim:::._extract_placeholders(tmpl)
  expect_equal(sort(result), c("a", "b", "c"))
})
