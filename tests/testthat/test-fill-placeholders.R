test_that("replaces the item placeholder", {
  tmpl <- "Rate: {{item}}"
  result <- llmsim:::._fill_placeholders(tmpl, list(), item = "hello world")
  expect_equal(as.character(result), "Rate: hello world")
})

test_that("replaces factor placeholders from condition_row", {
  tmpl <- "Rate {{item}} with example {{ex}}."
  row <- data.frame(ex = "sample ex", stringsAsFactors = FALSE)
  result <- llmsim:::._fill_placeholders(tmpl, row, item = "my item")
  expect_equal(as.character(result), "Rate my item with example sample ex.")
})

test_that("replaces multiple factor placeholders", {
  tmpl <- "{{item}} | {{a}} | {{b}}"
  row <- data.frame(a = "X", b = "Y", stringsAsFactors = FALSE)
  result <- llmsim:::._fill_placeholders(tmpl, row, item = "I")
  expect_equal(as.character(result), "I | X | Y")
})

test_that("converts numeric factor levels to character", {
  tmpl <- "{{item}} level {{score}}"
  row <- data.frame(score = 5, stringsAsFactors = FALSE)
  result <- llmsim:::._fill_placeholders(tmpl, row, item = "test")
  expect_equal(as.character(result), "test level 5")
})

test_that("works with a list condition_row", {
  tmpl <- "{{item}} {{f}}"
  row <- list(f = "val")
  result <- llmsim:::._fill_placeholders(tmpl, row, item = "item text")
  expect_equal(as.character(result), "item text val")
})
