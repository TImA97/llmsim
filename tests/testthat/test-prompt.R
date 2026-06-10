test_that("resolves an inline string directly", {
  result <- llmsim:::._resolve_prompt("Rate this: {{item}}")
  expect_equal(result, "Rate this: {{item}}")
})

test_that("collapses a character vector into a single string", {
  result <- llmsim:::._resolve_prompt(c("Line one", "Line two"))
  expect_equal(result, "Line one Line two")
})

test_that("trims whitespace from inline strings", {
  result <- llmsim:::._resolve_prompt("  Rate this: {{item}}  ")
  expect_equal(result, "Rate this: {{item}}")
})

test_that("reads a .txt file if path exists", {
  tmp <- tempfile(fileext = ".txt")
  writeLines(c("Rate: {{item}}", "Scale: 0-100"), tmp)
  on.exit(unlink(tmp))

  result <- llmsim:::._resolve_prompt(tmp)
  expect_equal(result, "Rate: {{item}}\nScale: 0-100")
})

test_that("reads a .md file if path exists", {
  tmp <- tempfile(fileext = ".md")
  writeLines("# Instruction\n\nRate {{item}} on {{scale}}.", tmp)
  on.exit(unlink(tmp))

  result <- llmsim:::._resolve_prompt(tmp)
  expect_equal(result, "# Instruction\n\nRate {{item}} on {{scale}}.")
})

test_that("falls back to treating non-.md/.txt paths as text with a warning", {
  tmp <- tempfile(fileext = ".csv")
  writeLines("hello", tmp)
  on.exit(unlink(tmp))

  expect_warning(llmsim:::._resolve_prompt(tmp), "only supports .md and .txt")
})

test_that("treats a non-existent file path as inline text", {
  result <- llmsim:::._resolve_prompt("/no/such/path.txt")
  expect_equal(result, "/no/such/path.txt")
})

test_that("handles placeholder names with surrounding whitespace", {
  tmpl <- "Rate {{  item  }} on {{ scale }}."
  result <- llmsim:::._resolve_prompt(tmpl)
  expect_equal(result, "Rate {{  item  }} on {{ scale }}.")
})
