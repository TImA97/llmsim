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

test_that("a missing prompt file is an error, not the prompt text", {
  expect_error(llmsim:::._resolve_prompt("/no/such/path.txt"), "does not exist")
  expect_error(llmsim:::._resolve_prompt("prompts/ratng.md"), "does not exist")
  # Ordinary text that merely ends in .txt is still a prompt
  expect_equal(llmsim:::._resolve_prompt("Rate {{item}} as in notes.txt"),
               "Rate {{item}} as in notes.txt")
})

test_that("whole numbers are written out in prompts", {
  filled <- llmsim:::._fill_placeholders("{{item}} for {{amount}} ({{share}})",
                                         data.frame(amount = 100000, share = 0.25), "a")
  expect_equal(as.character(filled), "a for 100000 (0.25)")
})

test_that("handles placeholder names with surrounding whitespace", {
  tmpl <- "Rate {{  item  }} on {{ scale }}."
  result <- llmsim:::._resolve_prompt(tmpl)
  expect_equal(result, "Rate {{  item  }} on {{ scale }}.")
})

# --- ._generate_all_prompts ---

test_that("generate all prompts returns one prompt per condition row", {
  conditions <- data.frame(
    item_id = 1:3,
    model = c("a", "a", "a"),
    system_prompt = c("p1", "p1", "p1"),
    stringsAsFactors = FALSE
  )
  items <- c("Item A", "Item B", "Item C")
  prompts <- llmsim:::._generate_all_prompts("Rate {{item}}.", conditions, items)
  expect_equal(length(prompts), 3)
  expect_true(is.character(prompts))
})

test_that("generate all prompts resolves item text from item_id", {
  conditions <- data.frame(
    item_id = 1:2,
    model = c("a", "a"),
    stringsAsFactors = FALSE
  )
  items <- c("Happy day", "Dark cloud")
  prompts <- llmsim:::._generate_all_prompts("{{item}}", conditions, items)
  expect_equal(prompts[1], "Happy day")
  expect_equal(prompts[2], "Dark cloud")
})

test_that("generate all prompts resolves factor placeholders", {
  conditions <- data.frame(
    item_id = 1,
    scale = c("1-5"),
    stringsAsFactors = FALSE
  )
  items <- c("Test item")
  prompts <- llmsim:::._generate_all_prompts("Rate {{item}} on {{scale}}.", conditions, items)
  expect_equal(prompts, "Rate Test item on 1-5.")
})

test_that("generate all prompts works without items when item text is direct", {
  conditions <- data.frame(
    item = c("Direct item 1", "Direct item 2"),
    extra = c("x", "y"),
    stringsAsFactors = FALSE
  )
  prompts <- llmsim:::._generate_all_prompts("{{item}}", conditions)
  expect_equal(length(prompts), 2)
  expect_equal(prompts[1], "Direct item 1")
  expect_equal(prompts[2], "Direct item 2")
})

test_that("generate all prompts with multiple factors produces correct combination", {
  conditions <- data.frame(
    item_id = 1:2,
    scale = c("1-5", "1-10"),
    style = c("formal", "casual"),
    stringsAsFactors = FALSE
  )
  items <- c("Item X", "Item Y")
  prompts <- llmsim:::._generate_all_prompts(
    "{{style}}: Rate {{item}} on {{scale}}.",
    conditions,
    items
  )
  expect_equal(prompts[1], "formal: Rate Item X on 1-5.")
  expect_equal(prompts[2], "casual: Rate Item Y on 1-10.")
})
