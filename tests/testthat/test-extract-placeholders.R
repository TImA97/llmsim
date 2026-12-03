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

test_that("whitespace around placeholder names is trimmed", {
  expect_equal(llmsim:::._extract_placeholders("{{ item }}"), "item")
  expect_equal(llmsim:::._extract_placeholders("Rate {{ scale }} now."), "scale")
  expect_equal(llmsim:::._extract_placeholders("{{item}} and {{ item }}"), "item")
  expect_equal(sort(llmsim:::._extract_placeholders("{{ a }} {{b}}")), c("a", "b"))
})

test_that("trimmed placeholders pass placeholder validation", {
  expect_null(llmsim:::._check_placeholders("Rate {{ style }}.", list(style = c("a", "b"))))
  expect_error(
    llmsim:::._check_placeholders("Rate {{ style }}.", list(other = "x")),
    "style"
  )
})

test_that("reserved-but-not-fillable placeholders get a targeted error", {
  expect_error(
    llmsim:::._check_placeholders("Temp: {{temperature}}.", list(style = c("a"))),
    "reserved"
  )
})

test_that("unknown non-reserved placeholders keep the generic error", {
  expect_error(
    llmsim:::._check_placeholders("Rate {{ scale }}.", list(style = c("a"))),
    "not defined in factors"
  )
})

test_that("empty (whitespace-only) braces are rejected", {
  expect_error(
    llmsim:::._check_placeholders("Rate {{ }}.", list(style = c("a"))),
    "empty placeholder"
  )
})

test_that("escaped double braces are no placeholders", {
  expect_equal(llmsim:::._extract_placeholders("{{{{x}}}} and {{ item }}"), "item")
  expect_equal(llmsim:::._extract_placeholders("Only {{{{literal}}}} braces"), character(0))
  # Single braces (e.g. a JSON example) are no placeholders either
  expect_equal(llmsim:::._extract_placeholders('Answer as {"rating": n} for {{item}}'), "item")
})

test_that("a prompt with literal double braces is accepted and filled", {
  d <- llmsim::create_design('Answer as {{{{"rating": n}}}} for {{item}} ({{scale}}).',
                             items = c("A", "B"), models = "m", system_prompt = "",
                             factors = list(scale = "1-9"))
  expect_equal(llmsim::show_prompts(d)[1], 'Answer as {{"rating": n}} for A (1-9).')
})
