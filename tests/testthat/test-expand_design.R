design <- create_design(
  prompt = "Rate {{item}} on a scale. {{example}}",
  items = c("happy day", "dark cloud", "bright smile"),
  models = c("model_a", "model_b"),
  system_prompt = "You are a rater.",
  factors = list(example = c("", "Examples: vacation is 5."))
)

test_that("expand_design returns correct number of rows", {
  expanded <- expand_design(design)
  expect_equal(nrow(expanded), nrow(design$design))
})

test_that("expand_design includes item_text column with correct values", {
  expanded <- expand_design(design)
  expect_true("item_text" %in% names(expanded))
  expect_equal(
    sort(expanded$item_text),
    sort(design$metadata$items[expanded$item_id])
  )
})

test_that("expand_design with include_prompts = TRUE adds filled_prompt", {
  expanded <- expand_design(design, include_prompts = TRUE)
  expect_true("filled_prompt" %in% names(expanded))
  expect_equal(length(expanded$filled_prompt), nrow(expanded))
})

test_that("expand_design with include_prompts = FALSE omits filled_prompt", {
  expanded <- expand_design(design, include_prompts = FALSE)
  expect_false("filled_prompt" %in% names(expanded))
})

test_that("expand_design throws on non-sim_design input", {
  expect_error(expand_design("not a design"), "sim_design")
  expect_error(expand_design(123), "sim_design")
})

test_that("write_design_csv creates a file", {
  tmp <- tempfile(fileext = ".csv")
  write_design_csv(design, path = tmp)
  expect_true(file.exists(tmp))
  unlink(tmp)
})

test_that("write_design_csv file reloads and matches expand_design output", {
  tmp <- tempfile(fileext = ".csv")
  write_design_csv(design, path = tmp)
  loaded <- read.csv(tmp)
  expected <- expand_design(design)
  expect_equal(nrow(loaded), nrow(expected))
  expect_equal(ncol(loaded), ncol(expected))
  expect_equal(sort(loaded$item_text), sort(expected$item_text))
  unlink(tmp)
})

test_that("write_design_csv throws on invalid path", {
  expect_error(write_design_csv(design, path = 123))
  expect_error(write_design_csv(design, path = c("a", "b")))
})
