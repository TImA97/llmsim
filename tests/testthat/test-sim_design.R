# --- sim_design S3 class tests ---

context <- list(
  prompt = "Rate {{item}} on a scale. {{example}}",
  items = c("happy day", "dark cloud", "bright smile"),
  models = c("model_a", "model_b"),
  system_prompt = "You are a rater.",
  factors = list(example = c("", "Examples: vacation is 5."))
)

## create_design

test_that("create_design returns a sim_design object", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  expect_s3_class(design, "sim_design")
})

test_that("create_design design element is a data frame with expected columns", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  expect_true(is.data.frame(design$design))
  expect_true(all(c("condition_id", "item_id", "system_prompt", "example", "model") %in% names(design$design)))
})

test_that("create_design metadata stores original inputs", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  expect_equal(design$metadata$items, context$items)
  expect_equal(design$metadata$models, context$models)
  expect_equal(design$metadata$factors, context$factors)
})

test_that("create_design row count equals models x items x system_prompts x factor levels", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  expected <- length(context$models) *
    length(context$items) *
    length(context$system_prompt) *
    length(context$factors$example)
  expect_equal(nrow(design$design), expected)
})

test_that("create_design throws on reserved key clash in factors", {
  expect_error(
    create_design(
      prompt = context$prompt,
      items = context$items,
      models = context$models,
      system_prompt = context$system_prompt,
      factors = list(item = c("a"))
    )
  )
})

test_that("create_design throws on undefined placeholder", {
  expect_error(
    create_design(
      prompt = "Rate {{item}} on {{undefined}}",
      items = context$items,
      models = context$models,
      system_prompt = context$system_prompt
    )
  )
})

test_that("create_design accepts empty factors list", {
  design <- create_design(
    prompt = "Rate {{item}}.",
    items = context$items,
    models = "model_a",
    system_prompt = "You are a rater.",
    factors = list()
  )
  expect_s3_class(design, "sim_design")
  expect_equal(nrow(design$design), length(context$items))
})

## print.sim_design

test_that("print.sim_design outputs expected text", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  out <- capture.output(print(design))
  expect_true(any(grepl("sim_design object", out)))
  expect_true(any(grepl("Number of conditions", out)))
})

## $.sim_design

test_that("$.sim_design accesses design and metadata elements", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  expect_true(is.data.frame(design$design))
  expect_true(is.list(design$metadata))
})

test_that("$.sim_design accesses design columns directly", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  expect_true(is.character(design$model))
  expect_true(is.numeric(design$item_id))
})

## show_prompts.sim_design

test_that("show_prompts returns character vector of length nrow(design)", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  prompts <- show_prompts(design)
  expect_true(is.character(prompts))
  expect_equal(length(prompts), nrow(design$design))
})

test_that("show_prompts resolves item placeholder", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors
  )
  prompts <- show_prompts(design)
  for (item in context$items) {
    expect_true(any(grepl(item, prompts, fixed = TRUE)))
  }
})

## Multiple system prompts

test_that("create_design crosses multiple system prompts", {
  design <- create_design(
    prompt = "Rate {{item}}.",
    items = context$items,
    models = "model_a",
    system_prompt = c("Be formal.", "Be casual."),
    factors = list()
  )
  expect_equal(nrow(design$design), length(context$items) * 2)
})

test_that("create_design warns about factors the prompt does not use", {
  expect_warning(
    llmsim::create_design(prompt = "Rate {{item}}.", items = "A", models = "m1",
                          system_prompt = "", factors = list(style = c("a", "b"))),
    "style do not appear"
  )
})

test_that("create_design warns about placeholders in system prompts", {
  expect_warning(
    llmsim::create_design(prompt = "Rate {{item}}.", items = "A", models = "m1",
                          system_prompt = "You rate on a {{scale}} scale."),
    "system_prompt contains \\{\\{scale\\}\\}"
  )
})

test_that("create_design warns about duplicated items and models", {
  expect_warning(
    llmsim::create_design(prompt = "Rate {{item}}.", items = c("A", "A"),
                          models = "m1", system_prompt = ""),
    "items contains duplicated values: A"
  )
  expect_warning(
    llmsim::create_design(prompt = "Rate {{item}}.", items = "A",
                          models = c("m1", "m1"), system_prompt = ""),
    "models contains duplicated"
  )
})

test_that("$ on a sim_design returns grid columns, then metadata elements", {
  design <- llmsim::create_design(prompt = "Rate {{item}}.", items = c("A", "B"),
                                  models = c("m1", "m2"), system_prompt = "")
  expect_length(design$model, 4)
  expect_equal(design$models, c("m1", "m2"))
  expect_equal(design$items, c("A", "B"))
  expect_null(design$nonexistent)
})

test_that("create_design warns when the prompt has no {{item}}", {
  expect_warning(
    llmsim::create_design(prompt = "Rate this.", items = c("A", "B"),
                          models = "m1", system_prompt = ""),
    "does not contain \\{\\{item\\}\\}"
  )
})
