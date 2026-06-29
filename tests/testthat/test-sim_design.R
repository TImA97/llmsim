# --- sim_design S3 class tests ---

context <- list(
  prompt = "Rate {{item}} on a scale. {{example}}",
  items = c("happy day", "dark cloud", "bright smile"),
  models = c("model_a", "model_b"),
  system_prompt = "You are a rater.",
  factors = list(example = c("", "Examples: vacation is 5.")),
  temperature = 1
)

## create_design

test_that("create_design returns a sim_design object", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors,
    temperature = context$temperature
  )
  expect_s3_class(design, "sim_design")
})

test_that("create_design design element is a data frame with expected columns", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors,
    temperature = context$temperature
  )
  expect_true(is.data.frame(design$design))
  expect_true(all(c("condition_id", "item_id", "system_prompt", "temperature", "example", "model") %in% names(design$design)))
})

test_that("create_design metadata stores original inputs", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors,
    temperature = context$temperature
  )
  expect_equal(design$metadata$items, context$items)
  expect_equal(design$metadata$models, context$models)
  expect_equal(design$metadata$temperature, context$temperature)
  expect_equal(design$metadata$factors, context$factors)
})

test_that("create_design row count equals models x items x system_prompts x temps x factor levels", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors,
    temperature = context$temperature
  )
  expected <- length(context$models) *
    length(context$items) *
    length(context$system_prompt) *
    length(context$temperature) *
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
    factors = list(),
    temperature = 0.5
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
    factors = context$factors,
    temperature = context$temperature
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
    factors = context$factors,
    temperature = context$temperature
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
    factors = context$factors,
    temperature = context$temperature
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
    factors = context$factors,
    temperature = context$temperature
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
    factors = context$factors,
    temperature = context$temperature
  )
  prompts <- show_prompts(design)
  for (item in context$items) {
    expect_true(any(grepl(item, prompts, fixed = TRUE)))
  }
})

## plot.sim_design

test_that("plot.sim_design returns a ggplot object", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors,
    temperature = context$temperature
  )
  p <- plot(design)
  expect_s3_class(p, "gg")
})

test_that("plot.sim_design respects orientation argument", {
  design <- create_design(
    prompt = context$prompt,
    items = context$items,
    models = context$models,
    system_prompt = context$system_prompt,
    factors = context$factors,
    temperature = context$temperature
  )
  # Should not error for either orientation
  p_h <- plot(design, orientation = "horizontal")
  p_v <- plot(design, orientation = "vertical")
  expect_s3_class(p_h, "gg")
  expect_s3_class(p_v, "gg")
})

## Multiple system prompts and temperatures

test_that("create_design crosses multiple system prompts", {
  design <- create_design(
    prompt = "Rate {{item}}.",
    items = context$items,
    models = "model_a",
    system_prompt = c("Be formal.", "Be casual."),
    factors = list(),
    temperature = 0.5
  )
  expect_equal(nrow(design$design), length(context$items) * 2)
})

test_that("create_design crosses multiple temperatures", {
  design <- create_design(
    prompt = "Rate {{item}}.",
    items = context$items,
    models = "model_a",
    system_prompt = "You are a rater.",
    factors = list(),
    temperature = c(0.5, 1.0)
  )
  expect_equal(nrow(design$design), length(context$items) * 2)
})
