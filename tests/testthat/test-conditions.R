test_that("returns correct dimensions with single factor", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1", "Q2"),
    models = c("a", "b"),
    system_prompt = c("prompt1"),
    factors = list(example = c("x", "y")),
    temperature = c(1),
    n_iter = 1
  )
  expect_equal(nrow(grid), 8) # 2 x items 2 models x 1 prompt x 2 examples x 1 temp x 1 iteration
})

test_that("returns correct dimensions with multiple iterations", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1", "Q2"),
    models = c("a", "b"),
    system_prompt = c("prompt1"),
    factors = list(example = c("x", "y")),
    temperature = c(1),
    n_iter = 5
  )
  expect_equal(nrow(grid), 40) # 2 x items 2 models x 1 prompt x 2 examples x 1 temp x 5 iteration
})


test_that("returns correct dimensions with multiple factors", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a", "b"),
    system_prompt = c("p1", "p2"),
    factors = list(example = c("x", "y"), scale = c("0-100", "1-9")),
    temperature = c(0.7, 1.0),
    n_iter = 1
  )
  expect_equal(nrow(grid), 32) # 2 x 2 x 2 x 2 x 2
})

test_that("returns correct dimensions with empty factors", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a", "b"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1),
    n_iter = 1
  )
  expect_equal(nrow(grid), 2) # 2 models x 1 prompt x 1 temp
})

test_that("contains all expected column names", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(example = c("x"), scale = c("s")),
    temperature = c(1),
    n_iter = 1
  )
  expect_true(all(c("item_id", "model", "system_prompt", "temperature", "example", "scale", "iteration") %in% names(grid)))
})

test_that("contains all factor levels in output", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("m1", "m2"),
    system_prompt = c("p1"),
    factors = list(example = c("x", "y")),
    temperature = c(1),
    n_iter = 1
  )
  expect_true(all(c("m1", "m2") %in% grid$model))
  expect_true(all(c("x", "y") %in% grid$example))
})

test_that("returns data.frame type", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1),
    n_iter = 1
  )
  expect_true(is.data.frame(grid))
})
