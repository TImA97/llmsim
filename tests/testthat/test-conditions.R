test_that("returns correct dimensions with single factor", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1", "Q2"),
    models = c("a", "b"),
    system_prompt = c("prompt1"),
    factors = list(example = c("x", "y")),
    temperature = c(1)
  )
  expect_equal(nrow(grid), 8) # 2 items x 2 models x 1 prompt x 2 examples x 1 temp
})


test_that("returns correct dimensions with multiple factors", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a", "b"),
    system_prompt = c("p1", "p2"),
    factors = list(example = c("x", "y"), scale = c("0-100", "1-9")),
    temperature = c(0.7, 1.0)
  )
  expect_equal(nrow(grid), 32) # 2 x 2 x 2 x 2 x 2
})

test_that("returns correct dimensions with empty factors", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a", "b"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1)
  )
  expect_equal(nrow(grid), 2) # 2 models x 1 prompt x 1 temp
})

test_that("contains all expected column names", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(example = c("x"), scale = c("s")),
    temperature = c(1)
  )
  expect_true(all(c("condition_id", "item_id", "model", "system_prompt", "temperature", "example", "scale") %in% names(grid)))
  # iteration is NOT in the base grid (added inline in the simulation loop)
  expect_false("iteration" %in% names(grid))
})

test_that("contains all factor levels in output", {
  grid <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("m1", "m2"),
    system_prompt = c("p1"),
    factors = list(example = c("x", "y")),
    temperature = c(1)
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
    temperature = c(1)
  )
  expect_true(is.data.frame(grid))
})

test_that("extend_grid_with_iterations replicates each row n_iter times", {
  base <- llmsim:::._build_condition_grid(
    items = c("Q1", "Q2"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1)
  )
  tasks <- llmsim:::._extend_grid_with_iterations(base, n_iter = 3)
  expect_equal(nrow(tasks), nrow(base) * 3)
})

test_that("extend_grid_with_iterations inserts iteration column as second column", {
  base <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1)
  )
  tasks <- llmsim:::._extend_grid_with_iterations(base, n_iter = 2)
  expect_equal(names(tasks)[2], "iteration")
})

test_that("extend_grid_with_iterations cycles iteration values 1..n_iter per condition", {
  base <- llmsim:::._build_condition_grid(
    items = c("Q1"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1)
  )
  tasks <- llmsim:::._extend_grid_with_iterations(base, n_iter = 4)
  expect_equal(tasks$iteration, rep(1:4, times = 1))
})

test_that("extend_grid_with_iterations preserves condition_id ordering", {
  base <- llmsim:::._build_condition_grid(
    items = c("Q1", "Q2"),
    models = c("a"),
    system_prompt = c("p1"),
    factors = list(),
    temperature = c(1)
  )
  tasks <- llmsim:::._extend_grid_with_iterations(base, n_iter = 2)
  # Each condition_id should repeat 2 times in order: 1,1,2,2,...
  expected_ids <- rep(base$condition_id, each = 2)
  expect_equal(tasks$condition_id, expected_ids)
})
