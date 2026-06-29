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
  # iteration is NOT in the base grid (added by simulation via ._extend_grid_with_iterations)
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

# --- ._extend_grid_with_iterations ---

test_that("extend grid with n_iter = 1 returns same row count", {
  base <- data.frame(
    condition_id = 1:4,
    item_id = c(1, 1, 2, 2),
    model = c("a", "b", "a", "b"),
    stringsAsFactors = FALSE
  )
  extended <- llmsim:::._extend_grid_with_iterations(base, n_iter = 1)
  expect_equal(nrow(extended), 4)
  expect_true("iteration" %in% names(extended))
  expect_equal(extended$iteration, rep(1, 4))
})

test_that("extend grid with n_iter > 1 repeats each condition", {
  base <- data.frame(
    condition_id = 1:3,
    item_id = c(1, 2, 3),
    model = c("a", "a", "a"),
    stringsAsFactors = FALSE
  )
  extended <- llmsim:::._extend_grid_with_iterations(base, n_iter = 3)
  expect_equal(nrow(extended), 9)
  expect_equal(as.numeric(table(extended$iteration)), rep(3, 3))
  # iteration varies fastest within each condition
  expect_equal(extended$iteration[1:3], c(1, 2, 3))
  expect_equal(extended$iteration[4:6], c(1, 2, 3))
})

test_that("extend grid preserves all base columns", {
  base <- data.frame(
    condition_id = 1:2,
    item_id = c(1, 2),
    model = c("a", "b"),
    system_prompt = c("p1", "p1"),
    temperature = c(0.7, 0.7),
    stringsAsFactors = FALSE
  )
  extended <- llmsim:::._extend_grid_with_iterations(base, n_iter = 2)
  expect_true(all(names(base) %in% names(extended)))
  expect_equal(nrow(extended), 4)
})

test_that("extend grid iteration column is after condition_id", {
  base <- data.frame(
    condition_id = 1:2,
    item_id = c(1, 2),
    model = c("a", "b"),
    stringsAsFactors = FALSE
  )
  extended <- llmsim:::._extend_grid_with_iterations(base, n_iter = 2)
  iter_pos <- which(names(extended) == "iteration")
  cond_pos <- which(names(extended) == "condition_id")
  expect_true(iter_pos > cond_pos)
})

test_that("extend grid condition_id repeats correctly for each iteration", {
  base <- data.frame(
    condition_id = 1:2,
    model = c("a", "b"),
    stringsAsFactors = FALSE
  )
  extended <- llmsim:::._extend_grid_with_iterations(base, n_iter = 3)
  expect_equal(extended$condition_id, c(1, 1, 1, 2, 2, 2))
})
