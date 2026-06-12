test_that("returns n random seeds when seeds is NULL", {
  result <- llmsim:::._generate_seeds(50, seeds = NULL)
  expect_equal(length(result), 50)
  expect_true(all(result >= 1) && all(result <= 1e9))
  expect_equal(length(unique(result)), 50) # no replacement
})

test_that("returns provided seeds unchanged", {
  provided <- c(100L, 200L, 300L)
  result <- llmsim:::._generate_seeds(3, seeds = provided)
  expect_equal(result, provided)
})

test_that("seed vector has correct length for simulation sizing", {
  # 2 models x 1 condition x 3 items x 2 iter = 12
  n <- 12
  result <- llmsim:::._generate_seeds(n)
  expect_equal(length(result), n)
})

test_that("all seeds are unique", {
  # 2 models x 1 condition x 3 items x 2 iter = 12
  n <- 100
  result <- llmsim:::._generate_seeds(n)
  expect_equal(length(unique(result)), n)
})
