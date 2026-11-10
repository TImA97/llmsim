# checkpoint_options() and retry_options(): validation, printing, and the
# error for the replaced argument names.

test_that("checkpoint_options() stores and checks its values", {
  x <- checkpoint_options(dir = "ckpt", interval = 10, cleanup = FALSE)
  expect_s3_class(x, "checkpoint_options")
  expect_identical(x$interval, 10L)
  expect_null(checkpoint_options()$dir)
  expect_error(checkpoint_options(dir = 1))
  expect_error(checkpoint_options(interval = 0))
  expect_error(checkpoint_options(cleanup = "yes"))
})

test_that("retry_options() stores and checks its values", {
  x <- retry_options(max_retries = 0, backoff_base = 1, backoff_max = 2)
  expect_s3_class(x, "retry_options")
  expect_identical(x$max_retries, 0L)
  expect_error(retry_options(max_retries = -1))
  expect_error(retry_options(backoff_base = -1))
  expect_error(retry_options(backoff_max = "a"))
})

test_that("print methods show the settings", {
  expect_output(print(checkpoint_options(dir = "ckpt")), "Folder:   ckpt")
  expect_output(print(checkpoint_options()), "nothing is saved")
  expect_output(print(retry_options()), "Retries:  3")
})

test_that("llm_simulation() needs the option objects", {
  design <- create_design("Rate {{item}}.", items = "a", models = "m",
                          system_prompt = "")
  expect_error(llm_simulation(design, 1, checkpoint = "ckpt"),
               "checkpoint_options\\(\\)")
  expect_error(llm_simulation(design, 1, retry = list(max_retries = 1)),
               "retry_options\\(\\)")
})

test_that("old argument names give an error with the new form", {
  design <- create_design("Rate {{item}}.", items = "a", models = "m",
                          system_prompt = "")
  expect_error(llm_simulation(design, 1, checkpoint_dir = "ckpt"),
               "checkpoint_options\\(dir = \\.\\.\\.\\)")
  expect_error(llm_simulation(design, 1, max_retries = 1),
               "retry_options\\(max_retries = \\.\\.\\.\\)")
  expect_error(continue_simulation(tempdir(), cleanup_on_success = FALSE),
               "checkpoint_options\\(cleanup = \\.\\.\\.\\)")
})

test_that("continue_simulation() refuses a different checkpoint folder", {
  expect_error(continue_simulation(tempdir(),
                                   checkpoint = checkpoint_options(dir = "other")),
               "dir")
})
