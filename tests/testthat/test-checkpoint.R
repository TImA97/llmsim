test_that("save creates directory and writes checkpoint file", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))

  result_df <- data.frame(model = "m1", item_id = 1, iteration = 1)
  seed_array <- c(100L, 200L, 300L)
  hash <- "abc123"

  suppressMessages(
    llmsim:::._save_checkpoint(
      result_df = result_df,
      last_saved_idx = 0,
      seed_array = seed_array,
      seed_idx = 2,
      call_args_hash = hash,
      checkpoint_dir = tmp_dir
    )
  )

  expect_true(dir.exists(tmp_dir))
  expect_true(file.exists(file.path(tmp_dir, "checkpoint.rds")))
})

test_that("save writes correct data that can be read back", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))

  result_df <- data.frame(model = "m1", item_id = 1, iteration = 1)
  seed_array <- c(100L, 200L, 300L)
  hash <- "abc123"

  suppressMessages(
    llmsim:::._save_checkpoint(
      result_df = result_df,
      last_saved_idx = 0,
      seed_array = seed_array,
      seed_idx = 2,
      call_args_hash = hash,
      checkpoint_dir = tmp_dir
    )
  )

  ckpt <- readRDS(file.path(tmp_dir, "checkpoint.rds"))
  expect_equal(ckpt$results, result_df)
  expect_equal(ckpt$seed_array, seed_array)
  expect_equal(ckpt$seed_idx, 2)
  expect_equal(ckpt$call_args_hash, hash)
})

test_that("save does nothing when checkpoint_dir is NULL", {
  result_df <- data.frame(model = "m1", item_id = 1)

  expect_silent(
    llmsim:::._save_checkpoint(
      result_df = result_df,
      last_saved_idx = 0,
      seed_array = 1:10,
      seed_idx = 1,
      call_args_hash = "x",
      checkpoint_dir = NULL
    )
  )
})

# Atomic write: save to .tmp first, then rename to checkpoint.rds.
# "Success" = the function returned without error — both saveRDS and rename completed.
test_that("save leaves no .tmp file after success", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))

  result_df <- data.frame(model = "m1", item_id = 1)
  seed_array <- 1:5
  hash <- "xyz"

  suppressMessages(
    llmsim:::._save_checkpoint(
      result_df = result_df,
      last_saved_idx = 0,
      seed_array = seed_array,
      seed_idx = 1,
      call_args_hash = hash,
      checkpoint_dir = tmp_dir
    )
  )

  expect_false(file.exists(file.path(tmp_dir, "checkpoint.rds.tmp")))
})

test_that("load returns NULL when no checkpoint file exists", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir)

  result <- llmsim:::._load_checkpoint(tmp_dir, "any_hash")
  expect_null(result)
})

test_that("load returns checkpoint when hash matches", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir)

  # Write a checkpoint
  ckpt <- list(
    results = data.frame(model = "m1"),
    seed_array = c(100L, 200L),
    seed_idx = 2,
    call_args_hash = "match_hash"
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  result <- llmsim:::._load_checkpoint(tmp_dir, "match_hash")
  expect_equal(result$seed_idx, 2)
  expect_equal(result$call_args_hash, "match_hash")
  expect_equal(result$results, ckpt$results)
})

test_that("load stops when hash differs", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir)

  ckpt <- list(
    results = data.frame(model = "m1"),
    seed_array = c(100L),
    seed_idx = 1,
    call_args_hash = "old_hash"
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  expect_error(
    llmsim:::._load_checkpoint(tmp_dir, "different_hash"),
    "call arguments differ"
  )
})

test_that("load skips hash check when force_resume = TRUE", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir)

  ckpt <- list(
    results = data.frame(model = "m1"),
    seed_array = c(100L),
    seed_idx = 1,
    call_args_hash = "old_hash"
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  expect_message(
    result <- llmsim:::._load_checkpoint(tmp_dir, "different_hash", force_resume = TRUE),
    "force_resume"
  )
  expect_equal(result$seed_idx, 1)
})

test_that("save reports number of new calls since last save", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))

  result_df <- data.frame(model = "m1", item_id = 1, iteration = 1)
  seed_array <- 1:10
  hash <- "x"

  captured_msg <- character(0)
  withCallingHandlers(
    llmsim:::._save_checkpoint(
      result_df = result_df,
      last_saved_idx = 1,
      seed_array = seed_array,
      seed_idx = 5,
      call_args_hash = hash,
      checkpoint_dir = tmp_dir
    ),
    message = function(m) {
      captured_msg <<- c(captured_msg, conditionMessage(m))
    }
  )

  expect_true(grepl("4 calls completed", captured_msg[1], fixed = TRUE))
  expect_true(grepl("3 new since last save", captured_msg[1], fixed = TRUE))
})
