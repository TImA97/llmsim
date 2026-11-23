test_that("save creates directory and writes checkpoint file", {
  tmp_dir <- tempfile("ckpt")
  on.exit(unlink(tmp_dir, recursive = TRUE))

  result_df <- data.frame(model = "m1", item_id = 1, iteration = 1)
  seed_array <- c(100L, 200L, 300L)
  hash <- "abc123"

  suppressMessages(
    llmsim:::._save_checkpoint(
      result_df = result_df,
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
    "belongs to a run with other settings"
  )
})

# --- resume must keep previously completed results ---

test_that("resume preserves previously completed results in final output", {
  # Design: 2 items, no factors => 2 total calls
  design <- llmsim::create_design(
    prompt = "Rate {{item}}",
    items = c("A", "B"),
    factors = list(),
    models = "llama3",
    system_prompt = "You are a rater."
  )

  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating"),
    confidence = ellmer::type_integer("Confidence level")
  )

  # Compute the same call_args_hash that llm_simulation would compute
  # using the actual design metadata values
  design_prompt <- design$metadata$prompt
  design_items <- design$metadata$items
  design_factors <- design$metadata$factors
  design_models <- design$metadata$models
  design_sysprompt <- design$metadata$system_prompt

  provider <- "ollama"
  host_url <- "http://localhost:11434"
  iterations <- 1
  seeds_val <- c(100L, 200L)
  max_text_length <- 20
  max_retries <- 0
  backoff_base <- 5   # must match llm_simulation default
  backoff_max <- 60   # must match llm_simulation default
  ellmer_params <- NULL
  delay <- 0

  call_args <- list(
    prompt = design_prompt,
    items = design_items,
    factors = design_factors,
    models = design_models,
    provider = provider,
    host_url = host_url,
    system_prompt = design_sysprompt,
    iterations = iterations,
    response_schema = response_schema,
    seeds = seeds_val,
    max_text_length = max_text_length,
    max_retries = max_retries,
    backoff_base = backoff_base,
    backoff_max = backoff_max,
    ellmer_params = ellmer_params,
    delay = delay
  )
  call_args_hash <- llmsim:::._hash_call_args(call_args)

  # Create a checkpoint: 1 of 2 calls completed
  tmp_dir <- tempfile("ckpt_resume")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  completed_df <- data.frame(
    model = "llama3",
    system_prompt = "You are a rater.",
    item_id = 1L,
    iteration = 1L,
    temperature = 0.7,
    condition_id = 1L,
    number_of_retries = 0L,
    iteration_start_time = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
    duration_ms = 50,
    tokens_in = 20L,
    tokens_out = 8L,
    cost_usd = 0.0005,
    failure_reason = NA,
    seed = 100L,
    rating = 4L,
    confidence = 3L,
    stringsAsFactors = FALSE
  )
  ckpt <- list(
    results = completed_df,
    seed_array = c(100L, 200L),
    seed_idx = 2,
    call_args_hash = call_args_hash
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  # Run simulation with the checkpoint — should resume from call 2
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    list(
      parsed = list(rating = 5L, confidence = 4L),
      metadata = list(
        duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
        cost_usd = 0.0003, failure_reason = NA
      )
    )
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit({
    assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim")
    assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim")
  }, add = TRUE)

  result <- llmsim::llm_simulation(
    design = design,
    iterations = 1,
    provider = "ollama",
    host_url = "http://localhost:11434",
    response_schema = response_schema,
    seeds = c(100L, 200L),
    delay = 0,
    verbose = FALSE,
    checkpoint = checkpoint_options(dir = tmp_dir, interval = 1, cleanup = FALSE),
    retry = retry_options(max_retries = 0))

  # Must have BOTH the resumed row and the newly completed row
  expect_equal(nrow(result$data), 2L)
  expect_setequal(result$data$item_id, c(1L, 2L))
  expect_setequal(result$data$rating, c(4L, 5L))
})

test_that("a checkpoint with the historical field name seed_idx resumes correctly", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}",
    items = c("A", "B"),
    factors = list(),
    models = "llama3",
    system_prompt = "You are a rater."
  )

  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )

  # The call arguments stored in the checkpoint (their hash must match the
  # resumed run's)
  call_args <- list(
    prompt          = design$metadata$prompt,
    items           = design$metadata$items,
    factors         = design$metadata$factors,
    models          = design$metadata$models,
    provider        = "ollama",
    host_url        = "http://localhost:11434",
    system_prompt   = design$metadata$system_prompt,
    iterations      = 1,
    response_schema = response_schema,
    seeds           = c(100L, 200L),
    max_text_length = 20,
    max_retries     = 0,
    backoff_base    = 5,
    backoff_max     = 60,
    ellmer_params   = NULL,
    delay           = 0
  )

  tmp_dir <- tempfile("ckpt_prerename")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE)

  completed <- data.frame(
    model                = "llama3",
    system_prompt        = "You are a rater.",
    item_id              = 1L,
    iteration            = 1L,
    temperature          = NA_real_,
    condition_id         = 1L,
    number_of_retries    = 0L,
    iteration_start_time = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
    duration_ms          = 50,
    tokens_in            = 20L,
    tokens_out           = 8L,
    cost_usd             = 0.0005,
    energy_kwh_share     = NA_real_,
    failure_reason       = NA_character_,
    failure_response     = NA_character_,
    seed                 = 100L,
    rating               = 4L,
    stringsAsFactors     = FALSE
  )

  # The checkpoint stores the resume position in the field `seed_idx`;
  # energy_blocks and endpoints are absent here
  saveRDS(
    list(
      results        = completed,
      seed_array     = c(100L, 200L),
      seed_idx       = 2,
      call_args_hash = llmsim:::._hash_call_args(call_args),
      call_args      = call_args
    ),
    file.path(tmp_dir, "checkpoint.rds")
  )

  # Mock dispatch: count the new calls
  n_calls <- 0L
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    n_calls <<- n_calls + 1L
    list(
      parsed = list(rating = 5L),
      metadata = list(
        duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
        cost_usd = 0.0003, failure_reason = NA
      )
    )
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit({
    assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim")
    assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim")
  }, add = TRUE)

  result <- suppressWarnings(llmsim::llm_simulation(
    design = design,
    iterations = 1,
    provider = "ollama",
    host_url = "http://localhost:11434",
    response_schema = response_schema,
    seeds = c(100L, 200L),
    verbose = FALSE,
    checkpoint = checkpoint_options(dir = tmp_dir, interval = 10, cleanup = FALSE),
    retry = retry_options(max_retries = 0)
  ))

  # Only the one call that was still missing ran
  expect_equal(n_calls, 1L)
  # The saved row and the new row are both in the result
  expect_equal(nrow(result$data), 2L)
  expect_setequal(result$data$item_id, c(1L, 2L))
  expect_setequal(result$data$rating, c(4L, 5L))
})

test_that("checkpoint_dir = NULL performs no checkpointing", {
  save_counter <- 0
  orig_save <- llmsim:::._save_checkpoint
  assignInNamespace("._save_checkpoint", function(...) {
    save_counter <<- save_counter + 1
    orig_save(...)
  }, ns = "llmsim")
  withr::defer(assignInNamespace("._save_checkpoint", orig_save, ns = "llmsim"))

  design <- llmsim::create_design(
    prompt = "Rate {{item}}",
    items = c("A", "B"),
    factors = list(),
    models = "llama3",
    system_prompt = "You are a rater."
  )

  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )

  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    list(
      parsed = list(rating = 5L),
      metadata = list(
        duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
        cost_usd = 0.0003, failure_reason = NA
      )
    )
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))

  # Run with checkpoint_dir = NULL (no checkpointing)
  result <- llmsim::llm_simulation(
    design = design,
    iterations = 1,
    provider = "ollama",
    host_url = "http://localhost:11434",
    response_schema = response_schema,
    verbose = FALSE,
    checkpoint = checkpoint_options(dir = NULL),
    retry = retry_options(max_retries = 0, backoff_base = 30, backoff_max = 60))

  # Should complete normally with 2 rows
  expect_equal(nrow(result$data), 2L)

  # _save_checkpoint should NOT have been called
  expect_equal(save_counter, 0L)
})

