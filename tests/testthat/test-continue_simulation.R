# Tests for continue_simulation() -----------------------------

# Helper: create a mock checkpoint with 1 of 2 calls completed
make_mock_checkpoint <- function(call_args, call_args_hash) {
  list(
    results = data.frame(
      model = "llama3",
      system_prompt = "You are a rater.",
      item_id = 1L,
      iteration = 1L,
      temperature = 0.7,
      condition_id = 1L,
      number_of_retries = 0L,
      iteration_start_time = as.POSIXct("2026-01-01 00:00:00", tz = "UTC"),
      duration_ms = 50L,
      tokens_in = 20L,
      tokens_out = 8L,
      cost_usd = 0.0005,
      failure_reason = NA,
      seed = 100L,
      rating = 4L,
      stringsAsFactors = FALSE
    ),
    seed_array = c(100L, 200L),
    seed_idx = 2,
    call_args_hash = call_args_hash,
    call_args = call_args
  )
}

# Helper: compute the same hash that llm_simulation would compute
compute_hash <- function(prompt, items, factors, models, system_prompt,
                          iterations, response_schema,
                          provider, host_url, seeds, max_text_length,
                          max_retries, backoff_base, backoff_max,
                          ellmer_params, delay) {
  call_args <- list(
    prompt = prompt,
    items = items,
    factors = factors,
    models = models,
    provider = provider,
    host_url = host_url,
    system_prompt = system_prompt,
    iterations = iterations,
    response_schema = response_schema,
    seeds = seeds,
    max_text_length = max_text_length,
    max_retries = max_retries,
    backoff_base = backoff_base,
    backoff_max = backoff_max,
    ellmer_params = ellmer_params,
    delay = delay
  )
  call_args_for_hash <- call_args
  call_args_for_hash$response_schema <- llmsim:::._describe_response_schema(call_args_for_hash$response_schema)
  digest::digest(call_args_for_hash)
}

# ------------------------------------------------------------------
# Error cases
# ------------------------------------------------------------------

test_that("continue_simulation errors when no checkpoint file exists", {
  tmp_dir <- tempfile("ckpt_missing")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE))

  expect_error(
    continue_simulation(tmp_dir),
    "No checkpoint file found"
  )
})

test_that("continue_simulation errors when checkpoint has NULL call_args", {
  tmp_dir <- tempfile("ckpt_null_args")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir)

  # Write a checkpoint without call_args
  saveRDS(list(results = data.frame(x = 1), call_args = NULL),
          file.path(tmp_dir, "checkpoint.rds"))

  expect_error(
    continue_simulation(tmp_dir),
    "does not contain call_args"
  )
})

test_that("continue_simulation propagates hash mismatch error", {
  tmp_dir <- tempfile("ckpt_hash_mismatch")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir)

  # Create a checkpoint with a wrong hash
  ckpt <- list(
    results = data.frame(x = 1),
    seed_array = 1:5,
    seed_idx = 1,
    call_args_hash = "wrong_hash",
    call_args = list(prompt = "x", items = "y", factors = list(),
                     models = "m", provider = "p", host_url = "u",
                     system_prompt = "s", iterations = 1,
                     response_schema = ellmer::type_object(rating = ellmer::type_integer("R")),
                     seeds = NULL, max_text_length = 20, max_retries = 3,
                     backoff_base = 30, backoff_max = 60,
                     ellmer_params = NULL, delay = 0)
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  expect_error(
    continue_simulation(tmp_dir),
    "call arguments differ"
  )
})

# ------------------------------------------------------------------
# Successful resume
# ------------------------------------------------------------------

test_that("continue_simulation successfully resumes from checkpoint", {
  # Setup: 2 items, 1 model, 1 iteration => 2 calls total
  prompt <- "Rate {{item}}"
  items <- c("A", "B")
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."

  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )

  # Compute the hash that llm_simulation would use
  call_args_hash <- compute_hash(
    prompt = prompt, items = items, factors = factors, models = models,
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, provider = "ollama",
    host_url = "http://localhost:11434", seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )

  # Build call_args
  call_args <- list(
    prompt = prompt,
    items = items,
    factors = factors,
    models = models,
    provider = "ollama",
    host_url = "http://localhost:11434",
    system_prompt = system_prompt,
    iterations = 1,
    response_schema = response_schema,
    seeds = NULL,
    max_text_length = 20,
    max_retries = 3,
    backoff_base = 30,
    backoff_max = 60,
    ellmer_params = NULL,
    delay = 0
  )

  # Create a checkpoint with 1 of 2 calls completed
  tmp_dir <- tempfile("ckpt_resume")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  ckpt <- make_mock_checkpoint(call_args, call_args_hash)
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  # Mock the dispatch to return different ratings for item 2
  mock_dispatch_count <- 0
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    mock_dispatch_count <<- mock_dispatch_count + 1
    # Only the second item (item_id = 2) should trigger a real dispatch
    # item 1 was already completed in the checkpoint
    list(
      parsed = list(rating = 5L),
      metadata = list(
        duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
        cost_usd = 0.0003, failure_reason = NA
      )
    )
  }

  # Store originals and restore after test
  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  # Mock the chat handle creation (we just need it to exist, not do anything)
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  # Call continue_simulation with cleanup_on_success = FALSE to inspect checkpoint
  result <- continue_simulation(
    tmp_dir,
    checkpoint_interval = 1,
    cleanup_on_success = FALSE,
    verbose = FALSE
  )

  # Must have BOTH the resumed row and the newly completed row
  expect_equal(nrow(result$data), 2L)
  expect_equal(result$data$item_id, c(1L, 2L))
  expect_equal(result$data$rating, c(4L, 5L))

  # Verify checkpoint still exists (cleanup_on_success = FALSE)
  expect_true(file.exists(file.path(tmp_dir, "checkpoint.rds")))

  # Mock dispatch should have been called exactly once (for item 2)
  expect_equal(mock_dispatch_count, 1L)
})

test_that("continue_simulation with cleanup_on_success = TRUE removes checkpoint on success", {
  # Setup
  tmp_dir <- tempfile("ckpt_cleanup")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  # Create a minimal checkpoint for a completed simulation
  prompt <- "Rate {{item}}"
  items <- c("A")
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."
  response_schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))

  call_args <- list(
    prompt = prompt, items = items, factors = factors, models = models,
    provider = "ollama", host_url = "http://localhost:11434",
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )

  # Compute hash
  call_args_for_hash <- call_args
  call_args_for_hash$response_schema <- llmsim:::._describe_response_schema(response_schema)
  call_args_hash <- digest::digest(call_args_for_hash)

  # Checkpoint says all calls are done
  ckpt <- list(
    results = data.frame(
      model = "llama3", system_prompt = system_prompt, item_id = 1L,
      iteration = 1L, temperature = 0.7, condition_id = 1L,
      number_of_retries = 0L, iteration_start_time = Sys.time(),
      duration_ms = 50L, tokens_in = 20L, tokens_out = 8L,
      cost_usd = 0.0005, failure_reason = NA, seed = 100L, rating = 4L,
      stringsAsFactors = FALSE
    ),
    seed_array = 100L,
    seed_idx = 2,  # past the end
    call_args_hash = call_args_hash,
    call_args = call_args
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  # Mock dispatch should never be called (everything already done)
  mock_dispatch_count <- 0
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    mock_dispatch_count <<- mock_dispatch_count + 1
    list(
      parsed = list(rating = 5L),
      metadata = list(duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
                      cost_usd = 0.0003, failure_reason = NA)
    )
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  # Call with cleanup_on_success = TRUE (default behavior, but explicit here)
  result <- continue_simulation(
    tmp_dir,
    checkpoint_interval = 1,
    cleanup_on_success = TRUE,
    verbose = FALSE
  )

  # Should return the completed result
  expect_equal(nrow(result$data), 1L)

  # Checkpoint directory should be removed
  expect_false(dir.exists(tmp_dir))

  # Mock should NOT have been called
  expect_equal(mock_dispatch_count, 0L)
})

# ------------------------------------------------------------------
# Test with override parameters
# ------------------------------------------------------------------

test_that("continue_simulation allows overriding checkpoint_interval, verbose, show_errors", {
  tmp_dir <- tempfile("ckpt_override")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  prompt <- "Rate {{item}}"
  items <- c("A", "B")
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."
  response_schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))

  call_args <- list(
    prompt = prompt, items = items, factors = factors, models = models,
    provider = "ollama", host_url = "http://localhost:11434",
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )

  call_args_for_hash <- call_args
  call_args_for_hash$response_schema <- llmsim:::._describe_response_schema(response_schema)
  call_args_hash <- digest::digest(call_args_for_hash)

  # Checkpoint with 1 of 2 done
  ckpt <- make_mock_checkpoint(call_args, call_args_hash)
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  # Track how many times the dispatch is called
  mock_dispatch_count <- 0
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    mock_dispatch_count <<- mock_dispatch_count + 1
    list(
      parsed = list(rating = 5L),
      metadata = list(duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
                      cost_usd = 0.0003, failure_reason = NA)
    )
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  # Use checkpoint_interval = 1 to trigger immediate save
  result <- continue_simulation(
    tmp_dir,
    checkpoint_interval = 1,
    cleanup_on_success = FALSE,
    verbose = FALSE,        # override to FALSE
    show_errors = TRUE      # override to TRUE
  )

  expect_equal(nrow(result$data), 2L)
  expect_equal(mock_dispatch_count, 1L)
})

# ------------------------------------------------------------------
# Test fully completed simulation
# ------------------------------------------------------------------

test_that("continue_simulation returns full result when checkpoint is already complete", {
  tmp_dir <- tempfile("ckpt_complete")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)

  prompt <- "Rate {{item}}"
  items <- c("A")  # 1 item only
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."
  response_schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))

  call_args <- list(
    prompt = prompt, items = items, factors = factors, models = models,
    provider = "ollama", host_url = "http://localhost:11434",
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )

  call_args_for_hash <- call_args
  call_args_for_hash$response_schema <- llmsim:::._describe_response_schema(response_schema)
  call_args_hash <- digest::digest(call_args_for_hash)

  # Checkpoint with all calls done (seed_idx = 2 for 1 item = past the end)
  ckpt <- list(
    results = data.frame(
      model = "llama3", system_prompt = system_prompt, item_id = 1L,
      iteration = 1L, temperature = 0.7, condition_id = 1L,
      number_of_retries = 0L, iteration_start_time = Sys.time(),
      duration_ms = 50L, tokens_in = 20L, tokens_out = 8L,
      cost_usd = 0.0005, failure_reason = NA, seed = 100L, rating = 4L,
      stringsAsFactors = FALSE
    ),
    seed_array = 100L,
    seed_idx = 2,  # past the end => nothing to do
    call_args_hash = call_args_hash,
    call_args = call_args
  )
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  # Mock should never be called
  mock_dispatch_count <- 0
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    mock_dispatch_count <<- mock_dispatch_count + 1
    list(
      parsed = list(rating = 5L),
      metadata = list(duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
                      cost_usd = 0.0003, failure_reason = NA)
    )
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  result <- continue_simulation(
    tmp_dir,
    checkpoint_interval = 1,
    cleanup_on_success = FALSE,
    verbose = FALSE
  )

  expect_equal(nrow(result$data), 1L)
  expect_equal(result$data$rating, 4L)

  # No LLM calls should be made
  expect_equal(mock_dispatch_count, 0L)
})

# ------------------------------------------------------------------
# ... handling: provider options are forwarded, retry params are ignored
# ------------------------------------------------------------------

test_that("continue_simulation forwards provider-specific ... arguments", {
  # Regression: a non-empty ... used to be spliced with `!!!dots`, which is
  # invalid base-R (triple negation) and broke the resumed run.
  prompt <- "Rate {{item}}"
  items <- c("A", "B")
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."

  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )

  call_args_hash <- compute_hash(
    prompt = prompt, items = items, factors = factors, models = models,
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, provider = "ollama",
    host_url = "http://localhost:11434", seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )

  call_args <- list(
    prompt = prompt,
    items = items,
    factors = factors,
    models = models,
    provider = "ollama",
    host_url = "http://localhost:11434",
    system_prompt = system_prompt,
    iterations = 1,
    response_schema = response_schema,
    seeds = NULL,
    max_text_length = 20,
    max_retries = 3,
    backoff_base = 30,
    backoff_max = 60,
    ellmer_params = NULL,
    delay = 0
  )

  tmp_dir <- tempfile("ckpt_dots")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  ckpt <- make_mock_checkpoint(call_args, call_args_hash)
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    list(
      parsed = list(rating = 5L),
      metadata = list(
        duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
        cost_usd = 0.0003, failure_reason = NA
      )
    )
  }

  # Capture the ... forwarded to the chat handle
  captured <- new.env()
  chat_mock <- function(provider, model, host_url, system_prompt, seed,
                        ellmer_params = NULL, ...) {
    captured$args <- list(...)
    function(messages) NULL
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle", chat_mock, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  result <- continue_simulation(
    tmp_dir,
    cleanup_on_success = FALSE,
    verbose = FALSE,
    api_key = "test-key"
  )

  expect_s3_class(result, "sim_result")
  expect_equal(nrow(result$data), 2L)
  expect_equal(captured$args, list(api_key = "test-key"))
})

test_that("continue_simulation ignores retry parameters supplied via ...", {
  # max_retries/backoff_base/backoff_max are part of the checkpoint's
  # call-argument hash, so they must always come from the stored call_args.
  # With checkpoint max_retries = 2 and a failing first dispatch, the resumed
  # run must retry once and succeed — even when ... tries to override.
  prompt <- "Rate {{item}}"
  items <- c("A", "B")
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."

  response_schema <- ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )

  # Checkpoint values: max_retries = 2, zero backoff so the test does not sleep
  call_args_hash <- compute_hash(
    prompt = prompt, items = items, factors = factors, models = models,
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, provider = "ollama",
    host_url = "http://localhost:11434", seeds = NULL,
    max_text_length = 20, max_retries = 2, backoff_base = 0, backoff_max = 0,
    ellmer_params = NULL, delay = 0
  )

  call_args <- list(
    prompt = prompt,
    items = items,
    factors = factors,
    models = models,
    provider = "ollama",
    host_url = "http://localhost:11434",
    system_prompt = system_prompt,
    iterations = 1,
    response_schema = response_schema,
    seeds = NULL,
    max_text_length = 20,
    max_retries = 2,
    backoff_base = 0,
    backoff_max = 0,
    ellmer_params = NULL,
    delay = 0
  )

  tmp_dir <- tempfile("ckpt_retry")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  ckpt <- make_mock_checkpoint(call_args, call_args_hash)
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  dispatch_count <- 0L
  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    dispatch_count <<- dispatch_count + 1L
    if (dispatch_count == 1L) {
      # First attempt fails with a retryable error
      list(
        parsed = NULL,
        metadata = list(
          duration_ms = NA, tokens_in = NA, tokens_out = NA,
          cost_usd = NA, failure_reason = "connection refused"
        )
      )
    } else {
      list(
        parsed = list(rating = 5L),
        metadata = list(
          duration_ms = 60L, tokens_in = 22L, tokens_out = 6L,
          cost_usd = 0.0003, failure_reason = NA
        )
      )
    }
  }

  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm", mock_dispatch, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(...) function(messages) NULL, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  # Attempt to override the retry parameters via ... — they must be ignored,
  # and the drop must be announced with a warning naming the arguments.
  dropped_msgs <- character()
  result <- withCallingHandlers(
    continue_simulation(
      tmp_dir,
      cleanup_on_success = FALSE,
      verbose = FALSE,
      max_retries = 0,
      backoff_base = 999,
      backoff_max = 999
    ),
    warning = function(w) {
      dropped_msgs <<- c(dropped_msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  dropped_msg <- paste(dropped_msgs, collapse = "\n")
  expect_match(dropped_msg, "were dropped")
  expect_match(dropped_msg, "max_retries")
  expect_match(dropped_msg, "backoff_base")
  expect_match(dropped_msg, "backoff_max")

  expect_s3_class(result, "sim_result")
  # Two dispatches: the failed first attempt plus one successful retry,
  # proving the checkpoint's max_retries = 2 (not the dots' 0) won.
  expect_equal(dispatch_count, 2L)
  expect_equal(result$data$rating[2L], 5L)
  expect_equal(result$data$number_of_retries[2L], 1L)
})

test_that("continue_simulation warns on ... typos of llm_simulation() parameters", {
  # Same checkpoint setup as the successful resume test: 2 items, 1 of 2 done.
  prompt <- "Rate {{item}}"
  items <- c("A", "B")
  factors <- list()
  models <- "llama3"
  system_prompt <- "You are a rater."
  response_schema <- ellmer::type_object(rating = ellmer::type_integer("Rating"))

  call_args_hash <- compute_hash(
    prompt = prompt, items = items, factors = factors, models = models,
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, provider = "ollama",
    host_url = "http://localhost:11434", seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )
  call_args <- list(
    prompt = prompt, items = items, factors = factors, models = models,
    provider = "ollama", host_url = "http://localhost:11434",
    system_prompt = system_prompt, iterations = 1,
    response_schema = response_schema, seeds = NULL,
    max_text_length = 20, max_retries = 3, backoff_base = 30, backoff_max = 60,
    ellmer_params = NULL, delay = 0
  )

  tmp_dir <- tempfile("ckpt_typo")
  on.exit(unlink(tmp_dir, recursive = TRUE))
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  ckpt <- make_mock_checkpoint(call_args, call_args_hash)
  saveRDS(ckpt, file.path(tmp_dir, "checkpoint.rds"))

  # Capture what reaches the chat-handle layer (i.e. what llm_simulation
  # would forward to ellmer::chat via ...).
  captured_dots <- new.env()
  orig_dispatch <- llmsim:::._dispatch_llm
  assignInNamespace("._dispatch_llm",
                    function(chat_handle, prompt, response_schema) {
                      list(
                        parsed = list(rating = 5L),
                        metadata = list(duration_ms = 50L, tokens_in = 1L,
                                        tokens_out = 1L, cost_usd = 0,
                                        failure_reason = NA)
                      )
                    }, ns = "llmsim")
  on.exit(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"), add = TRUE)

  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._create_chat_handle",
                    function(provider, model, host_url, system_prompt, seed,
                             ellmer_params = NULL, ...) {
                      captured_dots$extra <- list(...)
                      function(messages) NULL
                    }, ns = "llmsim")
  on.exit(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"), add = TRUE)

  # 'iteratins' is a typo of 'iterations' (edit distance 1): it must warn
  # but still be forwarded to ellmer::chat().
  typo_msgs <- character()
  result <- withCallingHandlers(
    continue_simulation(
      tmp_dir,
      cleanup_on_success = FALSE,
      verbose = FALSE,
      iteratins = 1
    ),
    warning = function(w) {
      typo_msgs <<- c(typo_msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(result, "sim_result")
  expect_equal(nrow(result$data), 2L)
  expect_match(paste(typo_msgs, collapse = "\n"),
               "Did you mean 'iterations'")

  # The typo name is not dropped: it reaches the chat-handle layer.
  expect_true("iteratins" %in% names(captured_dots$extra))
})