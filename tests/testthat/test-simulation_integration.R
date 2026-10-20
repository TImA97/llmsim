# Integration tests that run the full llm_simulation() pipeline
# with mocked ._create_chat_handle and ._dispatch_llm to avoid real LLM calls.

response_schema <- ellmer::type_object(
  rating = ellmer::type_integer("Rating")
)

# Helper: run llm_simulation with both chat handle creation and dispatch mocked.
run_with_mock <- function(mock_dispatch_fn, sim_call,
                          mock_chat_fn = default_mock_chat) {
  orig_dispatch <- llmsim:::._dispatch_llm
  orig_chat <- llmsim:::._create_chat_handle
  assignInNamespace("._dispatch_llm", mock_dispatch_fn, ns = "llmsim")
  assignInNamespace("._create_chat_handle", mock_chat_fn, ns = "llmsim")
  withr::defer(assignInNamespace("._dispatch_llm", orig_dispatch, ns = "llmsim"))
  withr::defer(assignInNamespace("._create_chat_handle", orig_chat, ns = "llmsim"))
  force(sim_call)
}

# Default mock chat handle: matches the real ._create_chat_handle signature
default_mock_chat <- function(provider, model, host_url, system_prompt, seed,
                              ellmer_params = NULL, ...) {
  function(messages) NULL
}

# --- Always-succeed mock dispatch ---
mock_dispatch_always_ok <- function(parsed_list, meta_list = NULL) {
  function(chat_handle, prompt, response_schema) {
    list(
      parsed = parsed_list,
      metadata = meta_list %||% list(
        duration_ms = 50,
        tokens_in = 20L,
        tokens_out = 8L,
        cost_usd = 0.0005,
        failure_reason = NA
      )
    )
  }
}

test_that("full pipeline returns sim_result with correct row count", {
  items <- c("item A", "item B", "item C")
  models <- c("m1", "m2")
  prompt <- "Rate {{item}} on scale 1-5. Style: {{rating_style}}."
  factors <- list(rating_style = c("formal", "informal"))

  design <- llmsim::create_design(
    prompt = prompt,
    items = items,
    factors = factors,
    models = models,
    system_prompt = "You are a rater."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 4L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design        = design,
        iterations = 2,
        provider      = "ollama",
        host_url      = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  # Row count: 3 items * 2 models * 2 iters * 2 styles = 24
  expect_s3_class(result, "sim_result")
  expect_named(result, c("data", "metadata"))
  expect_equal(nrow(result$data), 24)

  # Metadata structure
  meta <- result$metadata
  expect_true("call_args" %in% names(meta))
  expect_true("call_args_hash" %in% names(meta))
  expect_true("condition_grid" %in% names(meta))
  expect_true("seeds" %in% names(meta))
  expect_true("session_info" %in% names(meta))

  # Required columns
  required_cols <- c("model", "system_prompt", "item_id", "iteration",
                     "temperature", "duration_ms", "tokens_in", "tokens_out",
                     "cost_usd", "failure_reason", "seed")
  expect_true(all(required_cols %in% names(result$data)))

  # Schema-derived columns present
  expect_true("rating" %in% names(result$data))

  # All calls succeeded (mock always succeeds)
  expect_true(all(is.na(result$data$failure_reason)))
})

test_that("mixed success/error rows have correct NA pattern", {
  call_counter <- 0

  mock_dispatch <- function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    if (call_counter %% 2 == 0) {
      list(
        parsed = list(rating = 5L),
        metadata = list(
          duration_ms = 60,
          tokens_in = 22L,
          tokens_out = 6L,
          cost_usd = 0.0003,
          failure_reason = NA
        )
      )
    } else {
      list(
        parsed = NULL,
        metadata = list(
          duration_ms = NA,
          tokens_in = NA,
          tokens_out = NA,
          cost_usd = NA,
          failure_reason = "simulated transient error"
        )
      )
    }
  }

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("x", "y"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate items."
  )

  expect_warning(result <- run_with_mock(mock_dispatch, {
    llmsim::llm_simulation(
      verbose         = FALSE,
      design          = design,
      iterations = 2,
      provider        = "ollama",
      host_url        = "http://localhost:11434",
      response_schema = response_schema
    )
  }), "2 of 4 LLM calls failed")

  # Some rows have failure_reason set and some don't
  has_failures <- any(grepl("simulated transient error",
                            result$data$failure_reason, ignore.case = TRUE))
  has_successes <- any(is.na(result$data$failure_reason))

  expect_true(has_failures, info = "expected some failed rows")
  expect_true(has_successes, info = "expected some successful rows")

  # Failed rows have NA metadata
  fail_idx <- grepl("simulated transient error",
                    result$data$failure_reason, ignore.case = TRUE)
  if (any(fail_idx)) {
    expect_true(all(is.na(result$data$duration_ms[fail_idx])))
    expect_true(all(is.na(result$data$tokens_in[fail_idx])))
    expect_true(all(is.na(result$data$tokens_out[fail_idx])))
    expect_true(all(is.na(result$data$cost_usd[fail_idx])))
  }
})

test_that("factor slimming replaces long levels with IDs", {
  long_factors <- list(
    treatment = c("This is a very long treatment description that exceeds limit",
                  "Another treatment description that is also quite lengthy here")
  )

  design <- llmsim::create_design(
    prompt = "Rate {{item}} with {{treatment}}.",
    items = "single item",
    factors = long_factors,
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        max_text_length = 20,
        response_schema = response_schema
      )
    }
  )

  # Treatment levels should be short IDs, not the original long text
  expect_true(all(nchar(as.character(result$data$treatment)) <= 20))
  expect_true(all(grepl("treatment_", result$data$treatment, fixed = TRUE)))

  # Mapping should be stored in metadata as data frames
  expect_true("factor_mappings" %in% names(result$metadata))
  expect_true("treatment" %in% names(result$metadata$factor_mappings))
  map <- result$metadata$factor_mappings$treatment
  expect_true(is.data.frame(map))
  expect_true("id" %in% names(map))
  expect_true("level" %in% names(map))
})

test_that("factor slimming handles empty string factor levels without producing NAs", {
  factors_with_empty <- list(
    example = c("This is a very long example text that exceeds the length limit",
                "")
  )

  design <- llmsim::create_design(
    prompt = "Rate {{item}} with {{example}}.",
    items = "single item",
    factors = factors_with_empty,
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 4L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        max_text_length = 20,
        response_schema = response_schema
      )
    }
  )

  # No NAs should appear in the slimmed factor column
  expect_true(!any(is.na(result$data$example)))
  # Both rows should have ID-style values
  expect_true(all(grepl("example_", result$data$example, fixed = TRUE)))
})

test_that("factor slimming uses vector element names as IDs when available", {
  named_factors <- list(
    treatment = c(
      formal = "This is a very long treatment description that exceeds limit",
      informal = "Another treatment description that is also quite lengthy here"
    )
  )

  design <- llmsim::create_design(
    prompt = "Rate {{item}} with {{treatment}}.",
    items = "single item",
    factors = named_factors,
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        max_text_length = 20,
        response_schema = response_schema
      )
    }
  )

  # Treatment levels should be the vector names, not auto-generated IDs
  expect_setequal(result$data$treatment, c("formal", "informal"))

  # Mapping should record the name-to-text mapping
  map <- result$metadata$factor_mappings$treatment
  expect_equal(map$id, c("formal", "informal"))
  expect_true(all(nchar(map$level) > 20))
})

test_that("llm_simulation validates max_text_length", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("a", "b"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  # Negative, non-numeric, and non-integer values are rejected.
  # Validation fires before any LLM call, so no mock is needed.
  expect_error(
    llmsim::llm_simulation(design, iterations = 1, max_text_length = -1),
    "max_text_length"
  )
  expect_error(
    llmsim::llm_simulation(design, iterations = 1, max_text_length = "foo"),
    "max_text_length"
  )
  expect_error(
    llmsim::llm_simulation(design, iterations = 1, max_text_length = 2.5),
    "max_text_length"
  )
})

test_that("._check_dots warns on near-miss argument typos", {
  known <- c("design", "iterations", "provider", "host_url", "response_schema",
             "seeds", "checkpoint_dir", "checkpoint_interval", "cleanup_on_success",
             "max_retries", "backoff_base", "backoff_max", "max_text_length",
             "verbose", "show_errors", "ellmer_params", "delay")

  # One-edit typos of real params should warn and suggest the right name
  expect_warning(
    llmsim:::._check_dots(list(iteratons = 5), known),
    "iterations"
  )
  expect_warning(
    llmsim:::._check_dots(list(providr = "ollama"), known),
    "provider"
  )

  # A legitimate provider option (far from any param) must NOT warn
  expect_warning(llmsim:::._check_dots(list(api_key = "x"), known), regexp = NA)

  # Positional (unnamed) dots pass through silently
  expect_warning(llmsim:::._check_dots(list(1, 2), known), regexp = NA)
})

test_that("checkpoint contains call_args for resume", {
  ckpt_dir <- tempfile("sim_ckpt")

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("a", "b"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 2L), list(
      duration_ms = 30, tokens_in = 10L, tokens_out = 3L,
      cost_usd = 0.0001, failure_reason = NA
    )),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design              = design,
        iterations = 1,
        provider            = "ollama",
        host_url            = "http://localhost:11434",
        checkpoint_dir      = ckpt_dir,
        checkpoint_interval = 1,
        cleanup_on_success  = FALSE,
        response_schema     = response_schema
      )
    }
  )

  on.exit(unlink(ckpt_dir, recursive = TRUE), add = TRUE)

  expect_true(file.exists(file.path(ckpt_dir, "checkpoint.rds")))

  ckpt <- readRDS(file.path(ckpt_dir, "checkpoint.rds"))

  # Resume-relevant fields present
  expect_false(is.null(ckpt$call_args))
  expect_false(is.null(ckpt$call_args_hash))
  expect_false(is.null(ckpt$seed_array))
  expect_false(is.null(ckpt$results))

  # Call args contain keys needed for resume validation
  expect_true("models" %in% names(ckpt$call_args))
  expect_equal(ckpt$call_args$models, "m1")
  expect_true("items" %in% names(ckpt$call_args))
  expect_true("iterations" %in% names(ckpt$call_args))

  # seed_idx points past end (run completed)
  expect_equal(ckpt$seed_idx, nrow(ckpt$results) + 1)
})

test_that("input validation errors propagate from llm_simulation", {
  # Reserved key clash
  expect_error(
    llmsim::create_design(
      prompt = "Rate {{item}}.",
      items = "x",
      factors = list(item = "override"),
      models = "m1",
      system_prompt = "Rate."
    ),
    "conflict with reserved"
  )

  # Undefined placeholder
  expect_error(
    llmsim::create_design(
      prompt = "Rate {{item}} with {{undefined_factor}}.",
      items = "x",
      factors = list(),
      models = "m1",
      system_prompt = "Rate."
    ),
    "not defined in factors"
  )
})

test_that("sim_result $ accessor works for columns and internals", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("p", "q"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  expect_equal(result$data, result[["data"]])
  expect_equal(result$metadata, result[["metadata"]])
  expect_type(result$rating, "integer")
  expect_equal(length(result$rating), nrow(result$data))
})

# --- cleanup_on_success ---

test_that("cleanup_on_success = TRUE deletes checkpoint directory", {
  ckpt_dir <- tempfile("sim_ckpt_clean")

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("a", "b"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design              = design,
        iterations = 1,
        provider            = "ollama",
        host_url            = "http://localhost:11434",
        checkpoint_dir      = ckpt_dir,
        checkpoint_interval = 1,
        cleanup_on_success  = TRUE,
        response_schema     = response_schema
      )
    }
  )

  expect_false(dir.exists(ckpt_dir))
})

# --- vector system_prompt ---

test_that("vector system_prompt is crossed correctly", {
  items <- c("x", "y")
  models <- "m1"
  sys_prompts <- c("You are a rater.", "You are a critic.")

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = items,
    factors = list(),
    models = models,
    system_prompt = sys_prompts
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 4L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  # 2 items * 1 model * 1 iter * 2 system_prompts = 4
  expect_equal(nrow(result$data), 4)
  expect_true(all(unique(result$data$system_prompt) == sys_prompts))
})

# --- model name with / ---

test_that("model name with '/' is accepted and stored as-is", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = "x",
    factors = list(),
    models = "vertex/gemini-1.5",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  # Model column preserves the full name with "/"
  expect_equal(unique(result$data$model), "vertex/gemini-1.5")
})

# --- item_id type ---

test_that("item_id is integer in results", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("alpha", "beta", "gamma"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  expect_type(result$data$item_id, "integer")
  expect_true(all(result$data$item_id %in% 1:3))
})

# --- temperature column ---

test_that("temperature column reflects ellmer_params value", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = "x",
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 2,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema,
        ellmer_params   = list(temperature = 0.9)
      )
    }
  )

  expect_true("temperature" %in% names(result$data))
  expect_true(all(result$data$temperature == 0.9))
})

test_that("temperature column is NA when not set in ellmer_params", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = "x",
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 2,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  expect_true("temperature" %in% names(result$data))
  expect_true(all(is.na(result$data$temperature)))
})

# --- condition_id column ---

test_that("condition_id exists and maps to condition grid", {
  items <- c("a", "b")
  models <- c("m1", "m2")
  factors <- list(style = c("formal", "informal"))

  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = items,
    factors = factors,
    models = models,
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        response_schema = response_schema
      )
    }
  )

  expect_true("condition_id" %in% names(result$data))
  n_conditions <- nrow(result$metadata$condition_grid)
  expect_true(all(result$data$condition_id %in% seq_len(n_conditions)))
})

# --- number_of_retries column ---

test_that("number_of_retries reflects retry count", {
  call_counter <- 0

  mock_dispatch_with_retry <- function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    # First call fails with a retryable error, second succeeds
    if (call_counter == 1) {
      list(
        parsed = NULL,
        metadata = list(
          duration_ms = NA,
          tokens_in = NA,
          tokens_out = NA,
          cost_usd = NA,
          failure_reason = "rate limit exceeded",
          number_of_retries = 0
        )
      )
    } else {
      list(
        parsed = list(rating = 4L),
        metadata = list(
          duration_ms = 30,
          tokens_in = 15L,
          tokens_out = 5L,
          cost_usd = 0.0002,
          failure_reason = NA,
          number_of_retries = 1
        )
      )
    }
  }

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = "x",
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_with_retry,
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        max_retries     = 3,
        backoff_base    = 0.01,
        response_schema = response_schema
      )
    }
  )

  expect_true("number_of_retries" %in% names(result$data))
  # At least one row should have retries > 0
  expect_true(any(result$data$number_of_retries > 0))
})

# The real ._dispatch_with_retry() must compute number_of_retries itself.
# The mock below deliberately omits number_of_retries from its metadata, so
# the column can only appear if the real retry logic wrote it.
test_that("real retry path sets number_of_retries for first-attempt failures", {
  call_counter <- 0

  mock_dispatch_flaky <- function(chat_handle, prompt, response_schema) {
    call_counter <<- call_counter + 1
    # First call fails with a retryable error, second succeeds
    if (call_counter == 1) {
      list(
        parsed = NULL,
        metadata = list(
          duration_ms = NA,
          tokens_in = NA,
          tokens_out = NA,
          cost_usd = NA,
          failure_reason = "rate limit exceeded"
        )
      )
    } else {
      list(
        parsed = list(rating = 4L),
        metadata = list(
          duration_ms = 30,
          tokens_in = 15L,
          tokens_out = 5L,
          cost_usd = 0.0002,
          failure_reason = NA
        )
      )
    }
  }

  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = "x",
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  result <- run_with_mock(
    mock_dispatch_flaky,
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design          = design,
        iterations = 1,
        provider        = "ollama",
        host_url        = "http://localhost:11434",
        max_retries     = 2,
        backoff_base    = 0,
        backoff_max     = 0,
        response_schema = response_schema
      )
    }
  )

  # The call failed once, then succeeded on retry attempt 1: the real
  # ._dispatch_with_retry() must have written number_of_retries = 1
  expect_true("number_of_retries" %in% names(result$data))
  expect_equal(result$data$number_of_retries, 1)
})

# --- checkpoint resume hash validation ---

test_that("checkpoint resume errors on mismatched call_args", {
  ckpt_dir <- tempfile("sim_ckpt_resume")

  design1 <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("a", "b"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  # First run: create checkpoint
  run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        verbose = FALSE,
        design              = design1,
        iterations = 1,
        provider            = "ollama",
        host_url            = "http://localhost:11434",
        checkpoint_dir      = ckpt_dir,
        checkpoint_interval = 1,
        cleanup_on_success  = FALSE,
        backoff_base        = 0.01,
        response_schema     = response_schema
      )
    }
  )

  expect_true(file.exists(file.path(ckpt_dir, "checkpoint.rds")))

  # Second run: changed items -> hash mismatch
  design2 <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("x", "y", "z"),  # changed
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  expect_error(
    run_with_mock(
      mock_dispatch_always_ok(list(rating = 3L)),
      {
        llmsim::llm_simulation(
        verbose = FALSE,
          design              = design2,
          iterations = 1,
          provider            = "ollama",
          host_url            = "http://localhost:11434",
          checkpoint_dir      = ckpt_dir,
          checkpoint_interval = 1,
          cleanup_on_success  = FALSE,
          response_schema     = response_schema
        )
      }
    ),
    "call.*argument"
  )

  on.exit(unlink(ckpt_dir, recursive = TRUE), add = TRUE)
})

# --- create_design tests ---

test_that("create_design returns sim_design object", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}} in a {{style}} style.",
    items = c("a", "b", "c"),
    factors = list(style = c("formal", "informal")),
    models = c("m1", "m2"),
    system_prompt = "You are a rater."
  )

  expect_s3_class(design, "sim_design")
  expect_named(design, c("design", "metadata"))
  expect_equal(length(design$metadata$items), 3)
  expect_equal(length(design$metadata$models), 2)
  expect_equal(nrow(design$design), 12)  # 3 items * 2 styles * 2 models
})

test_that("create_design validates input", {
  # Validation happens inside create_design via _build_simulation_design
  expect_error(
    llmsim::create_design(
      prompt = "Rate {{item}} {{missing}}.",
      items = "x",
      factors = list(),
      models = "m1",
      system_prompt = "Rate."
    ),
    "not defined in factors"
  )
})

test_that("llm_simulation requires sim_design object", {
  expect_error(
    llmsim::llm_simulation(
      verbose = FALSE,
      design = "not a design",
      iterations = 1
    ),
    "sim_design"
  )
})

test_that("host_url defaults to NULL and is resolved per provider", {
  # ollama/lmstudio: NULL resolves to the standard localhost endpoint
  design_local <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "llama3",
    system_prompt = "Rate."
  )

  res_ollama <- run_with_mock(mock_dispatch_always_ok(list(rating = 4L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design_local,
      iterations = 1,
      provider = "ollama",
      response_schema = response_schema
    )
  })
  expect_equal(res_ollama$metadata$call_args$host_url, "http://localhost:11434")

  # commercial providers: NULL stays NULL so ellmer uses its built-in endpoint
  design_cloud <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "gpt-4o",
    system_prompt = "Rate."
  )

  res_openai <- run_with_mock(mock_dispatch_always_ok(list(rating = 4L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design_cloud,
      iterations = 1,
      provider = "openai",
      response_schema = response_schema
    )
  })
  expect_null(res_openai$metadata$call_args$host_url)
})

test_that("openai_compatible without host_url raises a clear error", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  expect_error(
    run_with_mock(mock_dispatch_always_ok(list(rating = 4L)), {
      llmsim::llm_simulation(
        verbose = FALSE,
        design = design,
        iterations = 1,
        provider = "openai_compatible",
        response_schema = response_schema
      )
    }),
    "host_url is required"
  )
})

test_that("print.sim_result reports the true condition count and row count (2.1)", {
  # 2 items x 1 model x 2 iterations -> 4 rows but only 2 conditions.
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A", "B"),
    factors = list(),
    models = "m1",
    system_prompt = "Rate."
  )

  res <- run_with_mock(mock_dispatch_always_ok(list(rating = 4L)), {
    llmsim::llm_simulation(
      verbose = FALSE,
      design = design,
      iterations = 2,
      provider = "ollama",
      host_url = "http://localhost:11434",
      response_schema = response_schema
    )
  })
  expect_equal(nrow(res$data), 4)
  expect_equal(length(unique(res$data$condition_id)), 2)

  out <- capture.output(print(res))
  txt <- paste(out, collapse = "\n")
  expect_true(grepl("Number of conditions: 2", txt, fixed = TRUE))
  expect_true(grepl("Rows:       4", txt, fixed = TRUE))
  # The old buggy output (row count under the conditions label) is gone.
  expect_false(grepl("Number of conditions: 4", txt, fixed = TRUE))
})

## B6 regression: run-control arguments are validated at entry

test_that("llm_simulation validates run-control arguments at entry (B6)", {
  design <- llmsim::create_design(
    prompt = "Rate {{item}}.",
    items = c("A"),
    factors = list(),
    models = "m1",
    system_prompt = "p"
  )
  base <- list(
    design = design, verbose = FALSE, iterations = 1,
    provider = "ollama", host_url = "http://localhost:11434",
    response_schema = response_schema
  )

  # checkpoint_interval = NULL previously failed mid-run (with
  # checkpoint_dir set) or was silently accepted
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(checkpoint_dir = tempdir(),
                         checkpoint_interval = NULL))),
    "checkpoint_interval"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(checkpoint_interval = 0))),
    "checkpoint_interval"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(max_retries = -1))),
    "max_retries"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(max_retries = "3"))),
    "max_retries"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(backoff_base = -5))),
    "backoff_base"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(backoff_max = "10"))),
    "backoff_max"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(cleanup_on_success = "yes"))),
    "cleanup_on_success"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(verbose = "yes"))),
    "verbose"
  )
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(show_errors = "yes"))),
    "show_errors"
  )
  # track_energy = "bogus" previously fell back to "auto" silently
  expect_error(
    do.call(llmsim::llm_simulation,
            c(base, list(track_energy = "bogus"))),
    "track_energy"
  )
})
