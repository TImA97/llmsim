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
                              temperature, ...) {
  # ellmer chat handles are functions that take messages and return a response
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

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 4L)),
    {
      llmsim::llm_simulation(
        prompt       = prompt,
        items        = items,
        factors      = factors,
        models       = models,
        system_prompt = "You are a rater.",
        provider    = "ollama",
        host_url    = "http://localhost:11434",
        n_iter      = 2,
        temperature = 0.7,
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

  result <- run_with_mock(mock_dispatch, {
    llmsim::llm_simulation(
      prompt        = "Rate {{item}}.",
      items         = c("x", "y"),
      factors       = list(),
      models        = "m1",
      system_prompt = "Rate items.",
      provider      = "ollama",
      host_url      = "http://localhost:11434",
      n_iter        = 2,
      temperature   = 0.7,
      response_schema = response_schema
    )
  })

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

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        prompt        = "Rate {{item}} with {{treatment}}.",
        items         = "single item",
        factors       = long_factors,
        models        = "m1",
        system_prompt = "Rate.",
        provider      = "ollama",
        host_url      = "http://localhost:11434",
        n_iter        = 1,
        temperature   = 0.5,
        max_text_length = 20,
        response_schema = response_schema
      )
    }
  )

  # Treatment levels should be short IDs, not the original long text
  expect_true(all(nchar(as.character(result$data$treatment)) <= 20))
  expect_true(all(grepl("fa_treatment_", result$data$treatment, fixed = TRUE)))

  # Mapping should be stored in metadata
  expect_true("factor_mappings" %in% names(result$metadata))
  expect_true("treatment" %in% names(result$metadata$factor_mappings))
})

test_that("checkpoint contains call_args for resume", {
  ckpt_dir <- tempfile("sim_ckpt")

  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 2L), list(
      duration_ms = 30, tokens_in = 10L, tokens_out = 3L,
      cost_usd = 0.0001, failure_reason = NA
    )),
    {
      llmsim::llm_simulation(
        prompt             = "Rate {{item}}.",
        items              = c("a", "b"),
        factors            = list(),
        models             = "m1",
        system_prompt      = "Rate.",
        provider           = "ollama",
        host_url           = "http://localhost:11434",
        n_iter             = 1,
        temperature        = 0.5,
        checkpoint_dir     = ckpt_dir,
        checkpoint_interval = 1,
        cleanup_on_success = FALSE,
        response_schema = response_schema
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
  expect_true("n_iter" %in% names(ckpt$call_args))

  # seed_idx points past end (run completed)
  expect_equal(ckpt$seed_idx, nrow(ckpt$results) + 1)
})

test_that("input validation errors propagate from llm_simulation", {
  # Reserved key clash
  expect_error(
    llmsim::llm_simulation(
      prompt        = "Rate {{item}}.",
      items         = "x",
      factors       = list(item = "override"),
      models        = "m1",
      system_prompt = "Rate.",
      provider      = "ollama",
      host_url      = "http://localhost:11434",
      response_schema = response_schema
    ),
    "conflict with reserved"
  )

  # Undefined placeholder
  expect_error(
    llmsim::llm_simulation(
      prompt        = "Rate {{item}} with {{undefined_factor}}.",
      items         = "x",
      factors       = list(),
      models        = "m1",
      system_prompt = "Rate.",
      provider      = "ollama",
      host_url      = "http://localhost:11434",
      response_schema = response_schema
    ),
    "not defined in factors"
  )
})

test_that("sim_result $ accessor works for columns and internals", {
  result <- run_with_mock(
    mock_dispatch_always_ok(list(rating = 3L)),
    {
      llmsim::llm_simulation(
        prompt        = "Rate {{item}}.",
        items         = c("p", "q"),
        factors       = list(),
        models        = "m1",
        system_prompt = "Rate.",
        provider      = "ollama",
        host_url      = "http://localhost:11434",
        n_iter        = 1,
        temperature   = 0.5,
        response_schema = response_schema
      )
    }
  )

  expect_equal(result$data, result[["data"]])
  expect_equal(result$metadata, result[["metadata"]])
  expect_type(result$rating, "integer")
  expect_equal(length(result$rating), nrow(result$data))
})
