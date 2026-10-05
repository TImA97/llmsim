# Shared mock fixtures for LLM dispatch tests

# Disable real codecarbon/reticulate energy tracking during tests so the suite
# does not spin up a Python interpreter / CarbonTracker (slow + flaky).
Sys.setenv(LLMSIM_DISABLE_ENERGY = "true")

mock_dispatch_success <- function() {
  list(
    parsed = list(rating = 5L),
    metadata = list(
      duration_ms = 100,
      tokens_in = 10L,
      tokens_out = 5L,
      cost_usd = 0.001,
      failure_reason = NULL
    )
  )
}

mock_dispatch_error <- function() {
  list(
    parsed = NULL,
    metadata = list(
      duration_ms = NA,
      tokens_in = NA,
      tokens_out = NA,
      cost_usd = NA,
      failure_reason = "mock error"
    )
  )
}

mock_chat_handle <- function(success = TRUE) {
  handle <- new.env(parent = emptyenv())

  if (success) {
    handle$chat_structured <- function(prompt, type, echo = "none") {
      list(rating = 5L)
    }
    handle$get_tokens <- function() {
      data.frame(input = 10L, output = 5L, cost = 0.001)
    }
  } else {
    handle$chat_structured <- function(prompt, type, echo = "none") {
      stop("mock LLM error")
    }
    handle$get_tokens <- function() {
      data.frame(input = NA, output = NA, cost = NA)
    }
  }

  handle
}

# Mock handle that always succeeds (for testing no-retry path)
mock_chat_handle_success <- function() {
  handle <- new.env(parent = emptyenv())
  handle$chat_structured <- function(prompt, type, echo = "none") {
    list(rating = 5L)
  }
  handle$get_tokens <- function() {
    data.frame(input = 10L, output = 5L, cost = 0.001)
  }
  handle
}

# Mock handle that fails N times then succeeds
mock_chat_handle_retry_succeeds <- function(failures = 2) {
  call_idx <- 0L
  handle <- new.env(parent = emptyenv())
  handle$chat_structured <- function(prompt, type, echo = "none") {
    call_idx <<- call_idx + 1L
    if (call_idx <= failures) {
      stop("Rate limit exceeded")
    }
    list(rating = 5L)
  }
  handle$get_tokens <- function() {
    data.frame(input = 10L, output = 5L, cost = 0.001)
  }
  handle
}

# Mock handle that always fails with a non-retryable error
mock_chat_handle_non_retryable <- function() {
  handle <- new.env(parent = emptyenv())
  handle$chat_structured <- function(prompt, type, echo = "none") {
    stop("invalid model: unknown/xyz")
  }
  handle$get_tokens <- function() {
    data.frame(input = NA, output = NA, cost = NA)
  }
  handle
}

# Mock handle that always fails with a retryable error
mock_chat_handle_always_timeout <- function() {
  call_count <- 0L
  handle <- new.env(parent = emptyenv())
  handle$chat_structured <- function(prompt, type, echo = "none") {
    call_count <<- call_count + 1L
    stop("timeout")
  }
  handle$get_tokens <- function() {
    data.frame(input = NA, output = NA, cost = NA)
  }
  handle$get_call_count <- function() call_count
  handle
}
