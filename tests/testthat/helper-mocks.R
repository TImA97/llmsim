# Shared mock fixtures for LLM dispatch tests

mock_dispatch_success <- function() {
  list(
    parsed = list(rating = 5L),
    raw = "mock response",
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
    raw = "mock error",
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
