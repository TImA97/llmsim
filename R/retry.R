#' Classify whether an error message indicates a retryable failure
#'
#' Retryable: rate limits, timeouts, transient network errors, server errors.
#' Non-retryable: auth failures, invalid model, validation errors, client-side bugs.
#'
#' @param error_msg Character scalar error message.
#'
#' @return Logical scalar.
#'
#' @keywords internal
._is_retryable_error <- function(error_msg) {
  msg <- tolower(error_msg)

  retryable_patterns <- c(
    "rate limit", "rate_limit", "too many requests",
    "timeout", "timed out",
    "temporary failure", "try again",
    "5[0-9]{2} error", "server error", "internal server",
    "connection", "network", "refused", "unreachable",
    "etokenlimit", "content_too_long",
    "llm_api_error", "EOF", "end of file"
  )

  any(vapply(retryable_patterns, function(p) grepl(p, msg, ignore.case = TRUE), logical(1)))
}

#' Compute exponential backoff delay with jitter
#'
#' @param attempt Integer retry attempt (1-based).
#' @param base_delay Numeric base delay in seconds.
#' @param max_delay Numeric cap on maximum delay in seconds.
#'
#' @return Numeric scalar delay in seconds.
#'
#' @keywords internal
._compute_backoff_delay <- function(attempt, base_delay, max_delay) {
  checkmate::assertInt(attempt, lower = 1)
  delay <- base_delay * (2 ^ (attempt - 1))
  min(delay, max_delay)
}

#' Dispatch an LLM call with retry logic
#'
#' Wraps `._dispatch_llm()` in a retry loop. Only retryable errors
#' (transient, rate-limit, timeout) are retried. Non-retryable errors
#' fail immediately.
#'
#' @inheritParams ._dispatch_llm
#' @param max_retries Integer max number of retries per call.
#' @param backoff_base Numeric base delay in seconds for exponential backoff.
#' @param backoff_max Numeric cap on max backoff delay in seconds.
#'
#' @return Same as `._dispatch_llm()`.
#'
#' @keywords internal
._dispatch_with_retry <- function(chat_handle, prompt, response_schema,
                                  max_retries = 3, backoff_base = 1,
                                  backoff_max = 60) {
  result <- ._dispatch_llm(chat_handle, prompt, response_schema)

  if (!is.null(result$parsed) || is.na(result$metadata$failure_reason)) {
    result$metadata$number_of_retries <- 0
    return(result)
  }

  if (max_retries <= 0) {
    result$metadata$number_of_retries <- 0
    return(result)
  }

  if (!._is_retryable_error(result$metadata$failure_reason)) {
    result$metadata$number_of_retries <- 0
    return(result)
  }

  for (attempt in seq_len(max_retries)) {
    delay <- ._compute_backoff_delay(attempt, backoff_base, backoff_max)
    message(sprintf("Retry %d/%d after %.1fs: %s",
                    attempt, max_retries, delay,
                    substr(result$metadata$failure_reason, 1, 80)))
    Sys.sleep(delay)

    result <- ._dispatch_llm(chat_handle, prompt, response_schema)

    if (!is.null(result$parsed) || is.na(result$metadata$failure_reason)) {
      result$metadata$number_of_retries <- attempt
      return(result)
    }

    if (!._is_retryable_error(result$metadata$failure_reason)) {
      result$metadata$number_of_retries <- attempt
      return(result)
    }
  }

  result$metadata$number_of_retries <- max_retries
  return(result)
}
