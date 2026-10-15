#' Create an ellmer chat handle for a provider + model combination
#'
#' Uses `ellmer::chat()` as the generic interface. The `host_url` is passed
#' as `base_url` to the provider function via `...`. The seed is always
#' set by llmsim via `ellmer::params()`; a `temperature` supplied through
#' `ellmer_params` is respected.
#'
#' Provider `"lmstudio"` is mapped to `ellmer::chat_openai_compatible()` and
#' the `host_url` is ensured to end with `/v1`.
#'
#' For custom servers that expose an OpenAI-compatible API
#' (i.e., `/v1/chat/completions`), set `provider = "openai_compatible"` and
#' point `host_url` to the server base URL. This works with vLLM, SGLang,
#' LM Studio, and any OpenAI proxy.
#'
#' @param provider Character scalar identifying the LLM backend, e.g.
#'   `"ollama"`, `"openai"`, `"anthropic"`, `"lmstudio"`, or
#'   `"openai_compatible"` for any custom OpenAI-compatible server.
#' @param model Character scalar model name. If it contains a `/`, it is
#'   treated as a complete `"provider/model"` string and the `provider`
#'   argument is ignored.
#' @param host_url Character scalar endpoint URL, or `NULL` to use the
#'   provider's built-in endpoint. When non-NULL, passed as `base_url`
#'   to the underlying provider function.
#' @param system_prompt Character vector of system instructions.
#' @param seed Numeric scalar for reproducible sampling.
#'
#' @return An ellmer Chat R6 object ready to receive prompts.
#'
#' @keywords internal
._create_chat_handle <- function(provider, model, host_url, system_prompt, seed,
                                 ellmer_params = NULL, ...) {
  # Map lmstudio provider to openai_compatible (ellmer's chat_openai_compatible)
  # and ensure host_url ends with /v1
  ellmer_provider <- provider
  host_url_resolved <- host_url

  if (provider == "lmstudio") {
    ellmer_provider <- "openai_compatible"
    if (is.null(host_url_resolved)) {
      stop("host_url is required when provider is 'lmstudio'.\n",
           "Pass the base URL of your LM Studio server, e.g.\n",
           "  host_url = 'http://localhost:1234'.", call. = FALSE)
    }
    if (!endsWith(host_url_resolved, "/v1")) {
      host_url_resolved <- paste0(host_url_resolved, "/v1")
    }
  }

  if (provider == "openai_compatible" && is.null(host_url_resolved)) {
    stop("host_url is required when provider is 'openai_compatible'.\n",
         "Pass the base URL of your OpenAI-compatible server, e.g.\n",
         "  host_url = 'http://localhost:1234/v1'.", call. = FALSE)
  }

  # If model already contains "/", treat it as a full "provider/model" name
  if (grepl("/", model, fixed = TRUE)) {
    chat_name <- model
  } else {
    chat_name <- paste0(ellmer_provider, "/", model)
  }

  # Merge ellmer_params with the per-call seed (seed always wins; a
  # temperature supplied through ellmer_params is respected)
  if (is.null(ellmer_params)) {
    all_params <- list(seed = seed)
  } else {
    ellmer_params$seed <- NULL
    all_params <- c(list(seed = seed), ellmer_params)
  }
  # Only forward base_url when set; otherwise let ellmer use the
  # provider's built-in endpoint (e.g. commercial APIs).
  if (is.null(host_url_resolved)) {
    ellmer::chat(
      chat_name,
      system_prompt = system_prompt,
      params = do.call(ellmer::params, all_params),
      ...
    )
  } else {
    ellmer::chat(
      chat_name,
      system_prompt = system_prompt,
      params = do.call(ellmer::params, all_params),
      base_url = host_url_resolved,
      ...
    )
  }
}

#' Dispatch a prompt to an LLM and return a standardized result
#'
#' Calls `chat_structured()` on the given chat handle and wraps the
#' response in a uniform list structure. The `parsed` element contains
#' whatever `chat_structured` returns for the given schema - a scalar,
#' named vector, or list depending on the user-supplied `response_schema`.
#' Token usage and cost are captured from the chat handle after a
#' successful call.
#'
#' @param chat_handle An ellmer chat object.
#' @param prompt A single character string prompt.
#' @param response_schema An ellmer `type_object` defining the expected
#'   response structure.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{parsed}{The parsed LLM response. Structure depends on
#'       `response_schema` - could be a scalar, named vector, or list.}
#'     \item{metadata}{A list with `duration_ms`, `tokens_in`,
#'       `tokens_out`, `cost_usd`, and `failure_reason`. Token/cost values are `NA`
#'       for local providers that do not report usage.}
#'   }
#'
#' @keywords internal
._dispatch_llm <- function(chat_handle, prompt, response_schema) {
  tryCatch({
    start_time <- Sys.time()
    output <- chat_handle$chat_structured(
      prompt,
      type = response_schema,
      echo = "none"
    )
    end_time <- Sys.time()

    tokens_df <- chat_handle$get_tokens()
    # A provider response without a tracked assistant turn yields a 0-row
    # usage table. Without this guard the data.frame construction below
    # fails and a successful call would be mis-recorded as a failure.
    if (nrow(tokens_df) == 0) {
      tokens_in  <- NA_integer_
      tokens_out <- NA_integer_
      cost_usd   <- NA_real_
    } else {
      last_row <- tokens_df[nrow(tokens_df), ]
      tokens_in  <- as.integer(last_row$input)
      tokens_out <- as.integer(last_row$output)
      cost_usd   <- as.numeric(last_row$cost)
    }

    list(
      parsed = output,
      metadata = list(
        duration_ms   = as.numeric(difftime(end_time, start_time, units = "secs")) * 1000,
        tokens_in     = tokens_in,
        tokens_out    = tokens_out,
        cost_usd      = cost_usd,
        failure_reason = NA
      )
    )
  }, error = function(e) {
    list(
      parsed   = NULL,
      metadata = list(
        duration_ms   = NA,
        tokens_in     = NA,
        tokens_out    = NA,
        cost_usd      = NA,
        failure_reason = conditionMessage(e)
      )
    )
  })
}


# ------------------------------------------------------------------
# Retry helpers
# ------------------------------------------------------------------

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

#' Compute exponential backoff delay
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
                                  max_retries = 3, backoff_base = 30,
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
