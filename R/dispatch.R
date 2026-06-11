#' Create an ellmer chat handle for a provider + model combination
#'
#' Uses `ellmer::chat()` as the generic interface. The `host_url` is passed
#' as `base_url` to the provider function via `...`. Seed and temperature
#' are set through `ellmer::params()`.
#'
#' @param provider Character scalar identifying the LLM backend, e.g.
#'   `"ollama"`, `"openai"`, `"anthropic"`, `"lmstudio"`.
#' @param model Character scalar model name. If it contains a `/`, it is
#'   treated as a complete `"provider/model"` string and the `provider`
#'   argument is ignored.
#' @param host_url Character scalar endpoint URL. Passed as `base_url`
#'   to the underlying provider function.
#' @param system_prompt Character vector of system instructions.
#' @param seed Numeric scalar for reproducible sampling.
#' @param temperature Numeric scalar in `[0, 2]`.
#'
#' @return An ellmer Chat R6 object ready to receive prompts.
#'
#' @keywords internal
._create_chat_handle <- function(provider, model, host_url, system_prompt, seed,
                                 temperature = 1) {
  # If model already contains "/", treat it as a full "provider/model" name
  if (grepl("/", model, fixed = TRUE)) {
    chat_name <- model
  } else {
    chat_name <- paste0(provider, "/", model)
  }

  ellmer::chat(
    chat_name,
    system_prompt = system_prompt,
    params = ellmer::params(seed = seed, temperature = temperature),
    base_url = host_url
  )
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
#'     \item{raw}{The raw response from the LLM.}
#'     \item{metadata}{A list with `duration_ms`, `tokens_in`,
#'       `tokens_out`, and `cost_usd`. Token/cost values are `NA`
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
    last_row <- tokens_df[nrow(tokens_df), ]

    list(
      parsed = output,
      raw    = output,
      metadata = list(
        duration_ms   = as.numeric(difftime(end_time, start_time, units = "secs")) * 1000,
        tokens_in     = as.integer(last_row$input),
        tokens_out    = as.integer(last_row$output),
        cost_usd      = as.numeric(last_row$cost),
        failure_reason = NULL
      )
    )
  }, error = function(e) {
    list(
      parsed   = NULL,
      raw      = conditionMessage(e),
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
