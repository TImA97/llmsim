#' Run an LLM simulation study
#'
#' Accept a prompt template, a vector of items to rate, and a list of experimental
#' factors. The function crosses all factor levels to produce a condition grid,
#' then iterates over every model x condition x item x iteration combination,
#' calling the LLM backend and collecting structured ratings.
#'
#' @param prompt A character string specifying the prompt structure, a
#'   character vector (concatenated into one string), or a path to a
#'   `.md` / `.txt` file containing the prompt. Placeholders use double
#'   braces, e.g. `{{item}}`, `{{scale}}`, `{{example}}`. The `{{item}}`
#'   placeholder is reserved and is automatically filled from the
#'   `items` argument.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `{{item}}` in the prompt during the simulation loop.
#' @param factors Named list where each name becomes a placeholder and each
#'   value is a character vector of levels. The package crosses all factor
#'   levels to produce the condition grid. Example:
#'   `list(example = c("x1,x2", ""))`.
#' @param models Character vector of model names to evaluate. Each model
#'   is looked up against the provider backend. If a model name contains
#'   a `/`, it is treated as a complete `"provider/model"` string and the
#'   `provider` argument is ignored for that model.
#' @param provider Character scalar identifying the LLM backend, e.g.
#'   `"ollama"`, `"openai"`, `"anthropic"`, or `"lmstudio"`.
#' @param host_url Character scalar specifying the endpoint URL for the
#'   provider. For `"ollama"` this is typically `"http://localhost:11434"`;
#'   for `"lmstudio"` the local server URL; for cloud providers the base
#'   API URL (usually the default).
#' @param system_prompt Character vector of one or more system prompts to
#'   send to the LLM backend. Each system prompt is crossed with the other
#'   factors in the design matrix.
#' @param n_iter Integer >= 1. Number of iterations per condition x item
#'   combination. Increasing `n_iter` allows estimating convergence and
#'   reducing variance across runs.
#' @param response_schema An ellmer `type_object` that defines the expected
#'   structure of the LLM response. For example,
#'   `type_object(rating = type_integer("Rating"))` instructs the LLM to
#'   return a single integer rating. If `NULL`, defaults to
#'   `type_object(rating = type_integer("Rating"))`.
#' @param temperature Numeric scalar in `[0, 2]`. Controls the
#'   randomness of model outputs. Default `1`.
#' @param seeds Optional numeric vector of pre-generated seeds, one per
#'   LLM call. The required length is
#'   `nrow(conditions) * length(items) * n_iter`.
#'   If `NULL`, seeds are drawn uniformly from `1:1e9` without replacement.
#'   The full seed array is stored in the results metadata for reproducibility.
#'
#' @return A `sim_result` S3 object containing:
#'   \describe{
#'     \item{data}{A data frame with one row per LLM rating, including
#'       columns for model, condition, item, iteration, rating, seed,
#'       and metadata (raw response, timing, token usage).}
#'     \item{metadata}{A list with the full call arguments, condition grid,
#'       seeds, timing, and environment info.}
#'   }
#'
#' @section Prompt Templates:
#' Prompt templates use `{{placeholder}}` syntax. The reserved placeholder
#' `{{item}}` is filled from the `items` argument. All other placeholders
#' must have a matching entry in `factors`.
#'
#' @examples
#' \dontrun{
#'   # Minimal example with two models, one factor, three items
#'   llm_simulation(
#'     prompt = "Rate the following on a 0-100 scale: {{item}}",
#'     items  = c("happy day", "dark cloud", "bright smile"),
#'     factors = list(example = c("x1,x2", "")),
#'     models  = c("llama3", "mistral"),
#'     provider = "ollama",
#'     host_url = "http://localhost:11434",
#'     system_prompt = "You are a helpful assistant.",
#'     n_iter   = 3
#'   )
#' }
#'
#' @export
llm_simulation <- function(prompt,
                           items,
                           factors,
                           models,
                           provider = "ollama",
                           host_url = "http://localhost:11434",
                           system_prompt,
                           response_schema = NULL,
                           n_iter = 1,
                           temperature = 1,
                           seeds = NULL)
{
  # Resolve prompt template (file path or inline string) — single call
  template <- ._resolve_prompt(prompt)

  # --- input validation ---
  ._validate_simulation_inputs(template, items, factors, models, provider,
                               host_url, system_prompt, n_iter, temperature)

  # Default to single-integer rating schema if user does not supply one
  if (is.null(response_schema)) {
    response_schema <- ellmer::type_object(
      rating = ellmer::type_integer("Rating")
    )
  }

  # Generate design grid of simulation
  conditions <- ._build_condition_grid(models, system_prompt, factors, temperature)

  # Calculate total calls and generate seeds
  total_calls <- nrow(conditions) * length(items) * n_iter
  all_seeds <- ._generate_seeds(total_calls, seeds)
  seed_idx <- 1

  # Initialize results storage
  results <- vector("list", total_calls)

  # Iterate over conditions, items, and iterations
  for (i in seq_len(nrow(conditions))) {
    condition <- conditions[i, ]

    for (j in seq_along(items)) {
      filled_prompt <- ._fill_placeholders(template, items[j], condition)

      for (k in seq_len(n_iter)) {
        chat_handle <- ._create_chat_handle(
          provider = provider,
          model    = condition$model,
          host_url = host_url,
          system_prompt = condition$system_prompt,
          seed = all_seeds[seed_idx],
          temperature = condition$temperature
        )

        llm_result <- ._dispatch_llm(chat_handle, filled_prompt, response_schema)

        # Base metadata row
        base_row <- data.frame(
          model         = condition$model,
          system_prompt = condition$system_prompt,
          item          = items[j],
          iteration     = k,
          raw_response  = llm_result$raw,
          duration_ms   = llm_result$metadata$duration_ms,
          tokens_in     = llm_result$metadata$tokens_in,
          tokens_out    = llm_result$metadata$tokens_out,
          cost_usd      = llm_result$metadata$cost_usd,
          seed          = all_seeds[seed_idx],
          stringsAsFactors = FALSE
        )

        # Extract all schema-defined fields and cbind
        schema_fields <- ._extract_schema_fields(llm_result$parsed)
        results[[seed_idx]] <- cbind(base_row, schema_fields)

        seed_idx <- seed_idx + 1
      }
    }
  }

  # Assemble results data frame
  result_df <- dplyr::bind_rows(results)

  return(result_df)
}
