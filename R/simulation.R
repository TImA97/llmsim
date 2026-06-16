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
#'   braces, e.g. `item`, `scale`, `example`. The `item`
#'   placeholder is reserved and is automatically filled from the
#'   `items` argument.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `item` in the prompt during the simulation loop.
#' @param factors Named list where each name becomes a placeholder and each
#'   value is a character vector of levels. The package crosses all factor
#'   levels to produce the condition grid. Example:
#'   `list(example = c("x1,x2", ""))`.
#' @param models Character vector of model names to evaluate. Each model
#'   is looked up against the provider backend. If a model name contains
#'   a `/`, it is treated as a complete `"provider/model"` string and the
#'   `provider` argument is ignored for that model.
#' @param system_prompt Character vector of one or more system prompts to
#'   send to the LLM backend. Each system prompt is crossed with the other
#'   factors in the design matrix.
#' @param provider Character scalar identifying the LLM backend, e.g.
#'   `"ollama"`, `"openai"`, `"anthropic"`, or `"lmstudio"`.
#' @param host_url Character scalar specifying the endpoint URL for the
#'   provider. For `"ollama"` this is typically `"http://localhost:11434"`;
#'   for `"lmstudio"` the local server URL; for cloud providers the base
#'   API URL (usually the default).
#' @param n_iter Integer >= 1. Number of iterations per condition x item
#'   combination. Increasing `n_iter` allows estimating convergence and
#'   reducing variance across runs.
#' @param response_schema An ellmer `type_object` that defines the expected
#'   structure of the LLM response. For example,
#'   `type_object(rating = type_integer("Rating"))` instructs the LLM to
#'   return a single integer rating. If `NULL`, defaults to
#'   `type_object(rating = type_integer("Rating"))`.
#' @param temperature Numeric vector in `[0, 2]`. Controls the
#'   randomness of model outputs. Default `1`.
#' @param seeds Optional numeric vector of pre-generated seeds, one per
#'   LLM call. The required length is
#'   `nrow(conditions) * length(items) * n_iter`.
#'   If `NULL`, seeds are drawn uniformly from `1:1e9` without replacement.
#'   The full seed array is stored in the results metadata for reproducibility.
#' @param checkpoint_dir Optional directory path for saving intermediate
#'   results during the simulation. When set, the function periodically
#'   writes partial results to disk so that an interrupted or crashed run
#'   can be resumed without re-running completed calls. If `NULL` (default),
#'   no checkpointing occurs -- suitable for short runs.
#' @param checkpoint_interval Integer >= 1. Number of inner-loop iterations
#'   between checkpoint saves. Default `50`.
#' @param cleanup_on_success Logical. When `TRUE` (default), the checkpoint
#'   directory is removed after a successful simulation completion. When
#'   `FALSE`, the checkpoint is retained for audit purposes.
#' @param force_resume Logical. When `TRUE`, skip call-argument comparison
#'   on resume and continue from the checkpoint regardless of parameter
#'   mismatches. Useful when minor changes (e.g. response_schema attributes)
#'   should not block resumption. Default `FALSE`.
#' @param max_retries Integer. Maximum number of retry attempts per LLM call
#'   before giving up. Only transient errors (timeouts, rate limits, server
#'   errors) are retried. Non-retryable errors (auth failures, invalid model)
#'   fail immediately. Default `3`.
#' @param backoff_base Numeric. Base delay in seconds for exponential backoff
#'   between retries. Subsequent delays double each attempt, capped at
#'   `backoff_max`. Default `30`.
#' @param backoff_max Numeric. Maximum backoff delay in seconds. Default `60`.
#' @param max_text_length Integer. Factor levels whose text exceeds this
#'   character count will be replaced with short IDs (e.g. `fa_example_1`)
#'   in the result data frame to keep checkpoints lean. The text <-> ID
#'   mapping is stored in the result metadata. Set to `0` to disable.
#'   Default `20`.
#' @param ... Additional arguments passed to `ellmer::chat()`.
#'   Use these to supply provider-specific options like API keys,
#'   headers, or extra request body parameters.
#'
#' @return A \code{sim_result} S3 object containing a \code{data} element
#'   (data frame with one row per LLM call including columns:
#'   `model`, `system_prompt`, `item_id`, `iteration`, `temperature`,
#'   `condition_id`, `number_of_retries`, `iteration_start_time`, `duration_ms`,
#'   `tokens_in`, `tokens_out`, `cost_usd`, `failure_reason`,
#'   `seed`, plus dynamic columns from `response_schema`) and a \code{metadata}
#'   element with the original call, call arguments, call argument hash,
#'   condition grid, seeds, timing, environment, and factor slimming mappings.
#'
#'
#' @section Prompt Templates:
#' Prompt templates use `placeholder` syntax. The reserved placeholder
#' `item` is filled from the `items` argument. All other placeholders
#' must have a matching entry in `factors`.
#'
#' @export
llm_simulation <- function(prompt,
                           items,
                           factors,
                           models,
                           system_prompt,
                           provider = "ollama",
                           host_url = "http://localhost:11434",
                           response_schema = NULL,
                           n_iter = 1,
                           temperature = 1,
                           seeds = NULL,
                           checkpoint_dir = NULL,
                           checkpoint_interval = 50,
                           cleanup_on_success = TRUE,
                           force_resume = FALSE,
                           max_retries = 3,
                           backoff_base = 30,
                           backoff_max = 60,
                           max_text_length = 20,
                           ...) {

  # Resolve prompt template (file path or inline string) -- single call
  template <- ._resolve_prompt(prompt)

  # Input validation
  ._validate_simulation_inputs(template, items, factors, models, provider,
                               host_url, system_prompt, n_iter, temperature,
                               response_schema, seeds)

  # Default to single-integer rating schema if user does not supply one
  if (is.null(response_schema)) {
    warning("No response schema specified -- defaulting to a single integer rating")
    response_schema <- ellmer::type_object(
      rating = ellmer::type_integer("Rating")
    )
  }

  # Capture call arguments for checkpoint validation on resume
  call_args <- list(
    template        = template,
    items           = items,
    factors         = factors,
    models          = models,
    provider        = provider,
    host_url        = host_url,
    system_prompt   = system_prompt,
    n_iter          = n_iter,
    temperature     = temperature,
    response_schema = response_schema,
    seeds           = seeds,
    max_text_length = max_text_length,
    max_retries     = max_retries,
    backoff_base    = backoff_base,
    backoff_max     = backoff_max
  )

  # Hash of call args -- stored in checkpoint for resume validation
  call_args_hash <- digest::digest(call_args)

  # Generate design grid
  tasks <- ._build_condition_grid(items, models, system_prompt, factors, temperature, n_iter)
  total_calls <- nrow(tasks)

  # Check for existing checkpoint
  resuming <- FALSE
  if (!is.null(checkpoint_dir)) {
    checkpoint <- ._load_checkpoint(checkpoint_dir, call_args_hash, force_resume)
    if (!is.null(checkpoint)) {
      resuming <- TRUE
      message("Resuming from checkpoint at call ", checkpoint$seed_idx,
              " (", nrow(checkpoint$results), " completed calls)")
    }
  }

  # Seeds + result buffer
  if (resuming) {
    all_seeds <- checkpoint$seed_array
    seed_idx <- checkpoint$seed_idx
    result_df <- checkpoint$results
    last_saved_idx <- nrow(result_df)
  } else {
    all_seeds <- ._generate_seeds(total_calls, seeds)
    seed_idx <- 1
    result_df <- data.frame()
    last_saved_idx <- 0
  }

  checkpoint_counter <- 0

  sim_start_time <- Sys.time()

  # Run simulation loop (wrapped for error-time checkpoint save)
  result_df <- ._run_simulation_loop(
    tasks = tasks,
    items = items,
    template = template,
    provider = provider,
    host_url = host_url,
    response_schema = response_schema,
    all_seeds = all_seeds,
    seed_idx = seed_idx,
    result_df = result_df,
    last_saved_idx = last_saved_idx,
    checkpoint_counter = checkpoint_counter,
    checkpoint_dir = checkpoint_dir,
    checkpoint_interval = checkpoint_interval,
    cleanup_on_success = cleanup_on_success,
    call_args_hash = call_args_hash,
    call_args = call_args,
    max_retries = max_retries,
    backoff_base = backoff_base,
    backoff_max = backoff_max,
    ...
  )

  # Slim long factor levels to short IDs
  slim_out <- ._slim_factor_levels(result_df, factors, max_text_length)

  sim_end_time <- Sys.time()

  ._build_sim_result(
    data            = slim_out$result_df,
    call_args       = call_args,
    call_args_hash = call_args_hash,
    full_call       = match.call(),
    condition_grid  = tasks,
    seeds           = all_seeds,
    factor_mappings = slim_out$factor_mappings,
    start_time      = sim_start_time,
    end_time        = sim_end_time
  )
}

# ------------------------------------------------------------------
# Inner simulation loop -- wrapped for error-time checkpoint save
# ------------------------------------------------------------------

._run_simulation_loop <- function(tasks, items, template, provider, host_url,
                                  response_schema, all_seeds, seed_idx,
                                  result_df, last_saved_idx,
                                  checkpoint_counter,
                                  checkpoint_dir, checkpoint_interval,
                                  cleanup_on_success, call_args_hash,
                                  call_args,
                                  max_retries, backoff_base, backoff_max,
                                  ...) {

  withCallingHandlers(
    {
      for (t in seed_idx:nrow(tasks)) {
        task <- tasks[t, ]
        item <- items[task$item_id]

        filled_prompt <- ._fill_placeholders(template, item, task)

        row_df <- ._run_single_call(
          condition = task,
          item_id   = task$item_id,
          filled_prompt = filled_prompt,
          response_schema = response_schema,
          seed = all_seeds[t],
          provider = provider,
          host_url = host_url,
          max_retries = max_retries,
          backoff_base = backoff_base,
          backoff_max = backoff_max,
          ...
        )

        result_df <- dplyr::bind_rows(result_df, row_df)

        # Periodic checkpoint save -- no action done when checkpoint_dir is NULL
        checkpoint_counter <- checkpoint_counter + 1
        if (checkpoint_counter >= checkpoint_interval) {
          ._save_checkpoint(result_df, last_saved_idx, all_seeds,
                           t + 1, call_args_hash, checkpoint_dir, call_args)
          last_saved_idx <- t
          checkpoint_counter <- 0
        }
      }
    },
    error = function(e) {
      # t is the loop variable -- dynamically scoped in the calling handler
      ._save_checkpoint(result_df, last_saved_idx, all_seeds,
                       t, call_args_hash, checkpoint_dir, call_args)
      message("Checkpoint saved before error: ", conditionMessage(e))
      # withCallingHandlers continues after handler; error propagates naturally
    }
  )

  # Final save only when checkpoint is being retained
  if (!cleanup_on_success && !is.null(checkpoint_dir)) {
    ._save_checkpoint(result_df, last_saved_idx, all_seeds,
                     nrow(tasks) + 1, call_args_hash, checkpoint_dir, call_args)
  }

  # Clean up checkpoint on success
  if (cleanup_on_success && !is.null(checkpoint_dir) && dir.exists(checkpoint_dir)) {
    unlink(checkpoint_dir, recursive = TRUE)
  }

  return(result_df)
}

# ------------------------------------------------------------------
# Single LLM call -- returns a one-row data frame
# ------------------------------------------------------------------

._run_single_call <- function(condition, item_id, filled_prompt,
                              response_schema, seed, provider, host_url,
                              max_retries, backoff_base, backoff_max,
                              ...) {

  call_start <- Sys.time()

  chat_handle <- ._create_chat_handle(
    provider = provider,
    model    = condition$model,
    host_url = host_url,
    system_prompt = condition$system_prompt,
    seed = seed,
    temperature = condition$temperature,
    ...
  )

  llm_result <- ._dispatch_with_retry(chat_handle, filled_prompt, response_schema,
                                      max_retries, backoff_base, backoff_max)

  base_row <- data.frame(
    iteration_start_time = call_start,
    duration_ms          = llm_result$metadata$duration_ms,
    tokens_in            = llm_result$metadata$tokens_in,
    tokens_out           = llm_result$metadata$tokens_out,
    cost_usd             = llm_result$metadata$cost_usd,
    failure_reason       = llm_result$metadata$failure_reason,
    number_of_retries    = llm_result$metadata$number_of_retries,
    seed                 = seed,
    stringsAsFactors = FALSE
  )

  schema_fields <- ._extract_schema_fields(llm_result$parsed)
  cbind(condition, base_row, schema_fields)
}
