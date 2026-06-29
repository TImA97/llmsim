#' Re-run a simulation with updated iteration count
#'
#' Extracts the original call arguments from a \code{sim_result} object's
#' metadata and re-runs [llm_simulation()] with a new \code{n_iter} value.
#' Checkpoint-related arguments are cleared to avoid hitting stale files,
#' and \code{seeds} is reset to \code{NULL} since the original seed length
#' won't match the new design grid.
#'
#' @param sim_result A \code{sim_result} object from [llm_simulation()].
#' @param n_iter Integer >= 1. Number of iterations for the re-run.
#'
#' @return A \code{sim_result} object from the re-run.
#'
#' @export
replicate_llmsim <- function(sim_result, n_iter) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertInt(n_iter, lower = 1)

  is_combined <- "simulation_id" %in% names(sim_result[["data"]])
  if (is_combined) {
    stop("Cannot reproduce a combined sim_result. Please select a specific simulation to reproduce.", call. = FALSE)
  }

  warn_version_mismatch(sim_result)

  ## extract model parameters from meta-data
  call_args <- sim_result$metadata$call_args

  ## reconstruct sim_design from stored call arguments
  design <- create_design(
    prompt        = call_args$prompt,
    items         = call_args$items,
    models        = call_args$models,
    system_prompt = call_args$system_prompt,
    factors       = call_args$factors,
    temperature   = call_args$temperature
  )

  llm_simulation(
    design          = design,
    n_iter          = n_iter,
    provider        = call_args$provider,
    host_url        = call_args$host_url,
    response_schema = call_args$response_schema,
    seeds           = NULL,
    max_text_length = call_args$max_text_length,
    max_retries     = call_args$max_retries,
    backoff_base    = call_args$backoff_base,
    backoff_max     = call_args$backoff_max,
    ellmer_params   = call_args$ellmer_params,
    delay           = call_args$delay,
    verbose         = FALSE
  )
}
