#' Continue a simulation from a checkpoint
#'
#' Convenience wrapper that resumes an interrupted simulation from a checkpoint
#' directory without re-supplying the original arguments. The function reads
#' the stored checkpoint, validates the call arguments match, and calls
#' [llm_simulation()] internally to resume from where the previous run left off.
#'
#' @param checkpoint_dir Path to the checkpoint directory created by a previous
#'   [llm_simulation()] call with `checkpoint_dir` set.
#' @param checkpoint_interval Integer >= 1. Number of inner-loop iterations
#'   between checkpoint saves for the resumed run. Default `50`.
#' @param cleanup_on_success Logical. When `TRUE` (default), the checkpoint
#'   file is deleted after a successful run (see [llm_simulation()]). When
#'   `FALSE`, the checkpoint is retained for audit purposes.
#' @param verbose Logical. If `TRUE` (default), show a progress bar during
#'   the resumed simulation and print informational messages. Set to `FALSE` for
#'   silent execution.
#' @param show_errors Logical. If `TRUE`, print a message for each LLM call
#'   that fails. Default `FALSE` — failures are silently recorded in
#'   `failure_reason` and can be inspected after the run.
#' @param strip_items Optional logical. Whether the returned result should
#'   have its item-text vector redacted (see [llm_simulation()]). If `NULL`
#'   (default), the value stored in the checkpoint is inherited, so a run
#'   started with `strip_items = TRUE` stays redacted after resuming.
#' @param ... Additional arguments passed to [ellmer::chat()]. Use these to
#'   supply provider-specific options like API keys or headers. Credentials
#'   are never stored in checkpoints and must be re-supplied here when
#'   resuming (unless they come from environment variables). Other options
#'   given to the original run (e.g. `api_args`) are stored and reused
#'   automatically; values given here take precedence.
#'
#'   Note: `llm_simulation()` parameters cannot be overridden through `...`.
#'   In particular, `max_retries`, `backoff_base`, and `backoff_max` are
#'   always taken from the checkpoint: they are part of the checkpoint's
#'   call-argument hash, so overriding them would invalidate the checkpoint.
#'   Any such names supplied in `...` are dropped with a warning naming them,
#'   and names that closely resemble an `llm_simulation()` parameter
#'   (likely typos) trigger a warning before being forwarded to
#'   `ellmer::chat()`.
#'
#' @return A `sim_result` object with the same rows, seeds and call
#'   arguments as an uninterrupted run. `iteration_start_time` and
#'   `duration_ms` record when and how long each call actually ran;
#'   `metadata$start_time` is the start of the original run, so
#'   `metadata$total_seconds` includes the time the run was interrupted.
#'
#' @examples
#' \dontrun{
#' # First run with checkpointing enabled
#' result <- llm_simulation(design, iterations = 100, provider = "ollama",
#'                          checkpoint_dir = "my_checkpoints")
#'
#' # If the run is interrupted, resume without re-supplying arguments:
#' result <- continue_simulation("my_checkpoints")
#' }
#'
#' @export
continue_simulation <- function(checkpoint_dir,
                                checkpoint_interval = 50,
                                cleanup_on_success = TRUE,
                                verbose = TRUE,
                                show_errors = FALSE,
                                strip_items = NULL,
                                ...) {

  # Validate checkpoint_dir is a valid directory
  if (!dir.exists(checkpoint_dir)) {
    stop("checkpoint_dir ('", checkpoint_dir, "') does not exist.\n",
         "Use llm_simulation() with checkpoint_dir to start a new run with checkpointing,\n",
         "or call continue_simulation() with a valid checkpoint directory.",
         call. = FALSE)
  }

  # Verify checkpoint file exists
  checkpoint_path <- file.path(checkpoint_dir, "checkpoint.rds")
  if (!file.exists(checkpoint_path)) {
    stop("No checkpoint file found at '", checkpoint_path, "'.\n",
         "Use llm_simulation() with checkpoint_dir to start a new run with checkpointing,\n",
         "or call continue_simulation() with a valid checkpoint directory.",
         call. = FALSE)
  }

  # Load and validate the checkpoint
  checkpoint <- readRDS(checkpoint_path)

  # Validate override parameters
  checkmate::assertInt(checkpoint_interval, lower = 1)
  checkmate::assertLogical(cleanup_on_success)
  checkmate::assertLogical(verbose)
  checkmate::assertLogical(show_errors)
  checkmate::assertLogical(strip_items, len = 1, null.ok = TRUE)

  # Check that call_args is present (checkpoint written by llm_simulation())
  if (is.null(checkpoint$call_args)) {
    stop("Checkpoint file does not contain call_args. This checkpoint\n",
         "was not created by llm_simulation() and cannot be resumed.",
         call. = FALSE)
  }

  # Extract stored call arguments
  call_args <- checkpoint$call_args

  # Reconstruct the sim_design using the same pattern as extend_simulation()
  design <- create_design(
    prompt        = call_args$prompt,
    items         = call_args$items,
    models        = call_args$models,
    system_prompt = call_args$system_prompt,
    factors       = call_args$factors
  )

  # Redaction setting: inherit from the checkpoint unless the user overrides.
  strip_items <- if (is.null(strip_items)) isTRUE(call_args$strip_items) else strip_items

  # Run resumed simulation - all original arguments come from the checkpoint
  # The existing llm_simulation() resume logic handles hash validation, seed restore, etc.
  # Filter out llm_simulation() parameters from ... to avoid duplicates
  llm_params <- c("design", "iterations", "provider", "host_url", "response_schema",
                  "seeds", "checkpoint_dir", "checkpoint_interval", "cleanup_on_success",
                  "max_retries", "backoff_base", "backoff_max", "max_text_length",
                  "verbose", "show_errors", "ellmer_params", "delay", "track_energy",
                  "strip_items", "call_order")
  dots <- list(...)
  dropped <- names(dots)[names(dots) %in% llm_params]
  if (length(dropped) > 0) {
    warning("Argument(s) matching llm_simulation() parameters were dropped ",
            "(these values are taken from the checkpoint, not from ...): ",
            paste(dropped, collapse = ", "), call. = FALSE)
  }
  dots <- dots[!names(dots) %in% llm_params]
  # Stored non-secret ellmer::chat() options are reused; values supplied
  # here take precedence.
  dots <- ._merge_chat_args(call_args$chat_args, dots)
  # Warn on near-miss typos of llm_simulation() parameters that would
  # otherwise be silently forwarded to ellmer::chat()
  ._check_dots(dots, llm_params)

  resumed_args <- c(
    list(
      design            = design,
      iterations        = call_args$iterations,
      provider          = call_args$provider,
      host_url          = call_args$host_url,
      response_schema   = call_args$response_schema,
      seeds             = call_args$seeds,
      checkpoint_dir    = checkpoint_dir,
      checkpoint_interval = checkpoint_interval,
      cleanup_on_success = cleanup_on_success,
      max_retries       = call_args$max_retries,
      backoff_base      = call_args$backoff_base,
      backoff_max       = call_args$backoff_max,
      max_text_length   = call_args$max_text_length,
      ellmer_params     = call_args$ellmer_params,
      delay             = call_args$delay,
      track_energy      = if (is.null(call_args$track_energy)) "auto" else call_args$track_energy,
      strip_items       = strip_items,
      call_order        = if (is.null(call_args$call_order)) "grid" else call_args$call_order,
      verbose           = verbose,
      show_errors       = show_errors
    ),
    dots
  )
  do.call(llm_simulation, resumed_args)
}