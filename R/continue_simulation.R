#' Resume an interrupted run
#'
#' Use this after a run was interrupted, e.g. because R crashed, the
#' computer restarted, the server went down or you pressed Esc / Ctrl-C.
#' The run continues where it stopped: calls that were already saved are
#' not made again. You only need the folder of the checkpoint; all other
#' settings are read from it.
#'
#' A checkpoint is a file (`checkpoint.rds`) in which [llm_simulation()]
#' saves the results so far, together with all settings of the run. It is
#' written only if you set a folder with
#' `checkpoint = checkpoint_options(dir = ...)` when you started the run.
#'
#' The finished result is the same as if the run had not been interrupted:
#' same rows, same seeds (the random starting values of the models) and
#' same settings.
#'
#' Calling [llm_simulation()] again with exactly the same arguments and the
#' same checkpoint folder resumes the run as well; `continue_simulation()`
#' saves you from typing them again.
#'
#' @details
#' **API keys and other credentials.** Credentials (API keys, tokens,
#' passwords, authentication headers) are never stored in a checkpoint.
#' If the run needs one and it is not set as an environment variable (e.g.
#' `OPENAI_API_KEY`), pass it again through `...`. Other options you passed
#' through `...` in the original run (e.g. `api_args`) are stored and reused
#' automatically, so you do not need to repeat them. Giving such an option a
#' different value is refused with an error, because it would change the
#' remaining calls.
#'
#' **Settings that cannot be changed.** All settings of [llm_simulation()]
#' (models, items, iterations, retries, ...) come from the checkpoint and
#' cannot be changed through `...`, so that the remaining calls are made
#' exactly like the saved ones. Use the arguments of this function for the
#' few settings that may change (saving, messages, item removal). Other
#' [llm_simulation()] arguments given in `...` are dropped with a warning. Arguments whose names look like a typo of an [llm_simulation()]
#' argument also give a warning, but are still passed to `ellmer::chat()`.
#'
#' **Time stamps.** `iteration_start_time` and `duration_ms` show when and
#' how long each call actually ran. `metadata$start_time` is the start of the
#' original run, so `metadata$total_seconds` includes the time during which
#' the run was stopped.
#'
#' @param checkpoint_dir The folder you gave in `checkpoint_options(dir = ...)`
#'   when you started the run, e.g. `"my_checkpoints"`. It must contain
#'   `checkpoint.rds`.
#' @param checkpoint Settings for the resumed run, created with
#'   [checkpoint_options()]: how often to save (`interval`, default `50`)
#'   and whether to delete the checkpoint after the run (`cleanup`, default
#'   `TRUE`). Its `dir` can be left out; if given, it must be
#'   `checkpoint_dir`.
#' @param verbose `TRUE` or `FALSE`. If `TRUE` (default), a progress bar and
#'   messages are shown.
#' @param show_errors `TRUE` or `FALSE`. If `TRUE`, a message is printed for
#'   each failed call. Default `FALSE`: failures are recorded in the
#'   `failure_reason` column, which you can inspect after the run.
#' @param strip_items Optional `TRUE` or `FALSE`: whether the item texts are
#'   left out of the finished result (see [remove_items()]). `NULL`
#'   (default) uses the setting of the original run. The checkpoint itself
#'   always contains the items, so the run can be resumed either way.
#' @param ... Further arguments passed to [ellmer::chat()], e.g. an API key
#'   (see Details).
#'
#' @return A `sim_result` object, the same as from an uninterrupted run of
#'   [llm_simulation()].
#'
#' @examples
#' \dontrun{
#' # Start a run that saves its progress in the folder "my_checkpoints"
#' result <- llm_simulation(design, iterations = 100, provider = "ollama",
#'                          checkpoint = checkpoint_options(dir = "my_checkpoints"))
#'
#' # If the run is interrupted, continue it later from that folder:
#' result <- continue_simulation("my_checkpoints")
#' }
#'
#' @seealso [replicate_simulation()] to repeat a finished run from the
#'   start; [extend_simulation()] to add new calls to a finished run.
#' @export
continue_simulation <- function(checkpoint_dir,
                                checkpoint = checkpoint_options(),
                                verbose = TRUE,
                                show_errors = FALSE,
                                strip_items = NULL,
                                ...) {

  # Validate checkpoint_dir is a valid directory
  if (!dir.exists(checkpoint_dir)) {
    stop("checkpoint_dir ('", checkpoint_dir, "') does not exist.\n",
         "Use llm_simulation(checkpoint = checkpoint_options(dir = ...)) to start a run with checkpointing,\n",
         "or call continue_simulation() with a valid checkpoint directory.",
         call. = FALSE)
  }

  # Validate override parameters
  ._check_options(checkpoint, "checkpoint_options")
  if (!is.null(checkpoint$dir) &&
      normalizePath(checkpoint$dir, mustWork = FALSE) !=
        normalizePath(checkpoint_dir, mustWork = FALSE)) {
    stop("checkpoint$dir ('", checkpoint$dir, "') differs from checkpoint_dir ('",
         checkpoint_dir, "'); leave `dir` out of checkpoint_options() here.",
         call. = FALSE)
  }
  checkpoint$dir <- checkpoint_dir
  ._stop_on_replaced_args(names(list(...)))
  checkmate::assertLogical(verbose)
  checkmate::assertLogical(show_errors)
  checkmate::assertLogical(strip_items, len = 1, null.ok = TRUE)

  # Verify checkpoint file exists
  checkpoint_path <- file.path(checkpoint_dir, "checkpoint.rds")
  if (!file.exists(checkpoint_path)) {
    stop("No checkpoint file found at '", checkpoint_path, "'.\n",
         "Use llm_simulation(checkpoint = checkpoint_options(dir = ...)) to start a run with checkpointing,\n",
         "or call continue_simulation() with a valid checkpoint directory.",
         call. = FALSE)
  }

  # Load and validate the checkpoint
  saved <- readRDS(checkpoint_path)

  # Check that call_args is present (checkpoint written by llm_simulation())
  if (is.null(saved$call_args)) {
    stop("Checkpoint file does not contain call_args. This checkpoint\n",
         "was not created by llm_simulation() and cannot be resumed.",
         call. = FALSE)
  }

  # Extract stored call arguments
  call_args <- saved$call_args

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
                  "value_range", "seeds", "checkpoint", "retry", "max_text_length",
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
      value_range       = call_args$value_range,
      seeds             = call_args$seeds,
      checkpoint        = checkpoint,
      retry             = retry_options(max_retries  = call_args$max_retries,
                                        backoff_base = call_args$backoff_base,
                                        backoff_max  = call_args$backoff_max),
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