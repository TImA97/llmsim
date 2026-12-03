#' Settings for saving progress during a run
#'
#' Creates the settings for the `checkpoint` argument of [llm_simulation()]
#' (and of [continue_simulation()] and [extend_simulation()]). A checkpoint
#' is a file with all answers collected so far, so that an interrupted run
#' can continue where it stopped.
#'
#' A checkpoint is saved as `checkpoint.rds` in the folder `dir` every
#' `interval` calls, and also when the run stops because of an error or
#' because you interrupt it (Ctrl-C or Esc). The folder is created if it
#' does not exist.
#'
#' **Continuing a run.** Call [continue_simulation()] with the same folder,
#' or call [llm_simulation()] again with the same arguments. The run then
#' starts after the last saved call. If the folder holds a checkpoint from a
#' run with other settings, you get an error instead.
#'
#' **What may change when continuing.** Settings that do not change the
#' calls themselves: `delay`, `max_text_length`, `track_energy`,
#' `strip_items`, `interval` and `cleanup` of the checkpoint, `verbose`,
#' `show_errors`, and credentials such as an API key. Everything else (the
#' design, `iterations`, `provider`, `host_url`, `response_schema`,
#' `value_range`, `seeds`, `ellmer_params`, `call_order`, the retry
#' settings and other `...` options) must be the same as in the interrupted
#' run. To apply a different `value_range` afterwards, use
#' [apply_value_range()] on the finished result.
#'
#' The server version and the model files are also compared, for providers
#' that report them (such as Ollama): if a model now runs on another server
#' version or with other model files than in the saved part of the run, you
#' get a warning, and `metadata$endpoints` of the result records both
#' versions (e.g. `"0.12.9, 0.40.16"`).
#'
#' Use a fixed folder, not `tempfile()`, so that the checkpoint is still
#' there if R crashes.
#'
#' @param dir A folder for saving progress, as text, e.g.
#'   `"checkpoints/study1"`. Default `NULL`: nothing is saved during the
#'   run, which is fine for short runs.
#' @param interval How many calls run between two saves: a whole number of
#'   at least 1. Default `50`. A smaller number loses less work after a
#'   crash, but saves more often. The same number also sets the length of
#'   the energy measurement blocks (see `track_energy` in
#'   [llm_simulation()]), also when `dir` is `NULL`.
#' @param cleanup `TRUE` or `FALSE`. With `TRUE` (default), the checkpoint
#'   file is deleted once the run has finished and the result is complete;
#'   the folder is deleted too if it is then empty. With `FALSE`, the
#'   checkpoint is kept, e.g. as a record of the run. After an error or
#'   interruption it is always kept.
#'
#' @return A `checkpoint_options` object (a list with `dir`, `interval` and
#'   `cleanup`).
#'
#' @seealso [retry_options()] for the retry settings.
#'
#' @examples
#' # Save every 50 calls into the folder "checkpoints/study1"
#' checkpoint_options(dir = "checkpoints/study1")
#'
#' # Save more often and keep the checkpoint after the run
#' checkpoint_options(dir = "checkpoints/study1", interval = 10, cleanup = FALSE)
#'
#' @export
checkpoint_options <- function(dir = NULL, interval = 50, cleanup = TRUE) {
  checkmate::assertString(dir, min.chars = 1, null.ok = TRUE)
  checkmate::assertInt(interval, lower = 1)
  checkmate::assertFlag(cleanup)
  structure(list(dir = dir, interval = as.integer(interval), cleanup = cleanup),
            class = "checkpoint_options")
}

#' Settings for retrying failed calls
#'
#' Creates the settings for the `retry` argument of [llm_simulation()]: how
#' often a failed call is tried again and how long to wait in between.
#'
#' Only temporary problems are retried: too many requests (rate limits,
#' HTTP status 429, except an account without credit, see below), timeouts,
#' server errors (status 5xx), overloaded servers and failed connections.
#' Other errors, such as a wrong API key, an unknown model name or an
#' invalid request, fail at once, because trying again would not help.
#'
#' An account without credit is not retried either: HTTP status 402, or
#' status 429 with the error code `insufficient_quota` (how OpenAI reports
#' an empty account; a plain 429 is a rate limit). It stops the run, see
#' [llm_simulation()].
#'
#' A call that still fails after all retries is kept as a row with its
#' error in `failure_reason`. The column `number_of_retries` shows how many
#' retries each call needed.
#'
#' Each further retry waits twice as long as the one before ("exponential
#' backoff"), so the defaults wait 5, 10 and 20 seconds. The waiting gives an
#' overloaded or rate-limited server time to recover.
#'
#' @param max_retries How often a failed call is tried again: a whole number
#'   of 0 or more. Default `3`; `0` means no second try.
#' @param backoff_base How long to wait before the first retry, in seconds:
#'   a number of 0 or more. Default `5`.
#' @param backoff_max The longest wait between two retries, in seconds: a
#'   number of 0 or more. Default `60`. Longer waits are shortened to this
#'   value.
#'
#' @return A `retry_options` object (a list with `max_retries`,
#'   `backoff_base` and `backoff_max`).
#'
#' @seealso [checkpoint_options()] for saving progress.
#'
#' @examples
#' retry_options()
#'
#' # More retries with shorter waits, e.g. for a busy local server
#' retry_options(max_retries = 5, backoff_base = 1, backoff_max = 30)
#'
#' @export
retry_options <- function(max_retries = 3, backoff_base = 5, backoff_max = 60) {
  checkmate::assertInt(max_retries, lower = 0)
  checkmate::assertNumber(backoff_base, lower = 0)
  checkmate::assertNumber(backoff_max, lower = 0)
  structure(list(max_retries = as.integer(max_retries),
                 backoff_base = backoff_base, backoff_max = backoff_max),
            class = "retry_options")
}

#' Print checkpoint or retry settings
#'
#' @param x A `checkpoint_options` or `retry_options` object.
#' @param ... Not used.
#'
#' @return `x`, invisibly.
#'
#' @examples
#' print(checkpoint_options(dir = "checkpoints/study1"))
#' print(retry_options())
#'
#' @name print_options
NULL

#' @rdname print_options
#' @export
print.checkpoint_options <- function(x, ...) {
  cat("Checkpoint settings\n")
  cat("  Folder:   ", if (is.null(x$dir)) "(none: nothing is saved)" else x$dir, "\n", sep = "")
  cat("  Interval: every ", x$interval, " calls\n", sep = "")
  cat("  Cleanup:  ", if (x$cleanup) "delete after a successful run" else "keep", "\n", sep = "")
  invisible(x)
}

#' @rdname print_options
#' @export
print.retry_options <- function(x, ...) {
  cat("Retry settings\n")
  cat("  Retries:  ", x$max_retries, "\n", sep = "")
  cat("  Wait:     ", x$backoff_base, " s, doubling, at most ", x$backoff_max, " s\n", sep = "")
  invisible(x)
}

#' Check a checkpoint or retry argument
#'
#' @param x The value given for `checkpoint` or `retry`.
#' @param class `"checkpoint_options"` or `"retry_options"`.
#'
#' @return `x`; an error names the function that creates the object.
#'
#' @noRd
._check_options <- function(x, class) {
  if (!inherits(x, class)) {
    fn <- sub("_options$", "_options()", class)
    stop("`", sub("_options$", "", class), "` must be created with ", fn,
         ", e.g. `", sub("_options$", "", class), " = ", fn, "`.", call. = FALSE)
  }
  x
}

#' Arguments replaced by checkpoint_options() and retry_options()
#'
#' Calls that still use the old argument names get an error that shows the
#' new form, instead of the names being passed on to ellmer through `...`.
#'
#' @param dot_names Names of the `...` arguments.
#'
#' @return `invisible(NULL)`; an error if an old name is used.
#'
#' @noRd
._stop_on_replaced_args <- function(dot_names) {
  replaced <- c(checkpoint_dir = "checkpoint_options(dir = ...)",
                checkpoint_interval = "checkpoint_options(interval = ...)",
                cleanup_on_success = "checkpoint_options(cleanup = ...)",
                max_retries = "retry_options(max_retries = ...)",
                backoff_base = "retry_options(backoff_base = ...)",
                backoff_max = "retry_options(backoff_max = ...)")
  used <- intersect(dot_names, names(replaced))
  if (length(used) > 0) {
    stop("These arguments are now set through `checkpoint` or `retry`: ",
         paste0("`", used, "` -> ", replaced[used], collapse = "; "),
         ". E.g. `checkpoint = checkpoint_options(dir = \"ckpt\")`.", call. = FALSE)
  }
  invisible(NULL)
}
