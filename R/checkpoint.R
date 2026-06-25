#' Save a checkpoint of partial simulation results
#'
#' Writes results, seed array, current position, a hash of the call
#' arguments, and the full call arguments to disk. Atomic write via
#' temp file + rename to avoid corruption on crash.
#'
#' @param result_df The current results data frame.
#' @param last_saved_idx The index of the last saved checkpoint position.
#' @param seed_array The full seed array generated at the start of the simulation.
#' @param seed_idx The index of the next seed to use (one past the last completed call).
#' @param call_args_hash A character string hash of the original call arguments
#'   for consistency checking on resume.
#' @param checkpoint_dir Directory path for the checkpoint file.  If `NULL`,
#'   this function returns immediately without doing anything.
#' @param call_args Named list of the original call arguments for resume
#'   reconstruction.
#'
#' @keywords internal
._save_checkpoint <- function(result_df,
                              last_saved_idx,
                              seed_array,
                              seed_idx,
                              call_args_hash,
                              checkpoint_dir,
                              call_args = NULL,
                              verbose = TRUE) {

  if (is.null(checkpoint_dir)) {
    return(invisible(NULL))
  }

  if (!dir.exists(checkpoint_dir)) {
    dir.create(checkpoint_dir, recursive = TRUE)
  }

  checkpoint <- list(
    results        = result_df,
    seed_array     = seed_array,
    seed_idx       = seed_idx,
    call_args_hash = call_args_hash,
    call_args      = call_args
  )

  # Atomic write: save to temp file, then rename
  tmp_path <- file.path(checkpoint_dir, "checkpoint.rds.tmp")
  final_path <- file.path(checkpoint_dir, "checkpoint.rds")
  saveRDS(checkpoint, file = tmp_path)
  file.rename(tmp_path, final_path)

  if (verbose) {
    message("Checkpoint saved: ", seed_idx - 1, " calls completed (",
            seed_idx - 1 - last_saved_idx, " new since last save)")
  }

  invisible(NULL)
}


#' Load and validate a checkpoint file
#'
#' Reads a checkpoint file and compares the stored call-argument hash
#' against the current call. Returns the checkpoint data if the hash
#' matches; stops with an error if it differs (unless force_resume = TRUE).
#'
#' @param checkpoint_dir Directory path containing `checkpoint.rds`.
#' @param call_args_hash Hash of the current call arguments.
#' @param force_resume When `TRUE`, skip hash comparison and resume
#'   regardless of mismatches. Useful when minor parameter changes are
#'   acceptable (e.g. adjusted response_schema attributes).
#'
#' @return A list with `results`, `seed_array`, `seed_idx`, `call_args_hash`,
#'   and `call_args`, or `NULL` if no checkpoint file exists.
#'
#' @keywords internal
._load_checkpoint <- function(checkpoint_dir, call_args_hash, force_resume = FALSE) {
  checkpoint_path <- file.path(checkpoint_dir, "checkpoint.rds")

  if (!file.exists(checkpoint_path)) {
    return(NULL)
  }

  checkpoint <- readRDS(checkpoint_path)

  if (force_resume) {
    message("Resuming from checkpoint (force_resume = TRUE, skipping argument check)")
    return(checkpoint)
  }

  if (!isTRUE(identical(call_args_hash, checkpoint$call_args_hash))) {
    stop("Checkpoint exists but call arguments differ.\n",
         "Set checkpoint_dir = NULL for a fresh run, choose a different checkpoint path,",
         "or set force_resume = TRUE to override.",
         call. = FALSE)
  }

  checkpoint
}
