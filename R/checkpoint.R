#' Save a checkpoint of partial simulation results
#'
#' Writes results, seed array, current position, a hash of the call
#' arguments, the full call arguments, and the package versions the saved
#' calls were made with to disk. Atomic write via
#' temp file + rename to avoid corruption on crash.
#'
#' @param result_df The current results data frame.
#' @param seed_array The full seed array generated at the start of the simulation.
#' @param seed_idx The index of the next seed to use (one past the last completed call).
#' @param call_args_hash A character string hash of the original call arguments
#'   for consistency checking on resume.
#' @param checkpoint_dir Directory path for the checkpoint file.  If `NULL`,
#'   this function returns immediately without doing anything.
#' @param call_args Named list of the original call arguments for resume
#'   reconstruction.
#' @param energy_blocks Data frame of measured energy blocks so far (see
#'   [llm_simulation()], `track_energy`), or `NULL`.
#' @param versions Named list with elements `llmsim` and `ellmer`: the
#'   package versions the stored calls were made with (several when the run
#'   was resumed after an update). Stored outside the call-argument hash.
#'
#' @keywords internal
._save_checkpoint <- function(result_df,
                              seed_array,
                              seed_idx,
                              call_args_hash,
                              checkpoint_dir,
                              call_args = NULL,
                              energy_blocks = NULL,
                              versions = NULL) {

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
    call_args      = call_args,
    energy_blocks  = energy_blocks,
    llmsim_version = versions[["llmsim"]],
    ellmer_version = versions[["ellmer"]]
  )

  # Atomic write: save to temp file, then rename
  tmp_path <- file.path(checkpoint_dir, "checkpoint.rds.tmp")
  final_path <- file.path(checkpoint_dir, "checkpoint.rds")
  saveRDS(checkpoint, file = tmp_path)
  if (!file.rename(tmp_path, final_path)) {
    stop("Could not write checkpoint file '", final_path, "'.", call. = FALSE)
  }

  invisible(NULL)
}


#' Remove a checkpoint after a successful run
#'
#' Deletes only the files written by [._save_checkpoint()]. The directory
#' itself is removed only if it is empty afterwards, so other files that
#' happen to live in `checkpoint_dir` are never touched.
#'
#' @param checkpoint_dir Directory path containing `checkpoint.rds`.
#'
#' @keywords internal
._remove_checkpoint <- function(checkpoint_dir) {
  if (!dir.exists(checkpoint_dir)) {
    return(invisible(NULL))
  }
  unlink(file.path(checkpoint_dir, c("checkpoint.rds", "checkpoint.rds.tmp")))
  if (length(list.files(checkpoint_dir, all.files = TRUE, no.. = TRUE)) == 0) {
    unlink(checkpoint_dir, recursive = TRUE)
  }
  invisible(NULL)
}


#' Load and validate a checkpoint file
#'
#' Reads a checkpoint file and compares the stored call-argument hash
#' against the current call. Returns the checkpoint data if the hash
#' matches; stops with an error if it differs.
#'
#' @param checkpoint_dir Directory path containing `checkpoint.rds`.
#' @param call_args_hash Hash of the current call arguments.
#'
#' @return A list with `results`, `seed_array`, `seed_idx`, `call_args_hash`,
#'   and `call_args`, or `NULL` if no checkpoint file exists.
#'
#' @keywords internal
._load_checkpoint <- function(checkpoint_dir, call_args_hash) {
  checkpoint_path <- file.path(checkpoint_dir, "checkpoint.rds")

  if (!file.exists(checkpoint_path)) {
    return(NULL)
  }

  checkpoint <- readRDS(checkpoint_path)

  if (!isTRUE(identical(call_args_hash, checkpoint$call_args_hash))) {
    stop("Checkpoint exists but call arguments differ.\n",
         "Set checkpoint_dir = NULL for a fresh run, or choose a different checkpoint path.",
         call. = FALSE)
  }

  # Calls run in a fixed order, so the stored rows must be exactly the calls
  # before the resume position.
  n_done <- if (is.null(checkpoint$results)) 0L else nrow(checkpoint$results)
  if (n_done != checkpoint$seed_idx - 1) {
    stop("Checkpoint in '", checkpoint_dir, "' is inconsistent: it holds ",
         n_done, " results but resumes at call ", checkpoint$seed_idx, ".",
         call. = FALSE)
  }

  checkpoint
}
