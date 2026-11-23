#' Save a checkpoint of partial simulation results
#'
#' Writes results, seed array, current position, a hash of the call
#' arguments, the full call arguments, and the package versions the saved
#' calls were made with to disk. Atomic write via
#' temp file + rename to avoid corruption on crash.
#'
#' @param result_df The current results data frame.
#' @param seed_array The full seed array generated at the start of the simulation.
#' @param seed_idx Position in the run order of the first call not yet
#'   saved (one past the last completed call). The checkpoint field keeps
#'   this historical name; in the run loop the value is called
#'   `first_task` (see `._run_simulation_loop()`).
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
#' @noRd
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
    ellmer_version = versions[["ellmer"]],
    endpoints      = versions[["endpoints"]]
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
#' Deletes only the files written by `._save_checkpoint()`. The directory
#' itself is removed only if it is empty afterwards, so other files that
#' happen to live in `checkpoint_dir` are never touched.
#'
#' @param checkpoint_dir Directory path containing `checkpoint.rds`.
#'
#' @noRd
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
#' @param call_args The current call arguments, to name the settings that
#'   differ from the checkpoint's in the error message. Optional.
#'
#' @return A list with `results`, `seed_array`, `seed_idx`, `call_args_hash`,
#'   and `call_args`, or `NULL` if no checkpoint file exists.
#'
#' @noRd
._load_checkpoint <- function(checkpoint_dir, call_args_hash, call_args = NULL) {
  checkpoint_path <- file.path(checkpoint_dir, "checkpoint.rds")

  if (!file.exists(checkpoint_path)) {
    return(NULL)
  }

  checkpoint <- readRDS(checkpoint_path)

  if (!isTRUE(identical(call_args_hash, checkpoint$call_args_hash))) {
    differing <- ._differing_settings(checkpoint$call_args, call_args)
    stop("The checkpoint in '", checkpoint_dir, "' belongs to a run with other ",
         "settings",
         if (length(differing) > 0) paste0(" (different: ", paste(differing, collapse = ", "), ")"),
         ", so this run cannot continue it. For a new run, use another folder, e.g. ",
         "checkpoint = checkpoint_options(dir = \"", checkpoint_dir, "_2\"), or delete ",
         "checkpoint.rds in this folder.", call. = FALSE)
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


#' Settings in which a checkpoint's run differs from the current call
#'
#' Compares the normalized arguments (see `._hashable_call_args()`) entry
#' by entry.
#'
#' @param saved The `call_args` stored in the checkpoint, or `NULL`.
#' @param current The current call arguments, or `NULL`.
#'
#' @return Character vector of argument names; empty if either is missing.
#'
#' @noRd
._differing_settings <- function(saved, current) {
  if (is.null(saved) || is.null(current)) return(character(0))
  saved <- ._hashable_call_args(saved)
  current <- ._hashable_call_args(current)
  fields <- union(names(saved), names(current))
  fields[!vapply(fields, function(f) identical(saved[[f]], current[[f]]), logical(1))]
}
