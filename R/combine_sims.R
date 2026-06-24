#' Combine multiple sim_result objects
#'
#' Merges two or more `sim_result` objects into a single `sim_result`.
#' All simulation data are concatenated (with a `simulation_id` column added),
#' and all metadata fields are preserved as lists — one entry per input sim.
#'
#' @param ... Either bare `sim_result` objects (`combine_sims(a, b)`) or a
#'   single `list` of `sim_result` objects (`combine_sims(list(a, b))`).
#' @param force_join Logical. If `FALSE` (default), error when input sims
#'   have different column sets. If `TRUE`, include all unique columns from
#'   all inputs — missing columns are filled with `NA`.
#' @param names Character vector of simulation IDs. If `NULL` (default),
#'   auto-generated as `"sim_1"`, `"sim_2"`, etc.
#'
#' @return A `sim_result` object with combined data and list-based metadata.
#' @export
#'
#' @examples
#' \dontrun{
#'   combined <- combine_sims(result_a, result_b)
#'   combined <- combine_sims(list(res1, res2, res3),
#'                            names = c("batch1", "batch2", "batch3"))
#' }
combine_sims <- function(..., force_join = FALSE, names = NULL) {
  sims <- list(...)

  # Handle wrapping in a single list: combine_sims(list(a, b))
  if (length(sims) == 1 && all(vapply(sims[[1]], inherits, logical(1), what = "sim_result"))) {
    sims <- sims[[1]]
  }

  if (length(sims) < 2) {
    stop("At least two sim_result objects are required.", call. = FALSE)
  }

  for (i in seq_along(sims)) {
    checkmate::assertClass(sims[[i]], "sim_result")
  }

  n_sims <- length(sims)

  # Generate simulation IDs
  if (is.null(names)) {
    names <- paste0("sim_", seq_len(n_sims))
  } else {
    checkmate::assertCharacter(names, len = n_sims, any.missing = FALSE)
  }

  # Extract and compare columns
  cols <- lapply(sims, function(s) names(s[["data"]]))
  all_cols <- unique(unlist(cols))
  unique_sets <- unique(lapply(cols, sort))

  if (length(unique_sets) > 1 && !force_join) {
    missing_info <- character()
    for (i in seq_len(n_sims)) {
      missing <- setdiff(all_cols, cols[[i]])
      if (length(missing) > 0) {
        missing_info <- c(missing_info,
          paste0("  ", names[i], ": missing ", paste(missing, collapse = ", ")))
      }
    }
    stop(
      "Input simulations have different column sets.\n",
      "Use force_join = TRUE to combine anyway (missing columns will be NA).\n",
      paste(missing_info, collapse = "\n"),
      call. = FALSE
    )
  }

  # Add simulation_id and bind data
  data_frames <- lapply(seq_len(n_sims), function(i) {
    df <- sims[[i]][["data"]]
    df$simulation_id <- names[i]
    df
  })

  combined_data <- dplyr::bind_rows(data_frames)

  # Merge metadata — all fields preserved as lists
  metas <- lapply(sims, function(s) s[["metadata"]])

  combined_metadata <- list(
    call              = lapply(metas, `[[`, "call"),
    call_args         = lapply(metas, `[[`, "call_args"),
    call_args_hash    = lapply(metas, `[[`, "call_args_hash"),
    condition_grid    = lapply(metas, `[[`, "condition_grid"),
    seeds             = do.call(c, lapply(metas, `[[`, "seeds")),
    start_time        = lapply(metas, `[[`, "start_time"),
    end_time          = lapply(metas, `[[`, "end_time"),
    total_seconds     = lapply(metas, `[[`, "total_seconds"),
    package_version   = lapply(metas, `[[`, "package_version"),
    r_version         = lapply(metas, `[[`, "r_version"),
    session_info      = lapply(metas, `[[`, "session_info"),
    factor_mappings   = lapply(metas, `[[`, "factor_mappings")
  )

  # Criterion columns: union of all criterion column names
  crit_cols <- lapply(metas, `[[`, "criterion_cols")
  crit_cols <- Filter(Negate(is.null), crit_cols)
  if (length(crit_cols) > 0) {
    combined_metadata$criterion_cols <- Reduce(union, crit_cols)
  } else {
    combined_metadata$criterion_cols <- NULL
  }

  # Criterion col renames: list of original rename data frames
  crit_renames <- lapply(metas, `[[`, "criterion_col_renames")
  crit_renames <- Filter(Negate(is.null), crit_renames)
  if (length(crit_renames) > 0) {
    combined_metadata$criterion_col_renames <- crit_renames
  }

  structure(
    list(
      data = combined_data,
      metadata = combined_metadata
    ),
    class = "sim_result"
  )
}
