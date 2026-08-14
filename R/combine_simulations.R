#' Combine multiple sim_result objects
#'
#' Merges two or more `sim_result` objects into a single `sim_result`.
#' All simulation data are concatenated (with a `simulation_id` column added),
#' and all metadata fields are preserved as lists — one entry per input sim.
#'
#' @param ... Either bare `sim_result` objects (`combine_simulations(a, b)`) or a
#'   single `list` of `sim_result` objects (`combine_simulations(list(a, b))`).
#' @param force_join Logical. If `FALSE` (default), error when input sims
#'   have different column sets. If `TRUE`, include all unique columns from
#'   all inputs — missing columns are filled with `NA`.
#' @param names Character vector of simulation IDs. If `NULL` (default),
#'   auto-generated as `"simulation_1"`, `"simulation_2"`, etc.
#'
#' @return A `sim_result` object with combined data and list-based metadata.
#' @export
#'
#' @examples
#' \dontrun{
#'   combined <- combine_simulations(result_a, result_b)
#'   combined <- combine_simulations(list(res1, res2, res3),
#'                            names = c("batch1", "batch2", "batch3"))
#' }
combine_simulations <- function(..., force_join = FALSE, names = NULL) {
  sims <- list(...)

  # Handle wrapping in a single list: combine_simulations(list(a, b))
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
    names <- paste0("simulation_", seq_len(n_sims))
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
  # If an input already has simulation_id (from a prior combine), preserve it.
  data_frames <- lapply(seq_len(n_sims), function(i) {
    df <- sims[[i]][["data"]]
    if ("simulation_id" %in% names(df)) {
      # Already combined before — keep existing IDs
      df
    } else {
      df$simulation_id <- names[i]
      df
    }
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
    factor_labels     = lapply(metas, `[[`, "factor_labels"),
    factor_mappings   = lapply(metas, `[[`, "factor_mappings")
  )

  # Flatten metadata fields that should be flat lists of scalars.
  # When an input sim_result is itself a prior combine_simulations() result,
  # fields like total_seconds are already lists — lapply wraps them again.
  # Flatten to prevent nested lists on chained combines.
  # Note: call_args and factor_mappings are handled by dedicated flatten
  # helpers below that recursively flatten chained combine results while
  # preserving the internal structure of individual call objects and
  # factor mappings.
  ._flatten_metadata <- function(x) {
    all_list <- vapply(x, is.list, logical(1))
    if (all(all_list)) {
      # Every element is a list — flatten one level
      unlist(x, recursive = FALSE)
    } else if (any(all_list)) {
      # Mixed: some elements are lists, some are scalars.
      result <- vector("list", 0)
      for (el in x) {
        if (is.list(el)) {
          result <- c(result, el)
        } else {
          result <- c(result, list(el))
        }
      }
      result
    } else {
      x
    }
  }

  # Flatten call_args: when an input is itself a prior combine_simulations result,
  # its call_args is a list of call objects rather than a single call object.
  # Recursively flatten to a flat list of call objects. A call object is
  # identified by having an "items" key.
  ._flatten_call_args <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.list(el) && "items" %in% names(el)) {
        result <- c(result, list(el))
      } else if (is.list(el)) {
        result <- c(result, ._flatten_call_args(el))
      } else {
        result <- c(result, list(el))
      }
    }
    result
  }

  # Flatten factor_mappings: each element is either a single mapping
  # (named list of data.frames, or empty list) or a nested list of mappings.
  # Empty mappings must be preserved — they represent sims with no slimmed factors.
  ._flatten_factor_mappings <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.list(el) && (length(el) == 0 || all(vapply(el, is.data.frame, logical(1))))) {
        result <- c(result, list(el))
      } else if (is.list(el)) {
        result <- c(result, ._flatten_factor_mappings(el))
      } else {
        result <- c(result, list(el))
      }
    }
    result
  }

  # Flatten session_info: detect individual sessionInfo objects by "platform" key.
  ._flatten_session_info <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.list(el) && "platform" %in% names(el)) {
        result <- c(result, list(el))
      } else if (is.list(el)) {
        result <- c(result, ._flatten_session_info(el))
      } else {
        result <- c(result, list(el))
      }
    }
    result
  }

  # Flatten call: detect individual call expressions via is.language() or is.null().
  ._flatten_call <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.null(el) || is.language(el)) {
        result <- c(result, list(el))
      } else if (is.list(el)) {
        result <- c(result, ._flatten_call(el))
      } else {
        result <- c(result, list(el))
      }
    }
    result
  }

  # Flatten condition_grid: detect individual condition grids via data.frame with "condition_id" column.
  ._flatten_condition_grid <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.data.frame(el) && "condition_id" %in% names(el)) {
        result <- c(result, list(el))
      } else if (is.list(el)) {
        result <- c(result, ._flatten_condition_grid(el))
      } else {
        result <- c(result, list(el))
      }
    }
    result
  }

  combined_metadata$total_seconds     <- ._flatten_metadata(combined_metadata$total_seconds)
  combined_metadata$start_time        <- ._flatten_metadata(combined_metadata$start_time)
  combined_metadata$end_time          <- ._flatten_metadata(combined_metadata$end_time)
  combined_metadata$package_version   <- ._flatten_metadata(combined_metadata$package_version)
  combined_metadata$r_version         <- ._flatten_metadata(combined_metadata$r_version)
  combined_metadata$call_args_hash    <- ._flatten_metadata(combined_metadata$call_args_hash)
  combined_metadata$call_args         <- ._flatten_call_args(combined_metadata$call_args)
  combined_metadata$factor_labels     <- ._flatten_metadata(combined_metadata$factor_labels)
  combined_metadata$factor_mappings   <- ._flatten_factor_mappings(combined_metadata$factor_mappings)
  combined_metadata$session_info      <- ._flatten_session_info(combined_metadata$session_info)
  combined_metadata$call              <- ._flatten_call(combined_metadata$call)
  combined_metadata$condition_grid    <- ._flatten_condition_grid(combined_metadata$condition_grid)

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
