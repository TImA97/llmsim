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
#'   all inputs — missing columns are filled with `NA`. The managed
#'   `simulation_id` column is excluded from this comparison: an input that
#'   already carries a `simulation_id` (from a prior
#'   [combine_simulations()] or [extend_simulation()]) can therefore be
#'   combined with a fresh result without `force_join = TRUE`.
#' @param names Character vector of simulation IDs **for the inputs that do
#'   not already carry a `simulation_id` column**. If `NULL` (default),
#'   auto-generated as `"simulation_1"`, `"simulation_2"`, etc. — for
#'   chained combines the numeric sequence continues over the existing
#'   `"simulation_<n>"` IDs found in all inputs, so combined results never
#'   contain duplicate `simulation_id` values. If supplied, its length must
#'   equal the number of inputs *without* a `simulation_id` column; names
#'   are applied to those inputs in the order they are passed.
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

  # Which inputs already carry a simulation_id (from a prior
  # combine_simulations() or extend_simulation())?
  has_sim_id <- vapply(sims,
                       function(s) "simulation_id" %in% names(s[["data"]]),
                       logical(1))
  n_new <- sum(!has_sim_id)

  # Generate simulation IDs for the inputs that do not already carry one.
  # Auto names continue the numeric sequence over the "simulation_<n>" IDs
  # already present in *all* inputs, so chained combines never produce
  # duplicate simulation_id values.
  if (is.null(names)) {
    if (n_new > 0) {
      existing <- unlist(lapply(sims[has_sim_id],
                                function(s) unique(s[["data"]]$simulation_id)))
      existing <- existing[grepl("^simulation_\\d+$", existing)]
      nums <- as.integer(sub("^simulation_(\\d+)$", "\\1", existing))
      next_id <- if (length(nums) > 0) max(nums) + 1L else 1L
      names <- paste0("simulation_", seq(next_id, length.out = n_new))
    } else {
      names <- character(0)
    }
  } else {
    checkmate::assertCharacter(names, len = n_new, any.missing = FALSE)
  }

  # Add simulation_id and bind data.
  # If an input already has simulation_id (from a prior combine), preserve
  # it — unless it collides with IDs already assigned by an earlier input
  # (e.g. combining two independently combined results), in which case the
  # later input's numeric "simulation_<n>" sequence is re-based so it
  # continues after the IDs used so far. The first input that used an ID
  # always keeps it.
  new_idx <- 1L
  data_frames <- vector("list", n_sims)
  input_sim_ids <- vector("list", n_sims)
  input_labels <- character(n_sims)
  used_ids <- character(0)
  for (i in seq_len(n_sims)) {
    df <- sims[[i]][["data"]]
    if (has_sim_id[i]) {
      # Per-run IDs for this input, aligned with its (flattened) call_args.
      # Combined results store them explicitly; without that mapping, fall
      # back to first-appearance order in the data (the order the flattened
      # call_args list follows).
      s_meta <- sims[[i]][["metadata"]]
      if (!is.null(s_meta$simulation_ids)) {
        run_ids <- s_meta$simulation_ids
      } else {
        run_ids <- as.list(df$simulation_id[!duplicated(df$simulation_id)])
      }
      if (length(intersect(unique(df$simulation_id), used_ids)) > 0) {
        all_ids <- unique(c(unique(df$simulation_id), unlist(run_ids)))
        new_ids <- ._shift_sim_ids(all_ids, used_ids)
        id_map <- stats::setNames(new_ids, all_ids)
        df$simulation_id <- unname(id_map[df$simulation_id])
        run_ids <- lapply(run_ids, function(id) unname(id_map[id]))
      }
      data_frames[[i]] <- df
      input_sim_ids[[i]] <- run_ids
      input_labels[i] <- paste0("<combined: ", paste(unique(df$simulation_id), collapse = ", "), ">")
      used_ids <- c(used_ids, unique(df$simulation_id))
    } else {
      assigned <- names[new_idx]
      new_idx <- new_idx + 1L
      if (assigned %in% used_ids) {
        stop("The simulation_id '", assigned, "' (from names) is already ",
             "used by another input. Use a distinct name.", call. = FALSE)
      }
      df$simulation_id <- assigned
      data_frames[[i]] <- df
      input_sim_ids[[i]] <- list(assigned)
      input_labels[i] <- assigned
      used_ids <- c(used_ids, assigned)
    }
  }

  # Defensive net: no duplicate simulation_id values may survive.
  all_assigned <- unlist(lapply(data_frames, function(d) unique(d$simulation_id)))
  dup_ids <- all_assigned[duplicated(all_assigned)]
  if (length(dup_ids) > 0) {
    stop("Combining would produce duplicate simulation_id value(s): ",
         paste(unique(dup_ids), collapse = ", "), ". This should not happen; ",
         "please report it as a bug.", call. = FALSE)
  }

  # Extract and compare columns. The managed simulation_id column is
  # excluded: it is owned by combine_simulations() itself, so combining a
  # fresh result with an already-combined one must not require force_join.
  cols <- lapply(sims, function(s) setdiff(names(s[["data"]]), "simulation_id"))
  all_cols <- unique(unlist(cols))
  unique_sets <- unique(lapply(cols, sort))

  if (length(unique_sets) > 1 && !force_join) {
    missing_info <- character()
    for (i in seq_len(n_sims)) {
      missing <- setdiff(all_cols, cols[[i]])
      if (length(missing) > 0) {
        missing_info <- c(missing_info,
          paste0("  ", input_labels[i], ": missing ", paste(missing, collapse = ", ")))
      }
    }
    stop(
      "Input simulations have different column sets.\n",
      "Use force_join = TRUE to combine anyway (missing columns will be NA).\n",
      paste(missing_info, collapse = "\n"),
      call. = FALSE
    )
  }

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
    factor_mappings   = lapply(metas, `[[`, "factor_mappings"),
    n_items           = lapply(metas, `[[`, "n_items"),
    energy_blocks     = lapply(metas, `[[`, "energy_blocks")
  )

  # Per-run simulation_id mapping: the i-th entry is the simulation_id of
  # the run described by the i-th (flattened) call_args entry, so consumers
  # such as print.sim_result() do not depend on the row order of the data.
  combined_metadata$simulation_ids <- do.call(c, input_sim_ids)

  # Metadata fields of an input that is itself a combined result are
  # already lists, so lapply() above nests them one level deeper. Flatten
  # them to one list entry per run. call_args, factor_mappings and similar
  # structured fields are flattened by the dedicated helpers below.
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

  # Flatten energy_blocks to one entry per run: a data frame of measured
  # blocks, or NULL for runs without energy tracking.
  ._flatten_energy_blocks <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.null(el) || is.data.frame(el)) {
        result <- c(result, list(el))
      } else {
        result <- c(result, ._flatten_energy_blocks(el))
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
  combined_metadata$energy_blocks     <- ._flatten_energy_blocks(combined_metadata$energy_blocks)
  combined_metadata$n_items           <- ._flatten_metadata(combined_metadata$n_items)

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

#' Renumber an input's existing simulation_id values to avoid collisions
#'
#' Used when an input that already carries a `simulation_id` column is
#' combined with earlier inputs that used the same IDs (e.g. two
#' independently combined results both using `"simulation_1"`,
#' `"simulation_2"`). Numeric `"simulation_<n>"` IDs are shifted as a
#' block so they continue after the largest numeric ID used so far; the
#' first input to use an ID always keeps it. Custom (non-numeric) IDs are
#' preserved, but a collision on a custom ID is an error — there is no
#' unambiguous way to renumber user-chosen names.
#'
#' @param ids Character vector of ID values to renumber (e.g. an input's
#'   unique data IDs plus its per-run metadata IDs).
#' @param used_ids Character vector of IDs already assigned by earlier
#'   inputs.
#'
#' @return A character vector of the same length as `ids` with the
#'   renumbered values (same positions).
#'
#' @keywords internal
._shift_sim_ids <- function(ids, used_ids) {
  if (length(intersect(ids, used_ids)) == 0) {
    return(ids)
  }
  num_pat  <- "^simulation_(\\d+)$"
  is_num   <- grepl(num_pat, ids)
  # A colliding custom name cannot be renumbered safely.
  custom_collide <- intersect(ids[!is_num], used_ids)
  if (length(custom_collide) > 0) {
    stop("Cannot combine: the custom simulation_id value(s) ",
         paste(unique(custom_collide), collapse = ", "),
         " appear in multiple inputs. Recombine the inputs with distinct ",
         "names (combine_simulations(names = ...)).", call. = FALSE)
  }
  nums      <- as.integer(sub(num_pat, "\\1", ids[is_num]))
  used_nums <- as.integer(sub(num_pat, "\\1", used_ids[grepl(num_pat, used_ids)]))
  max_used  <- if (length(used_nums) > 0) max(used_nums) else 0L
  shift     <- max_used + 1L - min(nums)
  new_ids   <- ids
  new_ids[is_num] <- paste0("simulation_", nums + shift)
  # Defensive: shift again if a pathological gap still leaves a collision.
  while (any(new_ids %in% used_ids)) {
    new_ids[is_num] <- paste0("simulation_",
                              as.integer(sub(num_pat, "\\1", new_ids[is_num])) + 1L)
  }
  new_ids
}
