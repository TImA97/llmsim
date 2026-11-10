#' Combine several results into one
#'
#' Puts the results of two or more runs into a single result, so you can
#' analyse them together. Use this when you ran a study in several parts,
#' e.g. one run per model, or a second run with more items, and want one
#' table of all answers.
#'
#' The data tables are stacked on top of each other. A new column
#' `simulation_id` says which run each row came from, e.g.
#' `"simulation_1"` or a name you choose with `names`. The metadata of all
#' runs is kept, one entry per run.
#'
#' **Results that are already combined.** You can combine a combined result
#' again, e.g. `combine_simulations(combined, res3)`. Rows that already have
#' a `simulation_id` keep it; only the new runs get one. If two inputs use
#' the same automatic ID (e.g. both contain `"simulation_1"`), the later
#' input's IDs are renumbered so that every run keeps a distinct ID. Two
#' inputs with the same custom ID give an error.
#'
#' **Different columns.** Runs with different response schemas or factors
#' have different columns. By default this is an error, so that you do not
#' mix unrelated studies by accident. With `force_join = TRUE` all columns
#' are kept and missing values are filled with `NA`.
#'
#' @details
#' **Metadata of a combined result.** Most metadata entries become lists
#' with one entry per run, in the order of the runs: e.g.
#' `metadata$call_args[[2]]` holds the settings of the second run and
#' `metadata$simulation_ids[[2]]` its `simulation_id`. The seeds of all runs
#' are joined into one vector.
#'
#' **Shortened factor levels.** Long factor levels are stored as short
#' labels such as `"style_1"` (see `max_text_length` in [llm_simulation()]).
#' Each run picks its own labels, so the same label could stand for
#' different texts in different runs. When combining, every level text gets
#' one label that is the same across all runs, and the data and
#' `metadata$factor_mappings` are updated to match.
#'
#' @param ... The results to combine: either separate `sim_result` objects,
#'   e.g. `combine_simulations(a, b)`, or one list of them, e.g.
#'   `combine_simulations(list(a, b))`. At least two are needed.
#' @param force_join `TRUE` or `FALSE`. If `FALSE` (default), results with
#'   different columns give an error. If `TRUE`, all columns are kept and
#'   missing values are filled with `NA`. The `simulation_id` column does
#'   not count here, so a combined result can be combined with a new result
#'   without `force_join = TRUE`.
#'
#'   Different columns usually mean different response schemas or factors,
#'   i.e. runs that measured different things. With `force_join = TRUE`
#'   they are combined anyway, so check that the runs are comparable before
#'   analysing them together, and group by `simulation_id` where they are
#'   not.
#' @param names Optional character vector of IDs for the runs, used as
#'   values of `simulation_id`, e.g. `c("pilot", "main")`. Give one name
#'   per input that has no `simulation_id` yet (i.e. that is not itself a
#'   combined result), in the order you pass the inputs. If `NULL`
#'   (default), the IDs are `"simulation_1"`, `"simulation_2"`, and so on;
#'   when some inputs are already combined, the numbering continues after
#'   their highest number.
#'
#' @return A `sim_result` object containing the rows of all inputs, with a
#'   `simulation_id` column, and the metadata of all runs.
#' @seealso [extend_simulation()], which runs a *new* simulation from the
#'   settings of an existing result and then combines both;
#'   `combine_simulations()` itself only joins results that already exist.
#' @export
#'
#' @examples
#' # In practice these are separate runs, e.g. a run and its replication;
#' # here the example result is combined with itself
#' combined <- combine_simulations(example_sim, example_sim, names = c("run1", "run2"))
#' table(combined$data$simulation_id)   # rows per run
#'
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

  # Slimmed factor IDs are assigned per run, so the same ID can stand for
  # different level texts in different runs. Give every level text one ID
  # across all inputs before the rows are bound.
  # Levels of factor columns per input, recorded before harmonizing turns
  # them into text
  input_levels <- lapply(data_frames, function(d) {
    lapply(Filter(is.factor, d), levels)
  })

  harmonized <- ._harmonize_factor_ids(sims, data_frames)
  data_frames <- harmonized$data_frames

  combined_data <- dplyr::bind_rows(lapply(data_frames, function(d) {
    d[] <- lapply(d, function(x) if (is.factor(x)) as.character(x) else x)
    d
  }))
  combined_data <- ._restore_factor_columns(combined_data, input_levels,
                                            harmonized$shared)

  # Merge metadata — all fields preserved as lists
  metas <- lapply(sims, function(s) s[["metadata"]])
  for (i in seq_along(metas)) {
    metas[[i]]$factor_mappings <- harmonized$mappings[[i]]
  }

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
    energy_blocks     = lapply(metas, `[[`, "energy_blocks"),
    endpoints         = lapply(metas, `[[`, "endpoints"),
    run_order         = lapply(metas, `[[`, "run_order"),
    ellmer_version    = lapply(metas, `[[`, "ellmer_version")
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

  # Flatten per-run data frames (energy_blocks, endpoints) to one entry per
  # run: a data frame, or NULL when the run has none.
  ._flatten_frames <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.null(el) || is.data.frame(el)) {
        result <- c(result, list(el))
      } else {
        result <- c(result, ._flatten_frames(el))
      }
    }
    result
  }

  # Flatten per-run vectors (run_order) to one entry per run.
  ._flatten_vectors <- function(x) {
    result <- vector("list", 0)
    for (el in x) {
      if (is.list(el)) {
        result <- c(result, ._flatten_vectors(el))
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
  combined_metadata$energy_blocks     <- ._flatten_frames(combined_metadata$energy_blocks)
  combined_metadata$endpoints         <- ._flatten_frames(combined_metadata$endpoints)
  combined_metadata$run_order         <- ._flatten_vectors(combined_metadata$run_order)
  combined_metadata$ellmer_version    <- ._flatten_metadata(combined_metadata$ellmer_version)
  combined_metadata$n_items           <- ._flatten_metadata(combined_metadata$n_items)
  # value_range: one rule (or NULL) per run. An input without any range has
  # no entry at all, so the number of runs comes from its call_args (one
  # argument list for a single run, a list of them for a combined input).
  combined_metadata$value_range <- do.call(c, lapply(metas, function(m) {
    ca <- m[["call_args"]]
    n_runs <- if (is.list(ca) && "prompt" %in% names(ca)) 1L else max(1L, length(ca))
    ._value_range_by_run(m, n_runs)
  }))
  # Without any range the field is left out, as in a single run
  if (all(vapply(combined_metadata$value_range, is.null, logical(1)))) {
    combined_metadata$value_range <- NULL
  }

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


#' Factor mappings of a result, merged over its runs
#'
#' @param sim A sim_result (single or combined).
#'
#' @return Named list of data frames (`id`, `level`), one per slimmed
#'   factor; for combined results the runs' mappings are merged.
#'
#' @keywords internal
._merged_factor_mappings <- function(sim) {
  fm <- sim[["metadata"]][["factor_mappings"]]
  if (length(fm) == 0) return(list())
  is_single <- all(vapply(fm, is.data.frame, logical(1)))
  runs <- if (is_single) list(fm) else fm
  merged <- list()
  for (run in runs) {
    for (fac in names(run)) {
      merged[[fac]] <- unique(rbind(merged[[fac]], run[[fac]]))
    }
  }
  merged
}

#' Give slimmed factor levels the same ID in every input
#'
#' Each input's factor columns hold IDs from its own mapping (`id` ->
#' `level`). The level texts of all inputs are collected in order of first
#' appearance; each text keeps the ID it has in the first input that uses
#' it, unless that ID is already taken by another text, in which case it
#' gets the next free `<factor>_<n>` ID. The data columns and the stored
#' mappings of every input are then rewritten to these shared IDs.
#'
#' @param sims List of sim_result objects.
#' @param data_frames List of their data frames (with `simulation_id`).
#'
#' @return A list with `data_frames` (rewritten) and `mappings` (one
#'   factor-mapping entry per input, in the same structure as the input's
#'   `metadata$factor_mappings`).
#'
#' @keywords internal
._harmonize_factor_ids <- function(sims, data_frames) {
  maps <- lapply(sims, ._merged_factor_mappings)
  original <- lapply(sims, function(s) s[["metadata"]][["factor_mappings"]])
  factors <- unique(unlist(lapply(maps, names)))
  # Only factors that were actually slimmed somewhere (ID differs from the
  # level text) need shared IDs; others keep their values and type.
  slimmed <- vapply(factors, function(fac) {
    any(vapply(maps, function(m) {
      !is.null(m[[fac]]) && any(m[[fac]]$id != m[[fac]]$level)
    }, logical(1)))
  }, logical(1))
  factors <- factors[slimmed]
  if (length(factors) == 0) {
    return(list(data_frames = data_frames, mappings = original, shared = list()))
  }

  shared <- list()
  for (fac in factors) {
    ids <- character(0)
    levels <- character(0)
    for (i in seq_along(sims)) {
      m <- maps[[i]][[fac]]
      if (is.null(m)) {
        # Not slimmed in this input: its column holds the level texts
        values <- unique(as.character(data_frames[[i]][[fac]]))
        m <- data.frame(id = values, level = values, stringsAsFactors = FALSE)
      }
      for (k in seq_len(nrow(m))) {
        if (m$level[k] %in% levels) next
        id <- m$id[k]
        if (id %in% ids) {
          n <- length(ids) + 1L
          while (paste0(fac, "_", n) %in% ids) n <- n + 1L
          id <- paste0(fac, "_", n)
        }
        ids <- c(ids, id)
        levels <- c(levels, m$level[k])
      }
    }
    shared[[fac]] <- data.frame(id = ids, level = levels, stringsAsFactors = FALSE)
  }

  for (i in seq_along(sims)) {
    for (fac in factors) {
      if (!fac %in% names(data_frames[[i]])) next
      m <- maps[[i]][[fac]]
      values <- as.character(data_frames[[i]][[fac]])
      text <- if (is.null(m)) values else m$level[match(values, m$id)]
      data_frames[[i]][[fac]] <- shared[[fac]]$id[match(text, shared[[fac]]$level)]
    }
  }

  # Stored mappings: per run, the shared IDs of the levels that run uses
  remap <- function(run_map) {
    if (length(run_map) == 0) return(run_map)
    for (fac in names(run_map)) {
      lv <- run_map[[fac]]$level
      run_map[[fac]] <- shared[[fac]][match(lv, shared[[fac]]$level), , drop = FALSE]
      rownames(run_map[[fac]]) <- NULL
    }
    run_map
  }
  mappings <- lapply(original, function(fm) {
    if (length(fm) == 0) return(fm)
    if (all(vapply(fm, is.data.frame, logical(1)))) remap(fm) else lapply(fm, remap)
  })

  list(data_frames = data_frames, mappings = mappings, shared = shared)
}

#' Turn columns that were factors in an input back into factors
#'
#' A column that is a factor in at least one input becomes a factor in the
#' combined data. Its levels are those of the inputs in run order (levels
#' of the first run first, new levels of later runs appended); for slimmed
#' columns with shared IDs (see [._harmonize_factor_ids()]) the order of the
#' shared IDs. Values from inputs where the column was text are added at
#' the end.
#'
#' @param combined_data The bound data frame (factor columns as text).
#' @param input_levels List with one element per input: a named list of the
#'   levels of its factor columns.
#' @param shared Named list of shared ID tables from
#'   [._harmonize_factor_ids()].
#'
#' @return `combined_data` with these columns as factors.
#'
#' @keywords internal
._restore_factor_columns <- function(combined_data, input_levels, shared) {
  cols <- unique(unlist(lapply(input_levels, names)))
  for (col in intersect(cols, names(combined_data))) {
    levels <- if (!is.null(shared[[col]])) {
      shared[[col]]$id
    } else {
      unique(unlist(lapply(input_levels, `[[`, col), use.names = FALSE))
    }
    values <- as.character(combined_data[[col]])
    levels <- unique(c(levels, setdiff(unique(values), c(levels, NA))))
    combined_data[[col]] <- factor(values, levels = levels)
  }
  combined_data
}
