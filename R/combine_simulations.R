#' Combine several results into one
#'
#' Puts the results of two or more runs into a single result, so you can
#' analyze them together. Use this when you ran a study in several parts,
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
#' **Server versions.** If the same model ran on different server versions
#' or with different model files in the runs (for providers that report
#' these, such as Ollama), you get a warning: differences between the runs
#' may then come from the software rather than the design.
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
#'   `combine_simulations(list(a, b))`. At least two are needed. Names given
#'   here, e.g. `combine_simulations(pilot = a, main = b)`, are used as IDs
#'   like `names` (which takes precedence).
#' @param force_join `TRUE` or `FALSE`. If `FALSE` (default), results with
#'   different columns give an error. If `TRUE`, all columns are kept and
#'   missing values are filled with `NA`. The `simulation_id` column does
#'   not count here, so a combined result can be combined with a new result
#'   without `force_join = TRUE`.
#'
#'   Different columns usually mean different response schemas or factors,
#'   i.e. runs that measured different things. With `force_join = TRUE`
#'   they are combined anyway, so check that the runs are comparable before
#'   analyzing them together, and group by `simulation_id` where they are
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
  sims <- ._as_sim_result_list(list(...))
  # Names of the inputs, e.g. combine_simulations(pilot = a, main = b), are
  # only used as IDs; kept on the list, they would end up in the metadata
  input_names <- names(sims)
  sims <- unname(sims)

  # Inputs from an earlier combine_simulations() or extend_simulation()
  # already carry a simulation_id; only the others get a new one
  has_sim_id <- vapply(sims, function(s) "simulation_id" %in% names(s[["data"]]),
                       logical(1))
  if (is.null(names) && !is.null(input_names) && any(!has_sim_id) &&
      all(nzchar(input_names[!has_sim_id]))) {
    names <- input_names[!has_sim_id]
  }
  names <- ._new_simulation_ids(sims[has_sim_id], sum(!has_sim_id), names)
  tagged <- ._tag_simulation_ids(sims, has_sim_id, names)

  ._check_same_columns(sims, tagged$labels, force_join)
  bound <- ._bind_simulation_data(sims, tagged$data_frames)

  metadata <- ._combine_metadata(sims, bound$mappings, tagged$run_ids)
  ._warn_server_differences(metadata)
  structure(list(data = bound$data, metadata = metadata), class = "sim_result")
}

#' Warn when a model ran on different servers or model files across runs
#'
#' The same model in two runs of a combined result should come from the
#' same server version and the same model files; otherwise differences
#' between the runs may come from the software rather than the design. Only
#' values that the provider reports (e.g. Ollama) are compared.
#'
#' @param metadata Metadata of the combined result.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_server_differences <- function(metadata) {
  table <- ._endpoint_table(metadata$endpoints, metadata$simulation_ids)
  if (is.null(table) || !"run" %in% names(table)) return(invisible(NULL))
  # One line per kind of difference, with the models it concerns
  difference <- character(0)
  model <- character(0)
  for (key in unique(paste(table$model, table$provider))) {
    rows <- table[paste(table$model, table$provider) == key, , drop = FALSE]
    for (field in c("server_version", "model_digest")) {
      known <- rows[!is.na(rows[[field]]), , drop = FALSE]
      if (length(unique(known[[field]])) < 2) next
      shown <- if (field == "model_digest") substr(known[[field]], 1, 12) else known[[field]]
      difference <- c(difference, paste(
        if (field == "server_version") paste(rows$provider[1], "server") else "model digest",
        paste0(shown, " (", known$run, ")", collapse = ", ")))
      model <- c(model, rows$model[1])
    }
  }
  lines <- vapply(unique(difference), function(d) {
    paste0(d, ": ", paste(model[difference == d], collapse = ", "))
  }, character(1), USE.NAMES = FALSE)
  if (length(lines) > 0) {
    warning("The combined runs used different server versions or model files for ",
            "the same model, so differences between the runs may come from the ",
            "software rather than the design:\n",
            paste0("  ", lines, collapse = "\n"), call. = FALSE)
  }
  invisible(NULL)
}

#' The inputs of combine_simulations() as a list of results
#'
#' Accepts separate results or one list of them, and checks that there
#' are at least two and that each is a `sim_result`.
#'
#' @param sims `list(...)` of [combine_simulations()].
#'
#' @return List of `sim_result` objects.
#'
#' @noRd
._as_sim_result_list <- function(sims) {
  # combine_simulations(list(a, b))
  if (length(sims) == 1 && all(vapply(sims[[1]], inherits, logical(1), what = "sim_result"))) {
    sims <- sims[[1]]
  }
  if (length(sims) < 2) {
    stop("At least two sim_result objects are required.", call. = FALSE)
  }
  for (i in seq_along(sims)) {
    if (!inherits(sims[[i]], "sim_result")) {
      stop("Input ", i, " is of class '", class(sims[[i]])[1], "', not a sim_result. ",
           "Pass results of llm_simulation(), combine_simulations() or ",
           "extend_simulation().", call. = FALSE)
    }
  }
  sims
}

#' simulation_id values for inputs that do not have one yet
#'
#' Without `names`, the IDs are `"simulation_<n>"`, continuing after the
#' highest number already used by the inputs that carry IDs, so chained
#' combines never repeat an ID.
#'
#' @param tagged_sims The inputs that already carry a `simulation_id`.
#' @param n_new Number of inputs without one.
#' @param names The `names` argument of [combine_simulations()].
#'
#' @return Character vector of length `n_new`.
#'
#' @noRd
._new_simulation_ids <- function(tagged_sims, n_new, names) {
  if (!is.null(names)) {
    checkmate::assertCharacter(names, len = n_new, any.missing = FALSE)
    return(names)
  }
  if (n_new == 0) return(character(0))
  existing <- unlist(lapply(tagged_sims, function(s) unique(s[["data"]]$simulation_id)))
  existing <- existing[grepl("^simulation_\\d+$", existing)]
  nums <- as.integer(sub("^simulation_(\\d+)$", "\\1", existing))
  next_id <- if (length(nums) > 0) max(nums) + 1L else 1L
  paste0("simulation_", seq(next_id, length.out = n_new))
}

#' simulation_id for a run added to data that already carries IDs
#'
#' `extend_simulation()` uses this to name the new run. The number follows
#' the highest `simulation_<n>` already present; custom names (e.g. from
#' `combine_simulations(names = ...)`) do not take part in the number
#' sequence, and with no numeric ID at all the new ID is numbered by count.
#'
#' @param data Result data frame, with or without a `simulation_id` column;
#'   without one, the new run is `"simulation_2"` (the base run is 1).
#'
#' @return A single ID (character).
#'
#' @noRd
._next_simulation_id <- function(data) {
  if (!"simulation_id" %in% names(data)) return("simulation_2")
  existing_ids <- as.character(unique(data$simulation_id))
  # Only IDs of the form "simulation_<digits>" take part in the numeric
  # sequence. Filter before as.integer() so non-matching names do not
  # trigger a "NAs introduced by coercion" warning.
  matches <- existing_ids[grepl("^simulation_\\d+$", existing_ids)]
  if (length(matches) > 0) {
    numeric_ids <- as.integer(sub("^simulation_(\\d+)$", "\\1", matches))
    next_id <- max(numeric_ids) + 1L
  } else {
    next_id <- length(existing_ids) + 1L
  }
  paste0("simulation_", next_id)
}

#' Add the simulation_id column to the data of every input
#'
#' Inputs without IDs get the next of `names`. Inputs with IDs keep them,
#' unless an earlier input already used one of them; then their numbered
#' IDs are shifted to continue after the IDs used so far (see
#' `._shift_sim_ids()`). The first input to use an ID always keeps it.
#'
#' @param sims List of `sim_result` objects.
#' @param has_sim_id Logical, one per input: does it carry IDs already?
#' @param names IDs for the inputs without one, in input order.
#'
#' @return A list with `data_frames` (the data of each input with
#'   `simulation_id`), `run_ids` (per input, a list of the IDs of its runs,
#'   in the order of its `call_args`) and `labels` (per input, a label for
#'   error messages).
#'
#' @noRd
._tag_simulation_ids <- function(sims, has_sim_id, names) {
  n_sims <- length(sims)
  data_frames <- vector("list", n_sims)
  run_ids <- vector("list", n_sims)
  labels <- character(n_sims)
  used_ids <- character(0)
  new_idx <- 1L

  for (i in seq_len(n_sims)) {
    df <- sims[[i]][["data"]]
    if (has_sim_id[i]) {
      # IDs of the runs of this input, aligned with its (flattened)
      # call_args; without the stored mapping, the order of first appearance
      # in the data (the order the flattened call_args follow)
      ids <- sims[[i]][["metadata"]]$simulation_ids
      if (is.null(ids)) ids <- as.list(df$simulation_id[!duplicated(df$simulation_id)])
      if (length(intersect(unique(df$simulation_id), used_ids)) > 0) {
        all_ids <- unique(c(unique(df$simulation_id), unlist(ids)))
        id_map <- stats::setNames(._shift_sim_ids(all_ids, used_ids), all_ids)
        df$simulation_id <- unname(id_map[df$simulation_id])
        ids <- lapply(ids, function(id) unname(id_map[id]))
      }
      labels[i] <- paste0("<combined: ", paste(unique(df$simulation_id), collapse = ", "), ">")
      used_ids <- c(used_ids, unique(df$simulation_id))
    } else {
      assigned <- names[new_idx]
      new_idx <- new_idx + 1L
      if (assigned %in% used_ids) {
        stop("The simulation_id '", assigned, "' (from names) is already ",
             "used by another input. Use a distinct name.", call. = FALSE)
      }
      df$simulation_id <- assigned
      ids <- list(assigned)
      labels[i] <- assigned
      used_ids <- c(used_ids, assigned)
    }
    data_frames[[i]] <- df
    run_ids[[i]] <- ids
  }

  # Defensive net: no duplicate simulation_id values may survive
  all_assigned <- unlist(lapply(data_frames, function(d) unique(d$simulation_id)))
  dup_ids <- all_assigned[duplicated(all_assigned)]
  if (length(dup_ids) > 0) {
    stop("Combining would produce duplicate simulation_id value(s): ",
         paste(unique(dup_ids), collapse = ", "), ". This should not happen; ",
         "please report it as a bug.", call. = FALSE)
  }

  list(data_frames = data_frames, run_ids = run_ids, labels = labels)
}

#' Stop if the inputs have different columns (unless force_join)
#'
#' The `simulation_id` column is not compared: it is managed by
#' [combine_simulations()], so a combined result can be combined with a new
#' one without `force_join`.
#'
#' @param sims List of `sim_result` objects.
#' @param labels Label of each input for the message.
#' @param force_join The `force_join` argument of [combine_simulations()].
#'
#' @return `invisible(NULL)`; an error listing the missing columns per input.
#'
#' @noRd
._check_same_columns <- function(sims, labels, force_join) {
  cols <- lapply(sims, function(s) setdiff(names(s[["data"]]), "simulation_id"))
  if (force_join || length(unique(lapply(cols, sort))) == 1) return(invisible(NULL))

  all_cols <- unique(unlist(cols))
  missing_info <- character()
  for (i in seq_along(sims)) {
    lacking <- setdiff(all_cols, cols[[i]])
    if (length(lacking) > 0) {
      missing_info <- c(missing_info,
                        paste0("  ", labels[i], ": missing ", paste(lacking, collapse = ", ")))
    }
  }
  stop(
    "Input simulations have different column sets.\n",
    "Use force_join = TRUE to combine anyway (missing columns will be NA).\n",
    paste(missing_info, collapse = "\n"),
    call. = FALSE
  )
}

#' Bind the data of all inputs into one table
#'
#' Slimmed factor IDs are assigned per run, so the same ID can stand for
#' different level texts in different runs; every level text first gets one
#' ID across all inputs (`._harmonize_factor_ids()`). The rows are bound as
#' text, and the design columns are turned back into factors with their
#' levels merged in run order (`._restore_factor_columns()`).
#'
#' @param sims List of `sim_result` objects.
#' @param data_frames Their data, with `simulation_id`.
#'
#' @return A list with `data` (the combined table) and `mappings` (the
#'   harmonized factor mappings, one per input).
#'
#' @noRd
._bind_simulation_data <- function(sims, data_frames) {
  # Levels of the factor columns, recorded before harmonizing turns them into text
  input_levels <- lapply(data_frames, function(d) lapply(Filter(is.factor, d), levels))
  harmonized <- ._harmonize_factor_ids(sims, data_frames)

  as_text <- function(d) {
    d[] <- lapply(d, function(x) if (is.factor(x)) as.character(x) else x)
    d
  }
  frames <- lapply(harmonized$data_frames, as_text)
  data <- tryCatch(dplyr::bind_rows(frames), error = function(e) {
    stop(._incompatible_columns_message(frames, sims), call. = FALSE)
  })
  list(data = ._restore_factor_columns(data, input_levels, harmonized$shared),
       mappings = harmonized$mappings)
}

#' Error message for columns whose types cannot be combined
#'
#' `dplyr::bind_rows()` cannot bind, for example, a numeric column of one
#' run with a text column of the same name in another. This names those
#' columns and their type in every run.
#'
#' @param frames Data of the runs, factor columns already turned into text.
#' @param sims The `sim_result` objects (for the run IDs).
#'
#' @return Character scalar.
#'
#' @noRd
._incompatible_columns_message <- function(frames, sims) {
  kind <- function(x) {
    if (is.numeric(x)) "number" else if (is.logical(x)) "TRUE/FALSE"
    else if (is.character(x)) "text" else class(x)[1]
  }
  run_ids <- vapply(frames, function(d) {
    if ("simulation_id" %in% names(d)) as.character(d$simulation_id[1]) else "?"
  }, character(1))
  cols <- unique(unlist(lapply(frames, names)))
  lines <- character(0)
  for (col in cols) {
    has <- vapply(frames, function(d) col %in% names(d), logical(1))
    kinds <- vapply(frames[has], function(d) kind(d[[col]]), character(1))
    if (length(unique(kinds)) > 1) {
      lines <- c(lines, paste0(col, ": ", paste0(kinds, " (", run_ids[has], ")", collapse = ", ")))
    }
  }
  paste0("The results cannot be combined: these columns hold different kinds ",
         "of values in different runs:\n", paste0("  ", lines, collapse = "\n"),
         "\nRename the column in one of the results, or convert it.")
}

#' How each metadata field is merged by combine_simulations()
#'
#' One entry per metadata field of a single run. Every field of a result of
#' [llm_simulation()] must be listed here, otherwise it is lost when results
#' are combined (a test checks this). The rule says how the values of the
#' inputs become one entry per run:
#' * `"join"`: the values of all runs are joined into one vector (seeds);
#' * `"plain"`: one plain value per run; a combined input contributes a list
#'   of them, which is spliced in (`._flatten_one_level()`);
#' * a function: the field holds structured entries (lists, data frames,
#'   calls). The function recognizes the entry of one run; lists that are
#'   not such an entry come from a combined input and are opened
#'   (`._flatten_runs()`).
#'
#' `simulation_ids`, `value_range` and the criterion fields are merged
#' separately in `._combine_metadata()`.
#'
#' @format A named list of rules.
#' @noRd
._metadata_layout <- local({
  is_frame <- function(el) is.null(el) || is.data.frame(el)
  # A run's entry is a plain vector, never a list, so every list is the
  # entries of a combined input and is opened
  no_list_entry <- function(el) FALSE
  list(
    call            = function(el) is.null(el) || is.language(el),
    # called through a function: the helper is defined in a file loaded later
    call_args       = function(el) ._is_run_call_args(el),
    call_args_hash  = "plain",
    condition_grid  = function(el) is.data.frame(el) && "condition_id" %in% names(el),
    seeds           = "join",
    start_time      = "plain",
    end_time        = "plain",
    total_seconds   = "plain",
    package_version = "plain",
    r_version       = "plain",
    session_info    = function(el) is.list(el) && "platform" %in% names(el),
    factor_mappings = function(el) {
      is.list(el) && (length(el) == 0 || all(vapply(el, is.data.frame, logical(1))))
    },
    n_items         = "plain",
    energy_blocks   = is_frame,
    endpoints       = is_frame,
    run_order       = no_list_entry,
    ellmer_version  = "plain"
  )
})

#' Metadata of a combined result
#'
#' Most fields become lists with one entry per run, in run order; the seeds
#' are joined into one vector. Fields of an input that is itself a
#' combined result are already such lists and are flattened, so that every
#' field has one entry per run (see `._flatten_runs()`).
#'
#' @param sims List of `sim_result` objects.
#' @param mappings Harmonized factor mappings, one per input.
#' @param run_ids Per input, the list of its runs' `simulation_id` values.
#'
#' @return The metadata list.
#'
#' @noRd
._combine_metadata <- function(sims, mappings, run_ids) {
  metas <- lapply(sims, function(s) s[["metadata"]])
  for (i in seq_along(metas)) {
    metas[[i]]$factor_mappings <- mappings[[i]]
  }
  per_input <- function(field) lapply(metas, `[[`, field)

  combined <- list()
  for (field in names(._metadata_layout)) {
    rule <- ._metadata_layout[[field]]
    values <- per_input(field)
    if (identical(rule, "join")) {
      # [<- keeps the field even when it is NULL, as list() would
      combined[field] <- list(do.call(c, values))
    } else if (identical(rule, "plain")) {
      combined[[field]] <- ._flatten_one_level(values)
    } else {
      combined[[field]] <- ._flatten_runs(values, rule)
    }
  }
  # The i-th entry is the simulation_id of the run described by the i-th
  # call_args entry, so print.sim_result() and others do not depend on the
  # row order of the data
  combined$simulation_ids <- do.call(c, run_ids)
  if (length(combined$simulation_ids) != length(combined$call_args)) {
    stop("Combining gave ", length(combined$simulation_ids), " simulation IDs for ",
         length(combined$call_args), " runs. This should not happen; please report ",
         "it as a bug.", call. = FALSE)
  }

  combined$value_range <- ._combined_value_range(metas)

  # Criterion columns: the union over all inputs; renames as a list
  crit_cols <- Filter(Negate(is.null), per_input("criterion_cols"))
  if (length(crit_cols) > 0) combined$criterion_cols <- Reduce(union, crit_cols)
  crit_renames <- Filter(Negate(is.null), per_input("criterion_col_renames"))
  if (length(crit_renames) > 0) combined$criterion_col_renames <- crit_renames

  combined
}

#' Flatten a metadata field to one entry per run
#'
#' Walks the field recursively and keeps every element that is the entry
#' of one run (as recognized by `is_run`) or not a list; other lists are
#' entries of a combined input and are opened.
#'
#' @param x The field: a list with one element per input.
#' @param is_run Function that returns `TRUE` for the entry of one run.
#'
#' @return List with one entry per run.
#'
#' @noRd
._flatten_runs <- function(x, is_run) {
  out <- list()
  for (el in x) {
    out <- c(out, if (is_run(el) || !is.list(el)) list(el) else ._flatten_runs(el, is_run))
  }
  out
}

#' Flatten a metadata field with one plain value per run by one level
#'
#' Inputs that are themselves combined contribute a list of values; these
#' are spliced in, so the field has one value per run.
#'
#' @param x The field: a list with one element per input.
#'
#' @return List with one value per run.
#'
#' @noRd
._flatten_one_level <- function(x) {
  is_list <- vapply(x, is.list, logical(1))
  if (all(is_list)) return(unlist(x, recursive = FALSE))
  if (!any(is_list)) return(x)
  out <- list()
  for (el in x) {
    out <- c(out, if (is.list(el)) el else list(el))
  }
  out
}

#' value_range of a combined result
#'
#' One rule (or `NULL`) per run. An input without any range has no entry at
#' all, so the number of its runs comes from its `call_args` (one argument
#' list for a single run, a list of them for a combined input).
#'
#' @param metas Metadata of the inputs.
#'
#' @return List with one entry per run, or `NULL` if no run has a range.
#'
#' @noRd
._combined_value_range <- function(metas) {
  ranges <- do.call(c, lapply(metas, function(m) {
    ._value_range_by_run(m, max(1L, length(._call_args_by_run(m[["call_args"]]))))
  }))
  if (all(vapply(ranges, is.null, logical(1)))) NULL else ranges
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
#' @noRd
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
#' @noRd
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
#' @return A list with `data_frames` (rewritten), `mappings` (one
#'   factor-mapping entry per input, in the same structure as the input's
#'   `metadata$factor_mappings`) and `shared` (the label-to-text table per
#'   slimmed column across all inputs, used by `._restore_factor_columns()`
#'   to rebuild the factor levels).
#'
#' @noRd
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
#' columns with shared IDs (see `._harmonize_factor_ids()`) the order of the
#' shared IDs. Values from inputs where the column was text are added at
#' the end.
#'
#' @param combined_data The bound data frame (factor columns as text).
#' @param input_levels List with one element per input: a named list of the
#'   levels of its factor columns.
#' @param shared Named list of shared ID tables from
#'   `._harmonize_factor_ids()`.
#'
#' @return `combined_data` with these columns as factors.
#'
#' @noRd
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
