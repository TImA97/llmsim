#' Create a simulation design object
#'
#' Describes WHAT to run: the prompt template, stimuli items, models,
#' system prompts, and experimental factors.
#' This object is passed to [llm_simulation()] which adds the HOW
#' (iterations, provider, checkpoint settings, etc.).
#'
#' @param prompt A character string specifying the prompt structure, a
#'   character vector (concatenated into one string), or a path to a
#'   `.md` / `.txt` file containing the prompt. Placeholders use double
#'   braces, e.g. `{{item}}`, `{{scale}}`, `{{example}}`. The `item`
#'   placeholder is reserved and is automatically filled from the
#'   `items` argument; `model` and `system_prompt` are filled from the
#'   design. Any other placeholder must be defined in `factors`.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `item` in the prompt during the simulation loop.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of one or more system prompts.
#' @param factors A named list where each name is a placeholder and each
#'   value is a character vector of levels. Factor names must not collide
#'   with any built-in condition-grid or result column — `item`,
#'   `condition_id`, `simulation_id`, `model`, `system_prompt`,
#'   `temperature`, `item_id`, `iteration`, `number_of_retries`,
#'   `iteration_start_time`, `duration_ms`, `tokens_in`, `tokens_out`,
#'   `cost_usd`, `energy_kwh_share`, `failure_reason`, `raw_response`, and `seed` are reserved
#'   (they collide with managed result columns) and cannot be used as
#'   factor names. Note that `temperature` is *not* a fillable placeholder
#'   — it is a per-call result column set by the simulation (via
#'   `ellmer_params`), so `{{temperature}}` is neither a valid factor nor
#'   a valid placeholder.
#'
#' @return A `sim_design` S3 object containing a `design` data frame
#'   (one row per unique condition) and a `metadata` list with the
#'   original arguments.
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. Answer in a {{style}} tone.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = c("llama3.1:8b", "mistral"),
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c("formal", "casual"))
#' )
#' print(design)
#' show_prompts(design)
#' }
#'
#' @export
create_design <- function(prompt, items, models, system_prompt, factors = list()) {
  prompt <- ._resolve_prompt(prompt)

  # Validate design-level inputs
  ._validate_design_inputs(prompt, items, models, system_prompt, factors)

  ._build_simulation_design(prompt, items, models, system_prompt, factors)
}

#' Validate sim_design inputs
#'
#' Checks that the prompt template, items, models, system prompts, and
#' factors are well-formed before building the design grid.
#'
#' @param template A resolved prompt template string.
#' @param items Character vector of stimuli.
#' @param models Character vector of model names.
#' @param system_prompt Character vector of system prompts.
#' @param factors Named list of factor levels.
#'
#' @return `invisible(NULL)` on success; raises an error on invalid input.
#'
#' @keywords internal
._validate_design_inputs <- function(template,
                                     items,
                                     models,
                                     system_prompt,
                                     factors) {
  checkmate::assertCharacter(template, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(items, min.len = 1, any.missing = FALSE)
  checkmate::assertList(factors, min.len = 0, names = "named")
  checkmate::assertCharacter(models, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(system_prompt, min.len = 1, any.missing = FALSE)
  ._check_reserved_keys(factors)
  ._check_placeholders(template, factors)

  # Factor levels must be unique within each factor. Duplicated levels would
  # collapse onto the first match during slimming (match(value, levels)) while
  # factor_labels assigns distinct IDs, producing inconsistent result rows.
  for (nm in names(factors)) {
    lv <- factors[[nm]]
    dups <- lv[duplicated(lv)]
    if (length(dups) > 0) {
      stop(sprintf(
        "Factor '%s' contains duplicated levels: %s. Levels must be unique.",
        nm, paste(dups, collapse = ", ")
      ), call. = FALSE)
    }
  }

  # Without {{item}} every item gets the same prompt.
  if (!"item" %in% ._extract_placeholders(template)) {
    warning("The prompt does not contain {{item}}, so all items receive the ",
            "same prompt.", call. = FALSE)
  }

  # A factor that the prompt never uses produces identical prompts for all
  # of its levels, i.e. repeated conditions rather than different ones.
  unused <- setdiff(names(factors), ._extract_placeholders(template))
  if (length(unused) > 0) {
    warning("Factor(s) ", paste(unused, collapse = ", "), " do not appear as ",
            "{{placeholder}} in the prompt. Their levels produce identical ",
            "prompts, so the conditions only repeat each other.", call. = FALSE)
  }

  # Placeholders are filled in the prompt only, never in system prompts.
  sys_placeholders <- unique(unlist(lapply(system_prompt, ._extract_placeholders)))
  if (length(sys_placeholders) > 0) {
    warning("system_prompt contains {{", paste(sys_placeholders, collapse = "}}, {{"),
            "}}. Placeholders are only filled in the prompt; system prompts are ",
            "sent as written. To vary the system prompt, pass several system ",
            "prompts as a vector.", call. = FALSE)
  }

  for (arg in c("items", "models", "system_prompt")) {
    values <- get(arg)
    if (anyDuplicated(values)) {
      warning(arg, " contains duplicated values: ",
              paste(unique(values[duplicated(values)]), collapse = ", "),
              ". Each duplicate is run as a separate entry.", call. = FALSE)
    }
  }

  invisible(NULL)
}

#' Construct a sim_design object (internal)
#'
#' @param prompt A resolved prompt template string.
#' @param items Character vector of stimuli to rate.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of system prompts.
#' @param factors A named list of factor levels.
#'
#' @return A sim_design S3 object
#'
#' @keywords internal
._build_simulation_design <- function(prompt, items, models, system_prompt, factors) {
  design_grid <- ._build_condition_grid(items, models, system_prompt, factors)

  # Pre-generate factor labels at design time so print() and slimming share
  # the same authoritative source. Uses provided names when available,
  # falls back to generated IDs.
  factor_labels <- list()
  for (nm in names(factors)) {
    fac_vec <- factors[[nm]]
    if (!is.null(names(fac_vec)) && all(nzchar(names(fac_vec)))) {
      factor_labels[[nm]] <- names(fac_vec)
    } else {
      factor_labels[[nm]] <- paste0(nm, "_", seq_along(fac_vec))
    }
  }

  structure(
    list(
      design = design_grid,
      metadata = list(
        prompt            = prompt,
        items             = items,
        models            = models,
        system_prompt     = system_prompt,
        factors           = factors,
        factor_labels    = factor_labels
      )
    ),
    class = "sim_design"
  )
}

#' Expand a sim_design object with resolved item text and prompts
#'
#' Takes a `sim_design` object and returns its condition grid enriched with
#' the actual item text and optionally the fully resolved prompt for each row.
#'
#' @param design A `sim_design` object as returned by [create_design()].
#' @param include_prompts Logical. If `TRUE` (default), adds a `filled_prompt`
#'   column with the complete prompt after placeholder substitution.
#'
#' @return A data frame with one row per condition. Columns include all
#'   original design columns (`condition_id`, `item_id`, `system_prompt`,
#'   factor columns, `model`), plus `item_text` and
#'   optionally `filled_prompt`.
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5. {{example}}",
#'   items = c("happy day", "dark cloud"),
#'   models = c("llama3"),
#'   system_prompt = "You are a helpful assistant.",
#'   factors = list(example = c("", "Examples: vacation is 5."))
#' )
#' expand_design(design)
#' }
#'
#' @export
expand_design <- function(design, include_prompts = TRUE) {
  checkmate::assertClass(design, "sim_design")
  checkmate::assertLogical(include_prompts, len = 1)

  df <- design$design
  df$item_text <- design$metadata$items[df$item_id]

  if (include_prompts) {
    df$filled_prompt <- ._generate_all_prompts(
      design$metadata$prompt, df, design$metadata$items
    )
  }

  df
}

#' Write the expanded design grid to a CSV file
#'
#' Convenience wrapper around [expand_design()] that saves the result
#' to a CSV file.
#'
#' @param design A `sim_design` object as returned by [create_design()].
#' @param path File path for the output CSV.
#' @param include_prompts Logical. If `TRUE` (default), includes the
#'   `filled_prompt` column.
#'
#' @return The `path` (invisibly)
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5.",
#'   items = c("happy day", "dark cloud"),
#'   models = c("llama3"),
#'   system_prompt = "You are a helpful assistant."
#' )
#' write_design_csv(design, path = "my_design.csv")
#' }
#'
#' @importFrom utils write.csv
#' @export
write_design_csv <- function(design, path, include_prompts = TRUE) {
  checkmate::assertCharacter(path, len = 1, any.missing = FALSE)

  df <- expand_design(design, include_prompts = include_prompts)
  write.csv(df, path, row.names = FALSE)

  invisible(path)
}


#' Print a sim_design object
#'
#' @param x A sim_design object
#' @param max_labels Integer. Maximum number of factor labels to display
#'   per factor. If a factor has more levels, only the first `max_labels`
#'   are shown followed by `...`. Default `10`.
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
print.sim_design <- function(x, max_labels = 10, ...) {
  design <- x[["design"]]
  meta <- x[["metadata"]]

  n_rows <- nrow(design)
  n_cols <- ncol(design)

  cat("sim_design object\n")
  summary_lines <- list(
    c("Number of conditions", n_rows),
    c("Models", paste(meta$models, collapse = ", ")),
    c("Items", length(meta$items)),
    c("System Prompts", length(meta$system_prompt))
  )
  # Pad the labels so the values line up, even with long model lists.
  label_w <- max(vapply(summary_lines, function(l) nchar(l[1]), integer(1)))
  for (line in summary_lines) {
    cat(sprintf("  %-*s: %s\n", label_w, line[1], line[2]))
  }

  cat("  Factors: \n")
  labels <- meta$factor_labels
  if (length(labels) > 0) {
    # Pad factor names so the "levels" values line up.
    name_w <- max(vapply(names(labels), nchar, integer(1)))
    for (i in seq_along(labels)) {
      nm <- names(labels)[i]
      lbls <- labels[[i]]
      if (length(lbls) <= max_labels) {
        levels_txt <- paste(lbls, collapse = ", ")
      } else {
        levels_txt <- paste0(paste(lbls[1:max_labels], collapse = ", "), "...")
      }
      cat(sprintf("      %-*s: %d levels: %s\n", name_w, nm, length(lbls), levels_txt))
    }
  }

  invisible(x)
}

#' Show all resolved prompts for a sim_design object
#'
#' Fills the prompt template for every row of the condition grid, so the
#' exact text sent to the models can be checked before running a
#' simulation.
#'
#' @param x A sim_design object
#' @param ... Unused
#'
#' @return A character vector of filled prompts (see
#'   [show_prompts.sim_design()]).
#'
#' @export
show_prompts <- function(x, ...) {
  UseMethod("show_prompts")
}

#' @rdname show_prompts
#'
#' @param x A sim_design object
#' @param ... Unused
#'
#' @return A character vector of filled prompts, one per row of the
#'   condition grid (i.e., one per model x system prompt x item x
#'   factor-level combination). The object itself is not modified.
#'
#' @export
show_prompts.sim_design <- function(x, ...) {
  design <- x[["design"]]
  meta <- x[["metadata"]]
  items <- meta$items
  n <- nrow(design)
  all_prompts <- character(n)
  for (i in seq_len(n)) {
    row <- design[i, ]
    row$item <- items[row$item_id]
    all_prompts[i] <- ._fill_placeholders(meta$prompt, row)
  }
  all_prompts
}

#' Access parts of a sim_design object
#'
#' `design$design` and `design$metadata` return the condition grid and the
#' metadata list. Any other name returns the matching column of the
#' condition grid (e.g. `design$model`, one value per condition) or, if
#' there is no such column, the matching metadata element (e.g.
#' `design$models`, `design$items`, `design$prompt`, `design$factors`).
#'
#' @param x A sim_design object
#' @param name A character string naming a column or metadata element
#'
#' @return The column or metadata element, or `NULL` if neither exists.
#'
#' @export
`$.sim_design` <- function(x, name) {
  if (identical(name, "design")) return(x[["design"]])
  if (identical(name, "metadata")) return(x[["metadata"]])

  if (name %in% names(x[["design"]])) {
    return(x[["design"]][[name]])
  }
  x[["metadata"]][[name]]
}

#' Build a condition grid from experimental factors and models
#'
#' Crosses all factor levels together with the model names and system
#' prompts into a data frame where each row is one unique condition.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `item` in the prompt during the simulation loop.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of one or more system prompts.
#' @param factors A named list where each name is a placeholder and each
#'   value is a character vector of levels.
#'
#' @return A data frame with one row per condition, including `condition_id`,
#'   `model`, `system_prompt`, and `item_id` (integer index into
#'   the items vector) columns.
#'
#' @keywords internal
._build_condition_grid <- function(items, models, system_prompt, factors) {
  all_factors <- c(
    list(
      item_id = seq_along(items),
      system_prompt = system_prompt
    ),
    factors,
    list(model = models) # models should be the last factor in the resulting grid
  )
  design_matrix <- expand.grid(all_factors, stringsAsFactors = FALSE)
  cbind(
    condition_id = seq_len(nrow(design_matrix)),
    design_matrix
  )
}

#' Expand a base condition grid by replicating each row for multiple iterations.
#'
#' Takes a condition grid (as produced by [._build_condition_grid()]) and
#' duplicates each row `iterations` times, inserting an `iteration` column as
#' the second column (right after `condition_id`).
#'
#' @param base_grid A data frame with a `condition_id` column as the first
#'   column, followed by condition columns.
#' @param iterations Integer >= 1. Number of iterations per condition.
#'
#' @return A data frame with `nrow(base_grid) * iterations` rows. The
#'   `iteration` column is inserted as the second column.
#'
#' @keywords internal
._extend_grid_with_iterations <- function(base_grid, iterations) {
  reps <- rep(1:nrow(base_grid), each = iterations)
  out  <- base_grid[reps, , drop = FALSE]
  # Reset row names
  rownames(out) <- NULL
  # Insert iteration column after condition_id
  cbind(out[, 1, drop = FALSE],
        iteration = rep(seq_len(iterations), times = nrow(base_grid)),
        out[, -1, drop = FALSE]
  )
}


