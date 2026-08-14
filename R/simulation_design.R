#' Create a simulation design object
#'
#' Describes WHAT to run: the prompt template, stimuli items, models,
#' system prompts, experimental factors, and temperature settings.
#' This object is passed to [llm_simulation()] which adds the HOW
#' (iterations, provider, checkpoint settings, etc.).
#'
#' @param prompt A character string specifying the prompt structure, a
#'   character vector (concatenated into one string), or a path to a
#'   `.md` / `.txt` file containing the prompt. Placeholders use double
#'   braces, e.g. `item`, `scale`, `example`. The `item`
#'   placeholder is reserved and is automatically filled from the
#'   `items` argument.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `item` in the prompt during the simulation loop.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of one or more system prompts.
#' @param factors A named list where each name is a placeholder and each
#'   value is a character vector of levels.
#' @param temperature Numeric scalar in `[0, 2]` controlling output
#'   randomness. Default `1`.
#'
#' @return A `sim_design` S3 object containing a `design` data frame
#'   (one row per unique condition) and a `metadata` list with the
#'   original arguments.
#'
#' @examples
#' \dontrun{
#' design <- create_design(
#'   prompt = "Rate {{item}} on a scale of 1-5.",
#'   items = c("Item A", "Item B", "Item C"),
#'   models = c("llama3", "mistral"),
#'   system_prompt = "You are a helpful rater.",
#'   factors = list(style = c("formal", "informal")),
#'   temperature = 0.7
#' )
#' print(design)
#' show_prompts(design)
#' }
#'
#' @export
create_design <- function(prompt, items, models, system_prompt, factors = list(), temperature = 1) {
  prompt <- ._resolve_prompt(prompt)

  # Validate design-level inputs
  ._validate_design_inputs(prompt, items, models, system_prompt, factors, temperature)

  ._build_simulation_design(prompt, items, models, system_prompt, factors, temperature)
}

#' Validate sim_design inputs
#'
#' Checks that the prompt template, items, models, system prompts, factors,
#' and temperature are well-formed before building the design grid.
#'
#' @param template A resolved prompt template string.
#' @param items Character vector of stimuli.
#' @param models Character vector of model names.
#' @param system_prompt Character vector of system prompts.
#' @param factors Named list of factor levels.
#' @param temperature Numeric vector of temperature values.
#'
#' @return `invisible(NULL)` on success; raises an error on invalid input.
#'
#' @keywords internal
._validate_design_inputs <- function(template,
                                     items,
                                     models,
                                     system_prompt,
                                     factors,
                                     temperature) {
  checkmate::assertCharacter(template, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(items, min.len = 1, any.missing = FALSE)
  checkmate::assertList(factors, min.len = 0, names = "named")
  checkmate::assertCharacter(models, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(system_prompt, min.len = 1, any.missing = FALSE)
  checkmate::assertNumeric(temperature, any.missing = FALSE)

  ._check_reserved_keys(factors)
  ._check_placeholders(template, factors)

  invisible(NULL)
}

#' Construct a sim_design object (internal)
#'
#' @param prompt A resolved prompt template string.
#' @param items Character vector of stimuli to rate.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of system prompts.
#' @param factors A named list of factor levels.
#' @param temperature A numeric vector of temperature levels.
#'
#' @return A sim_design S3 object
#'
#' @keywords internal
._build_simulation_design <- function(prompt, items, models, system_prompt, factors, temperature) {
  design_grid <- ._build_condition_grid(items, models, system_prompt, factors, temperature)

  structure(
    list(
      design = design_grid,
      metadata = list(
        prompt            = prompt,
        items             = items,
        models            = models,
        system_prompt     = system_prompt,
        factors           = factors,
        temperature       = temperature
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
#'   `temperature`, factor columns, `model`), plus `item_text` and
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
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
print.sim_design <- function(x, ...) {
  design <- x[["design"]]
  meta <- x[["metadata"]]

  n_rows <- nrow(design)
  n_cols <- ncol(design)

  cat("sim_design object\n")
  cat(sprintf("  Number of conditions:  %d\n", n_rows))
  cat(sprintf("  Models:                %s\n", paste(meta$models, collapse = ", ")))
  cat(sprintf("  Items:                 %d\n", length(meta$items)))
  cat(sprintf("  System Prompts:        %d\n", length(meta$system_prompt)))
  cat(sprintf("  Temperature Settings:  %d\n", length(meta$temperature)))

  cat("  Factors: \n")
  factors <- meta$factors
  for (i in seq_along(factors)) {
  cat(sprintf("      %s:      %d levels\n", names(factors)[i], length(factors[[i]])))
  }

  invisible(x)
}

#' Show all resolved prompts for a sim_design object
#'
#' @param x A sim_design object
#' @param ... Unused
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
#' @return The object (invisibly)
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

#' Access columns of a sim_design object
#'
#' @param x A sim_design object
#' @param name A character string naming a column
#'
#' @return The column from the underlying data frame
#'
#' @export
`$.sim_design` <- function(x, name) {
  if (identical(name, "design")) return(x[["design"]])
  if (identical(name, "metadata")) return(x[["metadata"]])

  x[["design"]][[name]]
}

#' Plot a sim_design object
#'
#' Creates a bar chart showing the number of levels per design dimension
#' (models, items, system prompts, temperatures, and user-defined factors).
#'
#' @param x A sim_design object
#' @param orientation `"horizontal"` (default) or `"vertical"` to control
#'   the orientation of the bars.
#' @param ... Unused
#'
#' @return A ggplot2 object
#'
#' @export
plot.sim_design <- function(x, orientation = "horizontal", ...) {
  meta <- x[["metadata"]]

  dims <- c(
    items = length(meta$items),
    models = length(meta$models),
    system_prompt = length(meta$system_prompt),
    temperature = length(meta$temperature)
  )

  factors <- meta$factors
  if (length(factors) > 0) {
    for (nm in names(factors)) {
      dims[nm] <- length(factors[[nm]])
    }
  }

  df <- data.frame(
    dimension = names(dims),
    levels = as.integer(dims),
    row.names = NULL
  )

  n_dims <- nrow(df)
  color_values <- hcl(seq(0, 360, length.out = n_dims + 1)[1:n_dims],
                      c = 100, l = 65)

  p <- ggplot2::ggplot(df, ggplot2::aes(x = dimension, y = levels, fill = dimension)) +
    ggplot2::geom_col() +
    ggplot2::geom_text(
      ggplot2::aes(label = levels),
      hjust = -0.2
    ) +
    ggplot2::scale_fill_manual(values = color_values) +
    ggplot2::labs(
      title = "Simulation Design Overview",
      subtitle = sprintf("%d total conditions", nrow(x[["design"]])),
      x = "Dimension",
      y = "Number of levels",
      fill = "Dimension"
    ) +
    theme_simulation()

  if (orientation == "horizontal") {
    p <- p + ggplot2::coord_flip()
  }

  p
}


#' Build a condition grid from experimental factors and models
#'
#' Crosses all factor levels together with the model names, system
#' prompts, and temperature levels into a data frame where each row
#' is one unique condition.
#' @param items Character vector of stimuli to rate. Each item is
#'   substituted for `item` in the prompt during the simulation loop.
#' @param models A character vector of model names.
#' @param system_prompt A character vector of one or more system prompts.
#' @param factors A named list where each name is a placeholder and each
#'   value is a character vector of levels.
#' @param temperature A numeric vector of temperature levels to test.
#'
#' @return A data frame with one row per condition, including `condition_id`,
#'   `model`, `system_prompt`, `temperature`, and `item_id` (integer index into
#'   the items vector) columns.
#'
#' @keywords internal
._build_condition_grid <- function(items, models, system_prompt, factors, temperature) {
  all_factors <- c(
    list(
      item_id = seq_along(items),
      system_prompt = system_prompt,
      temperature = temperature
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


