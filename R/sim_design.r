#' Construct a sim_design object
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
#' @param temperature A numeric vector of temperature levels to test.
#'
#' @return A sim_design S3 object
#'
#' @keywords internal
._build_sim_design <- function(prompt, items, models, system_prompt, factors, temperature) {

  design_grid <- ._build_condition_grid(items, models, system_prompt, factors, temperature, 1)
  all_prompts <- ._generate_all_prompts(prompt, design_grid)
  design_grid$filled_prompt <- all_prompts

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

  ## ideas for improvement:
  ##   - flatten data frame for long strings (on demand)?
  ##   - create complete prompts already here and save as csv?
  ##   - maybe don't use ids and only flatten during print (unless otherwise stated?)
  ##       - max text argument replaces remainder of string with ...
  ##       - only replace during plotting and data analysis for better comprehension?
  ##   - fill_placeholders function does not need item -> only sim_design and prompt
  ##   - make show_prompts function part of build_sim_design, i.e., an extra column in the design matrix?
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
  for (i in 1:seq_along(factors)) {
  cat(sprintf("      %s:      %d levels\n", names(factors)[i], length(factors[[i]])))
  }

  invisible(x)
}

show_prompts <- function(x, ...) {
  UseMethod("show_prompts")
}

#' Show all prompts resulting from sim_design object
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
  all_prompts <- NULL
  for (i in seq_along(design)) {
    all_prompts <- c(
      all_prompts,
      ._fill_placeholders_new(meta$prompt, design[i,])
    )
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


