#' Construct a sim_design object
#'
#' @param data A data.frame with simulation results
#' @param call_args List of call arguments
#' @param call_args_hash hash of call arguments
#' @param sim_design The condition grid data frame
#' @param seeds The seed array
#' @param factor_mappings Named list of factor text-to-ID mappings (each element
#'   is a data frame with columns `id` and `level`)
#' @param start_time POSIXct start time
#' @param end_time POSIXct end time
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

  x[["data"]][[name]]
}


