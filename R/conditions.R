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
#' @return A data frame with one row per condition, including `model`,
#'   `system_prompt`, `temperature`, and `item_id` (integer index into
#'   the items vector) columns.
#'
#' @keywords internal
._build_condition_grid <- function(items, models, system_prompt, factors, temperature, n_iter) {
  all_factors <- c(
    list(
      iteration = seq_len(n_iter),
      item_id = seq_along(items),
      system_prompt = system_prompt,
      temperature = temperature
    ),
    factors,
    list(model = models) # models should be the last factor in the resulting grid
  )
  design_matrix <- expand.grid(all_factors, stringsAsFactors = FALSE)
  n_conditions <- nrow(design_matrix) / n_iter
  cbind(
    condition_id = rep(1:n_conditions, each = n_iter),
    design_matrix
  )
}

