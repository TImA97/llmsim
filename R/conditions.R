#' Build a condition grid from experimental factors and models
#'
#' Crosses all factor levels together with the model names, system
#' prompts, and temperature levels into a data frame where each row
#' is one unique condition.
#'
#' @param models A character vector of model names.
#' @param system_prompt A character vector of one or more system prompts.
#' @param factors A named list where each name is a placeholder and each
#'   value is a character vector of levels.
#' @param temperature A numeric vector of temperature levels to test.
#'
#' @return A data frame with one row per condition, including `model`,
#'   `system_prompt`, and `temperature` columns.
#'
#' @keywords internal
._build_condition_grid <- function(models, system_prompt, factors, temperature) {
  all_factors <- c(list(model = models, system_prompt = system_prompt, temperature = temperature), factors)
  expand.grid(all_factors, stringsAsFactors = FALSE)
}

#' Build a flat task list for simulation
#'
#' Extends the condition grid by crossing with items and iterations,
#' producing one row per LLM call. Each row carries condition metadata
#' and an `item_id` (integer) — not the full item text, which may be
#' long. The items vector is stored in `call_args` for validation.
#'
#' @param conditions A data frame from `._build_condition_grid()`.
#' @param items Character vector of stimuli.
#' @param n_iter Integer >= 1.
#'
#' @return A data frame with one row per LLM call, including columns
#'   `model`, `system_prompt`, `item_id`, `iteration`, `temperature`,
#'   plus any factor columns from `conditions`.
#'
#' @keywords internal
._build_task_list <- function(conditions, items, n_iter) {
  conditions$.cond_idx <- seq_len(nrow(conditions))

  task_grid <- expand.grid(
    iteration = seq_len(n_iter),
    item_id   = seq_along(items),
    .cond_idx = seq_len(nrow(conditions)),
    stringsAsFactors = FALSE
  )

  tasks <- merge(task_grid, conditions, by = ".cond_idx")
  tasks$.cond_idx <- NULL
  rownames(tasks) <- NULL

  tasks
}
