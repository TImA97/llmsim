#' Missingness Report for Simulation Results
#'
#' Computes the NA rate for schema-derived columns grouped by model and
#' any factor columns supplied via `groups`. Flags combinations where
#' the NA rate exceeds `threshold`.
#'
#' @param sim_result A `sim_result` object.
#' @param groups Character vector of column names to group by.
#'   Default: `NULL`, which auto-detects as `"model"` plus all factor
#'   columns from the design (columns that are neither metadata nor
#'   schema-derived).
#' @param threshold Numeric in `[0, 1]`. Combinations with NA rate above
#'   this value are flagged. Default `0.1` (10 percent).
#'
#' @return A data frame with columns: grouping columns, `n`, `n_na`,
#'   `na_rate`, and `flagged` (logical).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 2)
#'   missingness_report(res)
#' }
missingness_report <- function(sim_result,
                               groups = NULL,
                               threshold = 0.1) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertNumeric(threshold, lower = 0, upper = 1, len = 1)

  data <- sim_result[["data"]]

  content_cols <- setdiff(names(data), ._result_meta_cols)
  if (length(content_cols) == 0) {
    stop("No schema-derived columns found in the result data.")
  }

  # Default grouping: model + factor columns (not metadata, not content)
  if (is.null(groups)) {
    factor_cols <- setdiff(names(data), c(._result_meta_cols, content_cols))
    groups <- unique(c("model", factor_cols))
    groups <- groups[groups %in% names(data)]
  }

  checkmate::assertCharacter(groups, min.len = 1, unique = TRUE)
  if (!all(groups %in% names(data))) {
    stop("groups columns must exist in the result data: ",
         paste(setdiff(groups, names(data)), collapse = ", "))
  }

  # Per-row NA count across all schema-derived columns
  na_count <- rowSums(is.na(data[, content_cols, drop = FALSE]))

  data |>
    dplyr::mutate(na_count = na_count) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) |>
    dplyr::summarise(
      n = dplyr::n(),
      n_na = sum(na_count > 0),
      na_rate = n_na / n,
      .groups = "drop"
    ) |>
    dplyr::mutate(flagged = na_rate > threshold) |>
    dplyr::arrange(dplyr::desc(na_rate))
}
