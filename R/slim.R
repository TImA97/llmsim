#' Replace long factor levels with short IDs to slim result rows
#'
#' For each factor whose levels contain text longer than \code{max_text_length},
#' replaces the level text with a short ID (e.g. \code{example_1}).
#'
#' @param result_df The results data frame from the simulation loop.
#' @param factors The named list of experimental factors passed to
#'   \code{llm_simulation()}.
#' @param max_text_length Integer. Factor levels whose unique values exceed
#'   this character count will be ID'd. Set to \code{0} to disable.
#'
#' @return A list with \code{result_df} (the slimmed data frame) and
#'   \code{factor_mappings} (named list of data frames with `id` and `level` columns,
#'   only for factors that were slimmed; empty list if nothing was slimmed).
#'
#' @keywords internal
._slim_factor_levels <- function(result_df, factors, max_text_length = 20) {
  if (max_text_length <= 0 || nrow(result_df) == 0) {
    return(list(result_df = result_df, factor_mappings = list()))
  }

  mappings <- list()

  for (fac_name in intersect(names(factors), names(result_df))) {
    levels <- unique(result_df[[fac_name]])
    needs_slim <- any(nchar(levels, type = "chars") > max_text_length)

    if (needs_slim) {
      ids <- paste0(fac_name, "_", seq_along(levels))
      result_df[[fac_name]] <- ids[match(result_df[[fac_name]], levels)]
    } else {
      ids <- as.character(levels)
    }

    mappings[[fac_name]] <- data.frame(id = ids, level = as.character(levels),
                                       stringsAsFactors = FALSE)
  }

  list(result_df = result_df, factor_mappings = mappings)
}
