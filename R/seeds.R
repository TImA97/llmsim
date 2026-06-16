#' Generate seeds for LLM calls
#'
#' Creates a numeric vector of unique seeds, one per LLM call.
#'
#' @param n The total number of seeds required.
#' @param seeds Optional pre-generated seeds. If `NULL`, seeds are drawn
#'   uniformly from `1:1e9` without replacement.
#'
#' @return A numeric vector of length `n`.
#'
#' @keywords internal
._generate_seeds <- function(n, seeds = NULL) {
  if (is.null(seeds)) {
    sample(1:1e9, size = n, replace = FALSE)
  } else {
    checkmate::assertNumeric(seeds, len = n, any.missing = FALSE)
    seeds
  }
}
