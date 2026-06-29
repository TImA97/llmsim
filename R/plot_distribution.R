#' Plot Distribution of Ratings
#'
#' Produces a histogram with a frequency polygon overlay for a schema-derived column
#' (default: `rating`). Optionally facets by model or any other column.
#'
#' @param sim_result A `sim_result` object.
#' @param value_col Column to plot. Default `"rating"`.
#' @param facet_by Column name to facet by. Default `NULL` (no faceting).
#' @param geom Character scalar: `"histogram"` or `"density"`. Default `"histogram"`.
#' @param bin_width Width of histogram bins. Only used when `geom = "histogram"`.
#'   Default `NULL` (ggplot2 auto).
#' @param ... Additional arguments passed to the plot layers.
#'
#' @return A ggplot2 object.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 2)
#'   plot_distribution(res)
#'   plot_distribution(res, facet_by = "model")
#' }
plot_distribution <- function(sim_result,
                              value_col = "rating",
                              facet_by = NULL,
                              geom = "histogram",
                              bin_width = NULL,
                              ...) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(value_col, len = 1)
  checkmate::assertChoice(geom, c("histogram", "density"))

  data <- sim_result[["data"]]

  if (!value_col %in% names(data)) {
    stop("value_col '", value_col, "' not found in result data. ",
         "Available: ", paste(names(data), collapse = ", "))
  }

  if (!is.null(facet_by) && !facet_by %in% names(data)) {
    stop("facet_by '", facet_by, "' not found in result data.")
  }

  p <- ggplot2::ggplot(
    data[, c(value_col, facet_by), drop = FALSE],
    ggplot2::aes(x = .data[[value_col]])
  )

  if (geom == "histogram") {
    p <- p + ggplot2::geom_histogram(binwidth = bin_width, ...)
  } else if (geom == "density") {
    p <- p + ggplot2::geom_density(...)
  }

  if (!is.null(facet_by)) {
    p <- p + ggplot2::facet_wrap(ggplot2::vars(.data[[facet_by]]))
  }

  p
}
