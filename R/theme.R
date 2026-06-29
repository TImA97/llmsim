#' Default theme for llmsim plots
#'
#' Returns a ggplot2 theme used as the base for all package plot functions.
#' Defaults to [theme_minimal()] and can be extended in future versions.
#'
#' @return A ggplot2 theme object
#'
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
#'     ggplot2::geom_point() +
#'     theme_simulation()
#' }
theme_simulation <- function() {
  ggplot2::theme_minimal()
}
