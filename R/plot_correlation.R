#' Plot LLM-Benchmark Correlations
#'
#' Computes Pearson correlations between LLM and benchmark ratings per group,
#' then displays them as points with two layers of uncertainty:
#' MCSE error bars (CI around the mean correlation) and grey tiles showing
#' the averaged per-correlation confidence bounds.
#'
#' @param sim_result A `sim_result` object (must have benchmark columns from [join_benchmark()]).
#' @param llm_col Character scalar naming the schema-derived column with LLM
#'   ratings (e.g. `"rating"`).
#' @param benchmark_col Character scalar naming the benchmark column to
#'   correlate against (e.g. `"gold_rating"`).
#' @param group_by Character vector of column names to group by for correlation
#'   computation. Default `c("model")`. Must be a subset of `facet_by` or equal
#'   to `facet_by` for a one-to-one mapping between groups and facet panels.
#' @param facet_by Character vector of column names to facet the plot by.
#'   Default equals `group_by`. If you pass additional columns here beyond
#'   `group_by`, each facet panel will show multiple points.
#' @param ci_level Numeric in `(0, 1)`. Confidence level for correlation
#'   intervals. Default `0.95`.
#' @param min_n Integer. Minimum complete pairs required to compute a
#'   correlation. Below this, returns `NA`. Default `3`.
#' @param sig_threshold Numeric in `(0, 1)`. When not `NA`, a significance
#'   star is shown for correlations whose MCSE CI excludes 0. Set to `NA` to
#'   omit significance markers. Default `0.05`.
#' @param ref_line Numeric scalar. Y-intercept for a reference line. Default `0`.
#'
#' @return A ggplot2 object.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 10)
#'   joined <- join_benchmark(res, benchmark_df, key_col = "item_text")
#'   plot_correlation(joined, llm_col = "rating", benchmark_col = "gold_rating")
#'   plot_correlation(joined, llm_col = "rating", benchmark_col = "gold_rating",
#'                    group_by = c("model", "style"), facet_by = c("model", "style"))
#' }
plot_correlation <- function(sim_result,
                             llm_col,
                             benchmark_col,
                             group_by = c("model"),
                             facet_by = group_by,
                             ci_level = 0.95,
                             min_n = 3,
                             sig_threshold = 0.05,
                             ref_line = 0) {
  ._validate_comparison_inputs(sim_result, llm_col, benchmark_col, group_by)
  checkmate::assertCharacter(facet_by, min.len = 1, unique = TRUE, any.missing = FALSE)

  # Validate facet_by columns exist
  data <- sim_result[["data"]]
  missing_facet <- setdiff(facet_by, names(data))
  if (length(missing_facet) > 0) {
    stop("facet_by columns not found in result data: ",
         paste(missing_facet, collapse = ", "))
  }

  # Compute correlations per group
  cor_df <- compute_correlations(
    sim_result = sim_result,
    llm_col = llm_col,
    benchmark_col = benchmark_col,
    group_by = group_by,
    ci_level = ci_level,
    min_n = min_n
  )

  # Add significance marker — MCSE CI excluding 0 as significance proxy
  if (is.na(sig_threshold)) {
    cor_df$label <- ""
  } else {
    checkmate::assertNumeric(sig_threshold, len = 1, lower = 0, upper = 1)
    cor_df$label <- ifelse(
      !is.na(cor_df$cor) &
        (cor_df$cor_mcse_ci_lb > 0 | cor_df$cor_mcse_ci_ub < 0),
      "*", ""
    )
  }

  # Build facet formula string from facet_by columns
  facet_formula_str <- paste(facet_by, collapse = " + ")
  facet_formula <- stats::as.formula(paste("~", facet_formula_str))

  p <- ggplot2::ggplot(cor_df, ggplot2::aes(
    x = .data[[group_by[1]]],
    y = .data[["cor"]]
  )) +
    # Grey tiles showing averaged per-correlation CI bounds
    ggplot2::geom_tile(
      ggplot2::aes(
        x = .data[[group_by[1]]],
        y = .data[["cor"]],
        height = .data[["cor_ub_mean"]] - .data[["cor_lb_mean"]]
      ),
      inherit.aes = FALSE,
      fill = "grey",
      alpha = 0.4,
      width = 0.7
    ) +
    # MCSE error bars (CI around the mean correlation)
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = .data[["cor_mcse_ci_lb"]], ymax = .data[["cor_mcse_ci_ub"]]),
      width = 0.4, linewidth = 0.8
    ) +
    ggplot2::geom_point(size = 4) +
    ggplot2::geom_hline(
      yintercept = ref_line,
      linetype = "solid", linewidth = 0.5, color = "grey50"
    ) +
    ggplot2::facet_wrap(facet_formula, scales = "free_x") +
    ggplot2::scale_y_continuous(
      name = "Correlation (LLM vs benchmark)",
      expand = ggplot2::expansion(mult = c(0.05, 0.1))
    ) +
    theme_sim() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )

  # Add significance labels
  if (!is.na(sig_threshold)) {
    p <- p + ggplot2::geom_text(
      ggplot2::aes(x = .data[[group_by[1]]], label = .data[["label"]], y = .data[["cor_mcse_ci_ub"]] + 0.02),
      size = 6, inherit.aes = FALSE
    )
  }

  p
}
