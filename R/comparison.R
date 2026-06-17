#' Validate inputs for comparison functions
#' @keywords internal
._validate_comparison_inputs <- function(sim_result, llm_col, benchmark_col, group_by) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(llm_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(benchmark_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)

  data <- sim_result[["data"]]

  if (is.null(sim_result$metadata$benchmark_cols)) {
    stop("No benchmark columns found. Have you run join_benchmark() yet?")
  }

  if (!llm_col %in% names(data)) {
    stop("llm_col '", llm_col, "' not found in result data.")
  }

  if (!benchmark_col %in% names(data)) {
    stop("benchmark_col '", benchmark_col, "' not found in result data.")
  }

  if (!benchmark_col %in% sim_result$metadata$benchmark_cols) {
    stop("benchmark_col '", benchmark_col, "' is not a benchmark column. ",
         "Benchmark columns are: ", paste(sim_result$metadata$benchmark_cols, collapse = ", "))
  }

  missing_grp <- setdiff(group_by, names(data))
  if (length(missing_grp) > 0) {
    stop("group_by columns not found: ", paste(missing_grp, collapse = ", "))
  }
}

#' Compute Pearson Correlations Between LLM and Benchmark Ratings
#'
#' Groups the simulation data by the specified columns and computes the
#' Pearson correlation between LLM ratings and benchmark (e.g. human) ratings
#' for each group. Confidence intervals and p-values come from `stats::cor.test()`.
#'
#' @param sim_result A `sim_result` object (must have benchmark columns from [join_benchmark()]).
#' @param llm_col Character scalar naming the schema-derived column with LLM
#'   ratings (e.g. `"rating"`).
#' @param benchmark_col Character scalar naming the benchmark column to
#'   correlate against (e.g. `"gold_rating"`).
#' @param group_by Character vector of column names to group by.
#'   Default `c("model")`.
#' @param ci_level Numeric in `(0, 1)`. Confidence level for correlation
#'   intervals. Default `0.95`.
#' @param min_n Integer. Minimum complete pairs required to compute a
#'   correlation. Below this, returns `NA`. Default `3`.
#'
#' @return A data frame with columns: the grouping columns, `correlation`,
#'   `cor_lb`, `cor_ub`, `p_value`, and `n` (number of complete pairs).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 10)
#'   joined <- join_benchmark(res, benchmark_df, key_col = "item_text")
#'   compute_correlations(joined, llm_col = "rating", benchmark_col = "gold_rating")
#'   compute_correlations(joined, llm_col = "rating", benchmark_col = "gold_rating",
#'                        group_by = c("model", "style"))
#' }
compute_correlations <- function(sim_result,
                                 llm_col,
                                 benchmark_col,
                                 group_by = c("model"),
                                 ci_level = 0.95,
                                 min_n = 3) {
  ## Validate function input
  ._validate_comparison_inputs(sim_result, llm_col, benchmark_col, group_by)
  checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)
  checkmate::assertInt(min_n, lower = 1)

  ## Split data into varied factors (except items)
  data <- sim_result[["data"]]
  factor_names <- sim_result$metadata$call_args$factors |> names()
  varied_factors <- c("iteration", "model", factor_names, "system_prompt", "temperature")
  split_list <- ._create_split_list(data, varied_factors)

  split_list <- dplyr::group_split(
    data,
    dplyr::across(dplyr::all_of(varied_factors)),
    .keep = TRUE
  )

  ## Compute correlations between llm_col and benchmark_col across items
  results <- lapply(split_list, function(grp) {
    llm_vals <- grp[[llm_col]]
    bench_vals <- grp[[benchmark_col]]
    complete <- complete.cases(llm_vals, bench_vals)
    n_complete <- sum(complete)

    if (n_complete < min_n) {
      row <- grp[1, group_by, drop = FALSE]
      row[["correlation"]] <- NA_real_
      row[["cor_lb"]] <- NA_real_
      row[["cor_ub"]] <- NA_real_
      row[["p_value"]] <- NA_real_
      row[["n"]] <- n_complete
      return(row)
    }

    ct <- stats::cor.test(
      llm_vals[complete], bench_vals[complete],
      method = "pearson", conf.level = ci_level
    )

    row <- grp[1, group_by, drop = FALSE]
    row[["correlation"]] <- as.numeric(ct$estimate)
    row[["cor_lb"]] <- ct$conf.int[1]
    row[["cor_ub"]] <- ct$conf.int[2]
    row[["p_value"]] <- ct$p.value
    row[["n"]] <- n_complete
    row
  })

  raw_correlations <- dplyr::bind_rows(results)

  ## compute average correlation and confidence bounds for all combinations of grouping factors
  raw_correlations |>
    group_by_at(group_by) |>
    summarize(
      cor = mean(correlation),
      cor_lb_mean = mean(cor_lb),
      cor_ub_mean = mean(cor_ub),
      cor_mcse_ci_lb = ._ci(correlation, p = ci_level)[1],
      cor_mcse_ci_ub = ._ci(correlation, p = ci_level)[2]
    )
}

#' Compute Error Metrics Between LLM and Benchmark Ratings
#'
#' Groups the simulation data by the specified columns and computes
#' Mean Absolute Error (MAE) and Root Mean Square Error (RMSE) between
#' LLM ratings and benchmark ratings for each group.
#'
#' @inheritParams compute_correlations
#'
#' @return A data frame with columns: the grouping columns, `mae`, `rmse`,
#'   and `n` (number of complete pairs).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 10)
#'   joined <- join_benchmark(res, benchmark_df, key_col = "item_text")
#'   compute_errors(joined, llm_col = "rating", benchmark_col = "gold_rating")
#' }
compute_errors <- function(sim_result,
                           llm_col,
                           benchmark_col,
                           group_by = c("model")) {
  ._validate_comparison_inputs(sim_result, llm_col, benchmark_col, group_by)

  data <- sim_result[["data"]]
  split_list <- dplyr::group_split(
    data,
    dplyr::across(dplyr::all_of(group_by)),
    .keep = TRUE
  )

  results <- lapply(split_list, function(grp) {
    llm_vals <- grp[[llm_col]]
    bench_vals <- grp[[benchmark_col]]
    complete <- complete.cases(llm_vals, bench_vals)
    n_complete <- sum(complete)

    row <- grp[1, group_by, drop = FALSE]

    if (n_complete == 0) {
      row[["mae"]] <- NA_real_
      row[["rmse"]] <- NA_real_
      row[["n"]] <- 0L
      return(row)
    }

    diff <- llm_vals[complete] - bench_vals[complete]
    row[["mae"]] <- mean(abs(diff))
    row[["rmse"]] <- sqrt(mean(diff^2))
    row[["n"]] <- n_complete
    row
  })

  dplyr::bind_rows(results)
}

#' Aggregate LLM Ratings and Compare with Benchmark Across Sample Sizes
#'
#' For each `n_samples` value, repeatedly draws `n_samples` ratings
#' (with replacement) from available iterations per item-condition
#' combination, computes the mean, then correlates with the benchmark
#' mean. This produces an aggregation-to-stability curve: how correlation
#' improves as more LLM iterations are averaged.
#'
#' @inheritParams compute_correlations
#' @param n_samples Integer vector of sample sizes to evaluate.
#'   Default `c(1, 5, 10, 25, 50, 100)`.
#' @param repetitions Integer. Number of resampling repetitions.
#'   Default `100`.
#' @param seed Integer seed for reproducibility. Default `NULL` (no seed set).
#'
#' @return A data frame with columns: the grouping columns, `n_samples`,
#'   `correlation`, `cor_lb`, `cor_ub`, `p_value`, and `n` (number of items).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 50)
#'   joined <- join_benchmark(res, benchmark_df, key_col = "item_text")
#'   aggregate_and_compare(joined, llm_col = "rating", benchmark_col = "gold_rating",
#'                         n_samples = c(1, 5, 10, 25, 50), seed = 42)
#' }
aggregate_and_compare <- function(sim_result,
                                  llm_col,
                                  benchmark_col,
                                  group_by = c("model"),
                                  n_samples = c(1, 5, 10, 25, 50, 100),
                                  repetitions = 100,
                                  ci_level = 0.95,
                                  seed = NULL) {
  ._validate_comparison_inputs(sim_result, llm_col, benchmark_col, group_by)
  checkmate::assertIntegerish(n_samples, min.len = 1, lower = 1)
  checkmate::assertInt(repetitions, lower = 1)
  checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  data <- sim_result[["data"]]
  data <- data[complete.cases(data[[llm_col]], data[[benchmark_col]]), ]

  # Get unique group combinations
  group_combos <- unique(data[, group_by, drop = FALSE])
  n_groups <- nrow(group_combos)

  results <- vector("list", n_groups * length(n_samples))
  result_idx <- 1

  for (g_idx in seq_len(n_groups)) {
    grp <- group_combos[g_idx, , drop = FALSE]
    grp_data <- data
    for (col in group_by) {
      grp_data <- grp_data[grp_data[[col]] == grp[[col]], ]
    }

    # Per-item benchmark mean
    item_ids <- unique(grp_data$item_id)
    n_items <- length(item_ids)

    item_bench_mean <- vapply(item_ids, function(item) {
      mean(grp_data[[benchmark_col]][grp_data$item_id == item])
    }, numeric(1))

    # For each n_samples value
    for (ns in n_samples) {
      cors <- numeric(repetitions)

      for (r in seq_len(repetitions)) {
        llm_means <- vapply(item_ids, function(item) {
          available <- grp_data[[llm_col]][grp_data$item_id == item]
          if (length(available) == 0) return(NA_real_)
          sample(available, size = min(ns, length(available)), replace = TRUE) |> mean()
        }, numeric(1))

        ct <- tryCatch(
          stats::cor.test(llm_means, item_bench_mean,
                         method = "pearson", conf.level = ci_level),
          error = function(e) NULL
        )

        if (!is.null(ct)) {
          cors[r] <- as.numeric(ct$estimate)
        }
      }

      mean_cor <- mean(cors, na.rm = TRUE)
      cor_ci <- ._ci(cors, p = ci_level)

      p_val <- tryCatch(
        stats::t.test(cors, mu = 0)$p.value,
        error = function(e) NA_real_
      )

      results[[result_idx]] <- as.data.frame(c(
        as.list(grp),
        n_samples = ns,
        correlation = mean_cor,
        cor_lb = cor_ci[["lower"]],
        cor_ub = cor_ci[["upper"]],
        p_value = p_val,
        n = n_items
      ))
      result_idx <- result_idx + 1
    }
  }

  dplyr::bind_rows(results)
}
