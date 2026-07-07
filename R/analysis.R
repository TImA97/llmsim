#' Confidence interval helper
#'
#' Computes mean ± z*SE confidence intervals.
#' @keywords internal
._ci <- function(x, p = .95, which = "both") {
  m <- mean(x, na.rm = TRUE)
  s <- ._se(x)
  z <- stats::qnorm(p + (1 - p) / 2)
  r <- c(lower = m - z * s, upper = m + z * s)
  if (which == "both") {
    r
  } else if (which == "lower") {
    r[1]
  } else {
    r[2]
  }
}

#' Validate inputs for comparison functions
#' @keywords internal
._validate_comparison_inputs <- function(sim_result, llm_col, criterion_col, group_by) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(llm_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(criterion_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)

  data <- sim_result[["data"]]

  if (is.null(sim_result$metadata$criterion_cols)) {
    stop("No criterion columns found. Have you run join_criterion() yet?")
  }

  if (!llm_col %in% names(data)) {
    stop("llm_col '", llm_col, "' not found in result data.")
  }

  if (!criterion_col %in% names(data)) {
    stop("criterion_col '", criterion_col, "' not found in result data.")
  }

  if (!criterion_col %in% sim_result$metadata$criterion_cols) {
    stop("criterion_col '", criterion_col, "' is not a criterion column. ",
         "Criterion columns are: ", paste(sim_result$metadata$criterion_cols, collapse = ", "))
  }

  missing_grp <- setdiff(group_by, names(data))
  if (length(missing_grp) > 0) {
    stop("group_by columns not found: ", paste(missing_grp, collapse = ", "))
  }
}

#' Compute Pearson Correlations Between LLM and Criterion Ratings
#'
#' Groups the simulation data by experimental factors, computes per-group
#' Pearson correlations, then aggregates those correlations by the columns
#' in `group_by`. Confidence intervals come from `stats::cor.test()`.
#'
#' @param sim_result A `sim_result` object (must have criterion columns from [join_criterion()]).
#' @param llm_col Character scalar naming the schema-derived column with LLM
#'   ratings (e.g. `"rating"`).
#' @param criterion_col Character scalar naming the criterion column to
#'   correlate against (e.g. `"gold_rating"`).
#' @param group_by Character vector of column names to group by.
#'   Default `c("model")`.
#' @param ci_level Numeric in `(0, 1)`. Confidence level for correlation
#'   intervals. Default `0.95`.
#' @param min_n Integer. Minimum complete pairs required to compute a
#'   correlation. Below this, returns `NA`. Default `3`.
#'
#' @return A data frame with columns: the grouping columns, `cor` (mean correlation),
#'   `cor_lb_mean`, `cor_ub_mean` (mean CI bounds), and
#'   `cor_mcse_ci_lb`, `cor_mcse_ci_ub` (MCSE confidence interval for the
#'   mean correlation).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 10)
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'   compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#'   compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                        group_by = c("model", "style"))
#' }
compute_correlations <- function(sim_result,
                                 llm_col,
                                 criterion_col,
                                 group_by = c("model"),
                                 ci_level = 0.95,
                                 min_n = 3) {
  ## Validate function input
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)
  checkmate::assertInt(min_n, lower = 1)

  ## Split data into varied factors (except items)
  data <- sim_result[["data"]]
  factor_names <- sim_result$metadata$call_args$factors |> names()
  varied_factors <- c("iteration", "model", factor_names, "system_prompt", "temperature")

  split_list <- dplyr::group_split(
    data,
    dplyr::across(dplyr::all_of(varied_factors)),
    .keep = TRUE
  )

  ## Compute correlations between llm_col and criterion_col across items
  results <- lapply(split_list, function(grp) {
    llm_vals <- grp[[llm_col]]
    crit_vals <- grp[[criterion_col]]
    complete <- stats::complete.cases(llm_vals, crit_vals)
    n_complete <- sum(complete)

    if (n_complete < min_n) {
      row <- grp[1, group_by, drop = FALSE]
      row[["correlation"]] <- NA_real_
      row[["cor_lb"]] <- NA_real_
      row[["cor_ub"]] <- NA_real_
      return(row)
    }

    ct <- stats::cor.test(
      llm_vals[complete], crit_vals[complete],
      method = "pearson", conf.level = ci_level
    )

    row <- grp[1, group_by, drop = FALSE]
    row[["correlation"]] <- as.numeric(ct$estimate)
    row[["cor_lb"]] <- ct$conf.int[1]
    row[["cor_ub"]] <- ct$conf.int[2]
    row
  })

  raw_correlations <- dplyr::bind_rows(results)

  ## compute average correlation and confidence bounds for all combinations of grouping factors
  raw_correlations |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarize(
      cor = mean(correlation),
      cor_lb_mean = mean(cor_lb),
      cor_ub_mean = mean(cor_ub),
      cor_mcse_ci_lb = ._ci(correlation, p = ci_level, which = "lower"),
      cor_mcse_ci_ub = ._ci(correlation, p = ci_level, which = "upper")
    )
}

#' Compute Error Metrics Between LLM and Criterion Ratings
#'
#' Groups the simulation data by the specified columns and computes
#' Mean Absolute Error (MAE) and Root Mean Square Error (RMSE) between
#' LLM ratings and criterion ratings for each group.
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
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'   compute_errors(joined, llm_col = "rating", criterion_col = "gold_rating")
#' }
compute_errors <- function(sim_result,
                           llm_col,
                           criterion_col,
                           group_by = c("model")) {
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)

  data <- sim_result[["data"]]
  split_list <- dplyr::group_split(
    data,
    dplyr::across(dplyr::all_of(group_by)),
    .keep = TRUE
  )

  results <- lapply(split_list, function(grp) {
    llm_vals <- grp[[llm_col]]
    crit_vals <- grp[[criterion_col]]
    complete <- stats::complete.cases(llm_vals, crit_vals)
    n_complete <- sum(complete)

    row <- grp[1, group_by, drop = FALSE]

    if (n_complete == 0) {
      row[["mae"]] <- NA_real_
      row[["rmse"]] <- NA_real_
      row[["n"]] <- 0L
      return(row)
    }

    diff <- llm_vals[complete] - crit_vals[complete]
    row[["mae"]] <- mean(abs(diff))
    row[["rmse"]] <- sqrt(mean(diff^2))
    row[["n"]] <- n_complete
    row
  })

  dplyr::bind_rows(results)
}

#' Aggregate LLM Ratings and Compare with Criterion Across Sample Sizes
#'
#' For each `n_samples` value, repeatedly draws `n_samples` ratings
#' (with replacement) from available iterations per item-condition
#' combination, computes the mean, then correlates with the criterion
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
#'   `correlation`, `cor_lb`, `cor_ub`, and `n` (number of items).
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 50)
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'   aggregate_and_compare(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                         n_samples = c(1, 5, 10, 25, 50), seed = 42)
#' }
aggregate_and_compare <- function(sim_result,
                                  llm_col,
                                  criterion_col,
                                  group_by = c("model"),
                                  n_samples = c(1, 5, 10, 25, 50, 100),
                                  repetitions = 100,
                                  ci_level = 0.95,
                                  seed = NULL) {
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  checkmate::assertIntegerish(n_samples, min.len = 1, lower = 1)
  checkmate::assertInt(repetitions, lower = 1)
  checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)

  if (!is.null(seed)) {
    set.seed(seed)
  }

  data <- sim_result[["data"]]
  data <- data[stats::complete.cases(data[[llm_col]], data[[criterion_col]]), ]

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

    # Per-item criterion mean
    item_ids <- unique(grp_data$item_id)
    n_items <- length(item_ids)

    item_crit_mean <- vapply(item_ids, function(item) {
      mean(grp_data[[criterion_col]][grp_data$item_id == item])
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
          stats::cor.test(llm_means, item_crit_mean,
                         method = "pearson", conf.level = ci_level),
          error = function(e) NULL
        )

        if (!is.null(ct)) {
          cors[r] <- as.numeric(ct$estimate)
        }
      }

      mean_cor <- mean(cors, na.rm = TRUE)
      cor_ci <- ._ci(cors, p = ci_level)

      results[[result_idx]] <- as.data.frame(c(
        as.list(grp),
        n_samples = ns,
        correlation = mean_cor,
        cor_lb = cor_ci[["lower"]],
        cor_ub = cor_ci[["upper"]],
        n = n_items
      ))
      result_idx <- result_idx + 1
    }
  }

  dplyr::bind_rows(results)
}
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
