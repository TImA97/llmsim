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

#' Clipped confidence interval helper for bounded quantities
#'
#' Wraps `._ci()` and clips bounds to -1 and 1. Use for correlations
#' where the Wald approximation can produce out-of-bounds values.
#' @keywords internal
._clip_ci <- function(x, p = .95, which = "both") {
  ci <- ._ci(x, p = p, which = "both")
  ci["lower"] <- pmax(ci["lower"], -1)
  ci["upper"] <- pmin(ci["upper"], 1)
  if (which == "both") ci else ci[which]
}

#' Columns that define the conditions of a result
#'
#' The design columns (model, system prompt, temperature and all factors)
#' plus `simulation_id` for combined results. Analyses split by these
#' columns so that values from different conditions or runs are never
#' pooled unless the user asks for it through `group_by`.
#'
#' @param sim_result A sim_result object.
#'
#' @return Character vector of column names present in the data.
#'
#' @keywords internal
._condition_cols <- function(sim_result) {
  ca <- sim_result[["metadata"]][["call_args"]]
  runs <- if (any(c("prompt", "items", "models", "factors") %in% names(ca))) list(ca) else ca
  factors <- unique(unlist(lapply(runs, function(run) names(run[["factors"]])),
                           use.names = FALSE))
  cols <- c("model", "system_prompt", "temperature", factors, "simulation_id")
  intersect(cols, names(sim_result[["data"]]))
}

#' Row keys for grouping by several columns
#'
#' Unlike `==` comparisons, missing values form their own group.
#'
#' @param df A data frame.
#' @param cols Character vector of column names.
#'
#' @return Character vector with one key per row.
#'
#' @keywords internal
._group_keys <- function(df, cols) {
  if (length(cols) == 0) return(rep("", nrow(df)))
  parts <- lapply(cols, function(col) {
    x <- as.character(df[[col]])
    x[is.na(x)] <- "\u0001NA"
    x
  })
  do.call(paste, c(parts, sep = "\u0002"))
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

#' Correlate model ratings with criterion values
#'
#' @description
#' This function answers how closely a model's ratings agree with the
#' criterion, i.e. a reference value for each item such as a human rating
#' or a known true value. It does so with a Pearson correlation across
#' items: a value near `1` means the model orders the items much like the
#' criterion does, a value near `0` means there is no relation.
#'
#' The correlation is computed for one iteration at a time (an iteration
#' is one repetition of every call; see [llm_simulation()]) and then
#' averaged. The result therefore tells you how well a *single* answer per
#' item agrees with the criterion. To see how agreement improves when you
#' average several answers per item, use [boot_correlations()].
#'
#' Run [join_criterion()] first, so that the result contains the criterion
#' values (a reference value for each item, e.g. human ratings or known
#' true values).
#'
#' @details
#' **How the values are computed.** The data are split into the smallest
#' units that belong together: one iteration of one condition. A condition
#' here is one combination of model, system prompt, temperature and factor
#' levels, plus the run (`simulation_id`) in a combined result; unlike
#' `condition_id`, it does not include the item, because the correlation
#' is computed across items. The
#' `group_by` columns are added to this split as well. Within each unit,
#' the model's ratings of all items are correlated with the criterion
#' ratings of the same items. The correlations of all units that share
#' the same `group_by` values are then averaged. With the default
#' `group_by = "model"`, you get one averaged correlation per model.
#'
#' **Confidence interval of a single correlation.** Each single
#' correlation gets a confidence interval from `stats::cor.test()`: a
#' range built so that, over many repeated studies, it contains the true
#' correlation in a share of `ci_level` (e.g. 95 percent) of them. `cor.test()` gives no interval for 3 or fewer items; these
#' bounds are `NA` then. `cor_lb_mean` and `cor_ub_mean` are the averages
#' of these bounds. They describe the uncertainty of a typical single
#' correlation, not of the averaged value `cor`.
#'
#' **Precision of the average.** `cor_mcse_ci_lb` and `cor_mcse_ci_ub`
#' give an interval for the averaged correlation itself: `cor` plus or
#' minus a normal quantile times the standard error of the single
#' correlations (their standard deviation divided by the square root of
#' their number). This standard error is called the Monte Carlo standard
#' error (MCSE): it shows how precisely the average is known from the
#' iterations you ran, and it shrinks as you run more iterations. The
#' bounds are kept between `-1` and `1`.
#'
#' **Too few items.** A unit with fewer than `min_n` items that have both
#' a model rating and a criterion value gets no correlation (`NA`). Such
#' units are left out of the averages. If every unit of a group is `NA`,
#' the whole row is `NA`.
#'
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string. This is a field of your `response_schema`, e.g. `"rating"`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`. It must be one of the columns added by
#'   [join_criterion()].
#' @param group_by Names of the columns to report results for, as a
#'   character vector. You get one row per combination of their values.
#'   Default `"model"`. Use e.g. `c("model", "style")` to see each model
#'   separately for each level of the factor `style`. `"item"` (the column `item_id`) is accepted but not useful here,
#'   because each correlation is computed across the items.
#' @param ci_level Confidence level of the intervals, a number between `0`
#'   and `1`. Default `0.95` (95 percent intervals).
#' @param min_n Smallest number of items (with both a model and a
#'   criterion value) needed to compute a correlation, a whole number.
#'   Default `3`.
#'
#' @return A data frame with one row per `group_by` combination and these
#'   columns:
#'   * the `group_by` columns;
#'   * `cor`: the average correlation of single iterations with the
#'     criterion;
#'   * `cor_lb_mean`, `cor_ub_mean`: average lower and upper bound of the
#'     single correlations' confidence intervals (not an interval for
#'     `cor`);
#'   * `cor_mcse_ci_lb`, `cor_mcse_ci_ub`: lower and upper bound of the
#'     interval for `cor` based on its Monte Carlo standard error.
#'
#' @seealso [boot_correlations()] for correlations of ratings averaged over
#'   several iterations, [compute_errors()] for the size of rating
#'   differences, [plot_correlations()] to plot the result.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 10,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'   # criterion_df has one row per item: the item text in column
#'   # "item_text" and the criterion value (e.g. a human rating) in
#'   # column "gold_rating"
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'
#'   # One average correlation per model
#'   compute_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#'
#'   # One average correlation per model and style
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
  group_by <- ._resolve_item_alias(group_by, sim_result)
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)
  checkmate::assertInt(min_n, lower = 1)

  ## Correlate across items within each iteration of each condition (all
  ## design columns, each run of a combined result, and the group_by
  ## columns), then average within the group_by groups.
  data <- sim_result[["data"]]
  varied_factors <- unique(c("iteration", ._condition_cols(sim_result), group_by))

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

    # cor.test() gives no confidence interval for 3 or fewer pairs
    ci <- if (is.null(ct$conf.int)) c(NA_real_, NA_real_) else ct$conf.int
    row <- grp[1, group_by, drop = FALSE]
    row[["correlation"]] <- as.numeric(ct$estimate)
    row[["cor_lb"]] <- ci[1]
    row[["cor_ub"]] <- ci[2]
    row
  })

  raw_correlations <- dplyr::bind_rows(results)

  ## compute average correlation and confidence bounds for all combinations of grouping factors
  ## Sub-groups with too few complete pairs (correlation = NA) are ignored
  ## in the aggregated means, consistent with the MCSE bounds below. Groups
  ## where *all* sub-groups are NA remain NA.
  raw_correlations |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarize(
      cor = if (all(is.na(correlation))) NA_real_ else mean(correlation, na.rm = TRUE),
      cor_lb_mean = if (all(is.na(cor_lb))) NA_real_ else mean(cor_lb, na.rm = TRUE),
      cor_ub_mean = if (all(is.na(cor_ub))) NA_real_ else mean(cor_ub, na.rm = TRUE),
      cor_mcse_ci_lb = if (all(is.na(correlation))) NA_real_ else ._clip_ci(correlation, p = ci_level, which = "lower"),
      cor_mcse_ci_ub = if (all(is.na(correlation))) NA_real_ else ._clip_ci(correlation, p = ci_level, which = "upper"),
      .groups = "drop"
    )
}

#' Measure how far model ratings are from criterion values
#'
#' @description
#' This function answers how large the typical difference is between a
#' model's rating and the criterion value of the same item (e.g. a human
#' rating or the true value). A correlation (see [compute_correlations()])
#' only shows whether the model orders the items like the criterion does.
#' Error measures also show whether the model rates too high or too low
#' overall, in the units of the rating scale.
#'
#' Run [join_criterion()] first, so that the result contains the criterion
#' values (a reference value for each item, e.g. human ratings or known
#' true values).
#'
#' @details
#' **The two measures.** For every model call, the difference between the
#' model's rating and the criterion value of that item is computed.
#' * MAE (mean absolute error) is the average size of these differences,
#'   ignoring their sign. An MAE of `0.5` on a 1-5 scale means the model
#'   is off by half a scale point on average.
#' * RMSE (root mean square error) squares the differences, averages them
#'   and takes the square root. Large differences count more than in the
#'   MAE, so an RMSE well above the MAE points to a few large misses.
#'
#' **Which calls are pooled.** All calls with the same `group_by` values
#' are pooled, across all iterations, items and any conditions not named
#' in `group_by`. With the default `group_by = "model"`, the MAE of a model
#' covers all its system prompts, factor levels and iterations. Add those
#' columns to `group_by` to see them separately. Calls without a model
#' rating or without a criterion value are left out.
#'
#' @inheritParams compute_correlations
#' @param group_by Names of the columns to report results for, as a
#'   character vector. You get one row per combination of their values.
#'   Default `"model"`. Use e.g. `c("model", "item")` for the errors of each
#'   model on each item; `"item"` stands for the column `item_id`.
#'
#' @return A data frame with one row per `group_by` combination and these
#'   columns:
#'   * the `group_by` columns;
#'   * `mae`: mean absolute error;
#'   * `rmse`: root mean square error;
#'   * `n`: number of calls used (those with both a model and a criterion
#'     rating). `mae` and `rmse` are `NA` when `n` is `0`.
#'
#' @seealso [compute_correlations()] for agreement in the order of the
#'   items.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 10,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'   compute_errors(joined, llm_col = "rating", criterion_col = "gold_rating")
#' }
compute_errors <- function(sim_result,
                           llm_col,
                           criterion_col,
                           group_by = c("model")) {
  group_by <- ._resolve_item_alias(group_by, sim_result)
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

#' Simulate average ratings for smaller numbers of iterations
#'
#' @description
#' This function answers what the average rating of each item would have
#' been if you had asked the model only 1, 5 or 10 times instead of all
#' iterations. It does so by resampling: it repeatedly draws a number of
#' ratings at random from the ratings you collected and averages them.
#'
#' Most users do not need to call it directly. [boot_correlations()] and
#' [plot_boot_correlations()] use it to show how agreement with the
#' criterion grows with the number of iterations. Call `boot_means()`
#' yourself to inspect the simulated averages, or to compute them once and
#' pass them to [boot_correlations()] via `boot_df`.
#'
#' @details
#' **Resampling.** For each value in `n_iter` and each item, `n_iter`
#' ratings are drawn at random from that item's ratings, with replacement
#' (the same rating can be drawn more than once). Their mean is one
#' simulated average. This is repeated `repetitions` times. This technique
#' is called the bootstrap. Because draws are with replacement, even
#' `n_iter` equal to the number of iterations gives slightly different
#' values than the plain mean of all ratings.
#'
#' **Conditions are kept apart.** Ratings are only drawn within one
#' condition: one combination of model, system prompt, temperature and
#' factor levels, plus the run (`simulation_id`) in a combined result
#' (items are kept apart anyway, since each item gets its own mean). The
#' `group_by` columns are kept apart as well. The output therefore
#' contains all of these columns, not only `group_by`.
#'
#' **Missing ratings.** Failed calls (rating `NA`) are left out before
#' drawing, so each item is resampled from its valid ratings only.
#'
#' **Too large `n_iter` values.** Values of `n_iter` larger than the number
#' of iterations collected per item are dropped, because drawing more
#' ratings than were collected only repeats them. A warning tells you when
#' this happens to values you set yourself; values of the default are
#' dropped silently. If no value is left, the function stops with an
#' error.
#'
#' **Combined results.** In a result built with [combine_simulations()] or
#' [extend_simulation()], `item_id` (the position of an item in the item
#' list) is treated as the same item in every run. All runs must therefore
#' have used the same items in the same order; otherwise the function
#' stops with an error. Adding iterations with [extend_simulation()] keeps
#' the items, so it is not affected. Runs with different items have to be
#' analysed one at a time. Unlike [aggregate_simulation()], this check
#' always runs, because resampling always happens per item.
#'
#' @inheritParams compute_correlations
#' @param sim_result A `sim_result` object returned by [llm_simulation()]
#'   (criterion columns are not needed).
#' @param group_by Names of columns to keep apart, as a character vector.
#'   Default `"model"`. Conditions (see Details) are always kept apart, so
#'   this matters only for further columns, e.g. a column you added
#'   yourself. `"item"` stands for the column `item_id`.
#' @param n_iter The numbers of iterations to simulate, as a vector of
#'   whole numbers. Default `c(1, 5, 10, 25, 50, 100)`. For example,
#'   `n_iter = c(1, 10)` simulates studies that asked the model once and
#'   ten times per item.
#' @param repetitions How often the random drawing is repeated for each
#'   `n_iter` value, a whole number. Default `100`. More repetitions give
#'   more stable results but take longer.
#' @param seed A whole number that fixes the random draws, so the same
#'   call gives the same result again, e.g. `seed = 42`. The random number
#'   state of your R session is left unchanged. Default `NULL` (different
#'   draws each time).
#'
#' @return A data frame with one row per condition, `n_iter` value,
#'   repetition and item, and these columns:
#'   * the `group_by` and condition columns;
#'   * `n_iter`: the number of ratings drawn;
#'   * `repetition`: the number of the repetition (`1` to `repetitions`);
#'   * `item_id`: the item;
#'   * `boot_mean`: the mean of the drawn ratings.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 50,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'   # Simulated item means for 1 to 50 ratings per item
#'   boot_means(res, llm_col = "rating",
#'              n_iter = c(1, 5, 10, 25, 50), seed = 42)
#' }
boot_means <- function(sim_result,
                       llm_col,
                       group_by = c("model"),
                       n_iter = c(1, 5, 10, 25, 50, 100),
                       repetitions = 100,
                       seed = NULL) {
  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_item_alias(group_by, sim_result)
  checkmate::assertCharacter(llm_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)
  checkmate::assertIntegerish(n_iter, min.len = 1, lower = 1)
  checkmate::assertInt(repetitions, lower = 1)
  checkmate::assertInt(seed, null.ok = TRUE)

  data <- sim_result[["data"]]

  if (!llm_col %in% names(data)) {
    stop("llm_col '", llm_col, "' not found in result data.")
  }

  missing_grp <- setdiff(group_by, names(data))
  if (length(missing_grp) > 0) {
    stop("group_by columns not found: ", paste(missing_grp, collapse = ", "))
  }

  # item_id is only meaningful within each run's own items vector: refuse
  # to pool rows of runs that used different item sets.
  ._assert_identical_item_sets(sim_result, "boot_means()")

  # Resampling happens within each condition, so ratings of different
  # conditions are never mixed in one item mean. item_id is left out here
  # because the output has one row per item anyway.
  cond_cols <- setdiff(unique(c(group_by, ._condition_cols(sim_result))), "item_id")

  # Sample sizes above the number of iterations collected would only
  # repeat the same ratings, so they are dropped (with a warning when the
  # user chose them).
  n_iter_given <- !missing(n_iter)
  max_iter <- max(table(._group_keys(data, c(cond_cols, "item_id"))))
  too_large <- n_iter[n_iter > max_iter]
  if (length(too_large) > 0 && n_iter_given) {
    warning("n_iter value(s) ", paste(too_large, collapse = ", "),
            " exceed the ", max_iter, " iterations available per item and are dropped.",
            call. = FALSE)
  }
  n_iter <- n_iter[n_iter <= max_iter]
  if (length(n_iter) == 0) {
    stop("No n_iter value is within the available iterations (", max_iter, ").",
         call. = FALSE)
  }

  data <- data[!is.na(data[[llm_col]]), , drop = FALSE]
  keys <- ._group_keys(data, cond_cols)
  conditions <- split(seq_len(nrow(data)), factor(keys, levels = unique(keys)))

  draw <- function() {
    results <- lapply(conditions, function(rows) {
      cond <- data[rows[1], cond_cols, drop = FALSE]
      ratings <- split(data[[llm_col]][rows], data$item_id[rows])
      item_ids <- as.integer(names(ratings))
      out <- lapply(n_iter, function(ns) {
        means <- vapply(seq_len(repetitions), function(r) {
          vapply(ratings, function(x) mean(x[sample.int(length(x), ns, replace = TRUE)]),
                 numeric(1))
        }, numeric(length(ratings)))
        means <- matrix(means, nrow = length(ratings))
        data.frame(
          n_iter     = ns,
          repetition = rep(seq_len(repetitions), each = length(ratings)),
          item_id    = rep(item_ids, times = repetitions),
          boot_mean  = as.vector(means)
        )
      })
      out <- do.call(rbind, out)
      cbind(cond[rep(1, nrow(out)), , drop = FALSE], out, row.names = NULL)
    })
    dplyr::bind_rows(results)
  }

  if (is.null(seed)) draw() else ._with_local_seed(seed, draw())
}

#' Correlation with the criterion for different numbers of iterations
#'
#' @description
#' This function answers how many times you need to ask a model about each
#' item before its average rating agrees well with the criterion. Asking
#' several times and averaging smooths out random variation in the
#' answers, so the correlation with the criterion usually rises with the
#' number of iterations and then levels off. This function shows that
#' curve.
#'
#' For each number of iterations in `n_iter`, it simulates studies that
#' asked the model that many times per item (see [boot_means()]),
#' correlates the simulated average ratings with the criterion, and
#' reports the typical correlation and how much it varies. Use it to decide
#' how many iterations a study needs. [plot_boot_correlations()] draws the
#' result.
#'
#' Run [join_criterion()] first, so that the result contains the criterion
#' values (a reference value for each item, e.g. human ratings or known
#' true values).
#'
#' @details
#' **How the values are computed.** For each `n_iter` value, the simulated
#' item means of one repetition are correlated with the criterion across
#' items (Pearson correlation). This happens separately for every
#' condition: one combination of model, system prompt, temperature and
#' factor levels, plus the run (`simulation_id`) in a combined result (not
#' including the item, because the correlation is computed across items).
#' Within each repetition, the correlations of conditions that are not in
#' `group_by` are averaged. This gives one correlation per repetition and
#' `group_by` combination. These are then summarised over the repetitions:
#' * `correlation` is their mean.
#' * `cor_lb` and `cor_ub` are their percentile range: the middle
#'   `ci_level` share of them (e.g. the 2.5th and 97.5th percentile for
#'   `ci_level = 0.95`). This range shows how much the correlation of a
#'   single study with `n_iter` iterations per item could vary. It is not
#'   a confidence interval of `correlation` and does not get narrower with
#'   more `repetitions`.
#' * `cor_mcse` is the Monte Carlo standard error of `correlation`: the
#'   standard deviation of the per-repetition correlations divided by the
#'   square root of their number. It shows how precisely `correlation` is
#'   known and gets smaller with more `repetitions`.
#'
#' A correlation needs at least 3 items with both a simulated mean and a
#' criterion value; with fewer, it is `NA` and left out of the averages.
#'
#' **Reusing resampled values.** Resampling can take a while. You can run
#' [boot_means()] once and pass its output as `boot_df`. `n_iter` and
#' `repetitions` are then taken from `boot_df`, and `n_iter`,
#' `repetitions`, `seed` and `llm_col` are not used for resampling.
#' Conditions that are in the result but missing from `boot_df` are left
#' out with a warning.
#'
#' **Combined results.** All runs must have used the same items in the
#' same order; see [boot_means()].
#'
#' @inheritParams boot_means
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string, e.g. `"rating"`. Needed unless you supply `boot_df`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`.
#' @param group_by Names of the columns to report results for, as a
#'   character vector. You get one curve per combination of their values.
#'   Default `"model"`. `"item"` (the column `item_id`) is accepted but not useful here,
#'   because each correlation is computed across the items.
#' @param n_iter The numbers of iterations to simulate, as a vector of
#'   whole numbers, e.g. `c(1, 5, 10, 25)`. Default `NULL`, which uses
#'   `c(1, 5, 10, 25, 50, 100)` and silently skips values above the number
#'   of iterations you collected. Values you set yourself that are too
#'   large are skipped with a warning.
#' @param repetitions How often the random drawing is repeated for each
#'   `n_iter` value, a whole number. Default `NULL`, which means `100`.
#' @param ci_level Share of the per-repetition correlations covered by
#'   `cor_lb` to `cor_ub`, a number between `0` and `1`. Default `0.95`.
#' @param boot_df Optional output of [boot_means()] to reuse instead of
#'   resampling again. Default `NULL` (resample here).
#'
#' @return A data frame with one row per `group_by` combination and
#'   `n_iter` value, and these columns:
#'   * the `group_by` columns;
#'   * `n_iter`: the number of iterations per item;
#'   * `correlation`: mean correlation with the criterion over the
#'     repetitions;
#'   * `cor_lb`, `cor_ub`: lower and upper end of the percentile range of
#'     correlations over the repetitions;
#'   * `cor_mcse`: Monte Carlo standard error of `correlation`;
#'   * `n`: number of items used for the correlations.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 50,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'   joined <- join_criterion(res, criterion_df, key_col = "item_text")
#'   # Correlation with the criterion when averaging 1, 5, ..., 50 ratings
#'   # per item
#'   boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                    n_iter = c(1, 5, 10, 25, 50), seed = 42)
#' }
boot_correlations <- function(sim_result,
                             llm_col = NULL,
                             criterion_col,
                             group_by = c("model"),
                             n_iter = NULL,
                             repetitions = NULL,
                             ci_level = 0.95,
                             seed = NULL,
                             boot_df = NULL) {
  group_by <- ._resolve_item_alias(group_by, sim_result)
  checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)

  has_boot_df <- !is.null(boot_df)

  if (!has_boot_df) {
    if (is.null(repetitions)) {
      repetitions <- 100
    }
    checkmate::assertIntegerish(n_iter, min.len = 1, lower = 1, null.ok = TRUE)
    checkmate::assertIntegerish(repetitions, len = 1, lower = 1)

    ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
    # Without n_iter, boot_means() uses its default sample sizes and drops
    # those above the available iterations without a warning.
    boot_args <- list(sim_result = sim_result, llm_col = llm_col,
                      group_by = group_by, repetitions = repetitions, seed = seed)
    if (!is.null(n_iter)) boot_args$n_iter <- n_iter
    boot_df <- do.call(boot_means, boot_args)
  } else {
    # Validate inputs when boot_df is provided
    checkmate::assertClass(sim_result, "sim_result")
    data_check <- sim_result[["data"]]
    checkmate::assertCharacter(criterion_col, len = 1, any.missing = FALSE)
    checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)

    if (!criterion_col %in% names(data_check)) {
      stop("criterion_col '", criterion_col, "' not found in result data.")
    }

    missing_grp <- setdiff(group_by, names(data_check))
    if (length(missing_grp) > 0) {
      stop("group_by columns not found: ", paste(missing_grp, collapse = ", "))
    }

    # item_id is only meaningful within each run's own items vector: refuse
    # to pool rows of runs that used different item sets. (The boot_df = NULL
    # path is covered by the check inside boot_means().)
    ._assert_identical_item_sets(sim_result, "boot_correlations()")

    # Validate llm_col when boot_df is provided externally
    if (!is.null(llm_col) && !llm_col %in% names(data_check)) {
      stop("llm_col '", llm_col, "' not found in result data.")
    }

    # Validate boot_df contains required columns
    required_boot <- c("n_iter", "repetition", "item_id", "boot_mean", group_by)
    missing_boot <- setdiff(required_boot, names(boot_df))
    if (length(missing_boot) > 0) {
      stop("boot_df missing required columns: ", paste(missing_boot, collapse = ", "))
    }

    n_iter <- sort(unique(boot_df$n_iter))
    repetitions <- max(boot_df$repetition)
  }

  data <- sim_result[["data"]]
  data <- data[!is.na(data[[criterion_col]]), , drop = FALSE]

  # Correlations are computed per condition (as in boot_means()) and then
  # averaged over the conditions that are not part of group_by.
  cond_cols <- intersect(unique(c(group_by, ._condition_cols(sim_result))),
                         names(boot_df))

  # Criterion mean per item and condition
  crit <- stats::aggregate(
    data[[criterion_col]],
    by = list(key = ._group_keys(data, cond_cols), item_id = data$item_id),
    FUN = mean
  )
  names(crit)[3] <- "criterion"
  boot_df$key <- ._group_keys(boot_df, cond_cols)
  boot_df$criterion <- crit$criterion[match(paste(boot_df$key, boot_df$item_id),
                                            paste(crit$key, crit$item_id))]

  if (has_boot_df) {
    missing_groups <- setdiff(unique(crit$key), unique(boot_df$key))
    if (length(missing_groups) > 0) {
      warning("boot_df lacks ", length(missing_groups),
              " condition(s) present in the result; they are left out.", call. = FALSE)
    }
  }

  # One correlation per condition, n_iter and repetition (across items)
  per_rep <- dplyr::summarize(
    dplyr::group_by(boot_df, dplyr::across(dplyr::all_of(c(cond_cols, "n_iter", "repetition")))),
    cor = {
      ok <- stats::complete.cases(boot_mean, criterion)
      if (sum(ok) < 3) NA_real_ else
        suppressWarnings(stats::cor(boot_mean[ok], criterion[ok]))
    },
    n_items = sum(stats::complete.cases(boot_mean, criterion)),
    .groups = "drop"
  )

  # Average over conditions outside group_by, per repetition
  per_group <- dplyr::summarize(
    dplyr::group_by(per_rep, dplyr::across(dplyr::all_of(c(group_by, "n_iter", "repetition")))),
    cor = if (all(is.na(cor))) NA_real_ else mean(cor, na.rm = TRUE),
    n_items = max(n_items),
    .groups = "drop"
  )

  alpha <- (1 - ci_level) / 2
  out <- dplyr::summarize(
    dplyr::group_by(per_group, dplyr::across(dplyr::all_of(c(group_by, "n_iter")))),
    correlation = if (all(is.na(cor))) NA_real_ else mean(cor, na.rm = TRUE),
    cor_lb = if (all(is.na(cor))) NA_real_ else
      unname(stats::quantile(cor, alpha, na.rm = TRUE)),
    cor_ub = if (all(is.na(cor))) NA_real_ else
      unname(stats::quantile(cor, 1 - alpha, na.rm = TRUE)),
    cor_mcse = if (sum(!is.na(cor)) < 2) NA_real_ else ._se(cor),
    n = max(n_items),
    .groups = "drop"
  )
  as.data.frame(out)
}

#' Report missing answers
#'
#' @description
#' This function answers which models or conditions often fail to give a
#' usable answer. A call counts as missing when at least one field of your
#' `response_schema` (e.g. `rating`) is empty (`NA`), for example because
#' the request failed or the answer did not fit the schema. It counts such
#' calls per group and flags groups with many of them.
#'
#' Use it after a run to spot models or prompt variants that do not work
#' well. Missing answers can bias results if they happen more often for
#' some items or conditions than for others. The column `failure_reason`
#' of the result tells you why a call failed.
#'
#' @details
#' Columns added by the package (e.g. `tokens_in`), factor columns,
#' `simulation_id` and criterion columns added by [join_criterion()] are
#' ignored. All other columns are checked; in a result of
#' [llm_simulation()] these are the fields of your `response_schema`.
#'
#' @param sim_result A `sim_result` object returned by [llm_simulation()].
#' @param group_by Names of the columns to count missing answers for, as a
#'   character vector, e.g. `c("model", "system_prompt")`. Default `NULL`,
#'   which uses `"model"` plus every factor of the design. `"item"` stands for the column `item_id`.
#' @param threshold Share of missing answers above which a group is
#'   flagged, a number between `0` and `1`. Default `0.1` (more than 10
#'   percent missing).
#'
#' @return A data frame with one row per `group_by` combination, sorted
#'   from the highest share of missing answers to the lowest, with these
#'   columns:
#'   * the `group_by` columns;
#'   * `n`: number of calls;
#'   * `n_na`: number of calls with at least one missing schema field;
#'   * `n_out_of_range`: number of calls where at least one numeric answer
#'     was rejected because it lay outside a `value_range` (set in
#'     [llm_simulation()] or applied later with [apply_value_range()]);
#'     these are also counted in `n_na`, because the value becomes `NA`;
#'   * `na_rate`: `n_na` divided by `n`;
#'   * `flagged`: `TRUE` if `na_rate` is above `threshold`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(prompt = "Rate {{item}} in a {{style}} tone.",
#'                           items = c("A", "B"), models = "llama3.1:8b",
#'                           system_prompt = "",
#'                           factors = list(style = c("formal", "casual")))
#'   res <- llm_simulation(design, provider = "ollama", iterations = 2,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'   missingness_report(res)
#' }
missingness_report <- function(sim_result,
                               group_by = NULL,
                               threshold = 0.1) {

  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_item_alias(group_by, sim_result)
  checkmate::assertCharacter(group_by, null.ok = TRUE, min.len = 1, unique = TRUE, any.missing = FALSE)
  checkmate::assertNumeric(threshold, lower = 0, upper = 1, len = 1)

  data <- sim_result[["data"]]

  # Identify the design's factor columns to separate them from the
  # schema-derived content columns. NA rates are computed over content columns
  # only, and the default grouping is "model" + the factor columns.
  # Criterion columns (from join_criterion()) are not model output.
  factor_names <- ._get_factor_col_names(sim_result[["metadata"]], data)
  content_cols <- setdiff(names(data),
                          c(._result_meta_cols, factor_names, "simulation_id",
                            sim_result[["metadata"]][["criterion_cols"]]))
  if (length(content_cols) == 0) {
    stop("No schema-derived columns found in the result data.")
  }

  # Default grouping: model + factor columns
  if (is.null(group_by)) {
    group_by <- unique(c("model", factor_names))
    group_by <- group_by[group_by %in% names(data)]
  }

  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE)
  if (!all(group_by %in% names(data))) {
    stop("group_by columns must exist in the result data: ",
         paste(setdiff(group_by, names(data)), collapse = ", "))
  }

  # Per-row NA count across all schema-derived columns
  na_count <- rowSums(is.na(data[, content_cols, drop = FALSE]))
  # Calls with an answer rejected by a value_range (recognized through the
  # package's own failure_reason wording; counted separately from n_na)
  out_of_range <- ._out_of_range_rows(data)

  data |>
    dplyr::mutate(na_count = na_count, out_of_range = out_of_range) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarise(
      n = dplyr::n(),
      n_na = sum(na_count > 0),
      n_out_of_range = sum(out_of_range),
      na_rate = n_na / n,
      .groups = "drop"
    ) |>
    dplyr::mutate(flagged = na_rate > threshold) |>
    dplyr::arrange(dplyr::desc(na_rate))
}

#' Resolve per-run items vectors in a combined sim_result
#'
#' A combined `sim_result` (from [combine_simulations()] or
#' [extend_simulation()]) stores one argument list per simulated run in
#' `metadata$call_args` — a flat list whose order matches the order in
#' which `simulation_id` values first appear in the data. This helper maps
#' each `simulation_id` to the `items` vector of its own run.
#'
#' If the stored `call_args` list is named, the mapping is done by name
#' (robust to reordering or subsetting of the data). Otherwise the mapping
#' is positional and requires that the number of distinct `simulation_id`
#' values equals the number of stored `call_args` entries; a mismatch (for
#' example when two combined results share the same simulation IDs) results
#' in a clear error rather than a silently mis-resolved join.
#'
#' @param sim_result A `sim_result` object whose data contains a
#'   `simulation_id` column (combined result).
#'
#' @return A named list mapping each `simulation_id` value to the character
#'   vector of items used by that run.
#'
#' @keywords internal
._resolve_items_by_sim_id <- function(sim_result) {
  data      <- sim_result$data
  call_args <- sim_result[["metadata"]][["call_args"]]

  sim_ids <- unique(data$simulation_id)

  if (is.null(call_args) || !is.list(call_args) || length(call_args) == 0) {
    stop("Cannot join criterion data: the combined result does not store ",
         "per-run call_args in its metadata.")
  }

  # A single-run call_args object (one argument list) rather than a list of
  # per-run argument lists: only resolvable when there is exactly one
  # simulation ID in the data.
  all_per_run <- all(vapply(call_args, is.list, logical(1)))
  if (!all_per_run) {
    if (is.null(call_args$items)) {
      stop("Cannot join criterion data: the call_args stored in the combined ",
           "result metadata do not look like per-run argument lists.")
    }
    if (length(sim_ids) != 1L) {
      stop("Cannot join criterion data: the data contains ", length(sim_ids),
           " distinct simulation_id values but the metadata stores a single ",
           "run's call_args.")
    }
    return(stats::setNames(list(call_args$items), sim_ids))
  }

  # Note: entries whose items vector is NULL (stripped via strip_items /
  # remove_items) are returned as NULL here rather than erroring; callers
  # that need the actual text (join_criterion by = "item_text") check for
  # NULL themselves.

  # Named call_args: map by name (robust to reordering/subsetting of data).
  if (!is.null(names(call_args)) && all(sim_ids %in% names(call_args))) {
    items_by_id <- stats::setNames(
      lapply(call_args, `[[`, "items"),
      names(call_args)
    )
    return(items_by_id[sim_ids])
  }

  # Unnamed: positional mapping — the order of the flattened call_args list
  # matches the first-appearance order of simulation_id values in the data
  # (combine_simulations() concatenates data and metadata in the same order).
  if (length(sim_ids) != length(call_args)) {
    stop("Cannot join criterion data: the combined result has ",
         length(sim_ids), " distinct simulation_id values but ",
         length(call_args), " stored call_args entries; cannot map each run ",
         "to its items vector.")
  }

  stats::setNames(lapply(call_args, `[[`, "items"), sim_ids)
}

#' Assert that all runs of a combined sim_result use identical item vectors
#'
#' `item_id` is an index into each run's own `items` vector. Analyses that
#' group or sample on the raw `item_id` column across the runs of a
#' combined result ([boot_means()], [boot_correlations()], and
#' [aggregate_simulation()] with `group_by` containing `"item"` /
#' `"item_id"`) are only meaningful when every run used the *same* items
#' in the *same* order — otherwise "item 1" of run A and "item 1" of run B
#' are different stimuli and would be pooled silently. This helper detects
#' that situation and stops with a clear error. Single runs (no
#' `simulation_id` column) are always accepted.
#'
#' @param sim_result A `sim_result` object.
#' @param what Character scalar naming the calling function (used in the
#'   error message).
#'
#' @return `invisible(NULL)`; errors when the runs use different item
#'   vectors.
#'
#' @keywords internal
._assert_identical_item_sets <- function(sim_result, what) {
  data <- sim_result[["data"]]
  meta <- sim_result[["metadata"]]
  if (!("simulation_id" %in% names(data))) {
    return(invisible(NULL))
  }

  items_by_id <- ._resolve_items_by_sim_id(sim_result)
  n_items     <- meta[["n_items"]]

  # All runs' items vectors stripped (NULL): fall back to comparing the
  # recorded per-run item counts. Equal counts are treated as an identical
  # item set (the user stripped them, so the counts are the only evidence).
  if (length(items_by_id) > 0 &&
      all(vapply(items_by_id, is.null, logical(1)))) {
    counts <- if (is.null(n_items)) NULL else as.list(n_items)
    if (is.null(counts) || length(counts) != length(items_by_id) ||
        any(vapply(counts, is.null, logical(1)))) {
      stop(what, " cannot run on this combined result: the item sets were ",
           "stripped and the per-run item counts are not recorded, so the ",
           "runs cannot be verified to use identical items. Run ", what,
           " on each run separately.", call. = FALSE)
    }
    ref <- as.numeric(counts[[1]])
    if (any(!vapply(counts, function(x) as.numeric(x) == ref, logical(1)))) {
      stop(what, " cannot run on this combined result: the runs have ",
           "different item counts (",
           paste(vapply(counts, as.character, character(1)), collapse = ", "),
           ") and the item sets were stripped, so they cannot be verified ",
           "identical. Run ", what, " on each run separately, or combine ",
           "only runs with identical items.", call. = FALSE)
    }
    return(invisible(NULL))
  }

  # Some runs stripped, others not: the stripped runs cannot be verified
  # identical to the ones that retain their items.
  if (any(vapply(items_by_id, is.null, logical(1)))) {
    stop(what, " cannot run on this combined result: some runs have their ",
         "item sets stripped while others retain them, so the runs cannot be ",
         "verified to use identical items. Run ", what, " on each run ",
         "separately, or combine only runs with identical items.",
         call. = FALSE)
  }

  # All runs retain their items: require identical item vectors.
  first_id  <- names(items_by_id)[1]
  reference <- items_by_id[[first_id]]
  for (id in names(items_by_id)) {
    if (!identical(items_by_id[[id]], reference)) {
      stop(what, " cannot run on this combined result: the runs use ",
           "different item sets, but item_id is only meaningful relative ",
           "to each run's own items vector (e.g. item 1 of run '", first_id,
           "' and item 1 of run '", id, "' would be pooled as the same ",
           "item). Run ", what, " on each run separately, or combine only ",
           "runs that used identical items in identical order.", call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Add criterion values to simulation results
#'
#' @description
#' To judge a model's ratings, you need something to compare them with:
#' the criterion. These are reference values for the same items, for
#' example published human norms or values known to be true. This function
#' adds the criterion to the simulation result, so that each model call is
#' next to the criterion value of its item.
#'
#' This is the first step of every comparison. [compute_correlations()],
#' [compute_errors()], [boot_correlations()] and the plotting functions
#' expect a result that went through `join_criterion()`.
#'
#' @details
#' **Matching items.** By default, items are matched by their text: the
#' `key_col` column of `criterion` must contain exactly the item texts you
#' gave to [create_design()]. Each item may appear only once in
#' `criterion`; if a key appears more than once, the function stops with
#' an error. If you have several criterion values per item (e.g. ratings
#' of several people), average them first.
#'
#' **Matching by number.** With `by = "item_id"`, items are matched by
#' their position in the item list instead (`1` for the first item, `2`
#' for the second, ...). Use this if the item texts were removed from the
#' result (`strip_items = TRUE` in [llm_simulation()], or
#' [remove_items()]) and you do not want to supply them again via `items`.
#'
#' **Combined results.** In a result built with [combine_simulations()]
#' or [extend_simulation()], each row is matched using the items of its
#' own run, so the runs may use different items.
#'
#' **Name clashes.** A criterion column whose name already exists in the
#' result (other than `key_col`) gets the suffix `".criterion"`, e.g.
#' `model` becomes `model.criterion`.
#'
#' @param sim_result A `sim_result` object returned by [llm_simulation()],
#'   or a combined result from [combine_simulations()] or
#'   [extend_simulation()].
#' @param criterion A data frame with one row per item and the criterion
#'   values, e.g. a table of human norms or of true values. It needs a column that
#'   identifies the item (see `key_col`).
#' @param key_col Name of the column in `criterion` that identifies the
#'   item, as a string. With `by = "item_text"` (the default) it holds the
#'   item texts, e.g. `key_col = "word"`; with `by = "item_id"` it holds
#'   the item numbers.
#' @param add_cols Names of the `criterion` columns to add, as a character
#'   vector, e.g. `c("gold_rating")`. Default `NULL` adds all columns
#'   except `key_col`. Use it to leave out columns you do not need.
#' @param drop_unmatched What to do with calls whose item has no row in
#'   `criterion`. `TRUE` (default) removes them. `FALSE` keeps them and
#'   fills the criterion columns with `NA`.
#' @param by How items are matched, as a string:
#'   * `"item_text"` (default): by the item text. The result must still
#'     contain the item texts, or you supply them via `items`.
#'   * `"item_id"`: by the item's position in the item list (`1`, `2`,
#'     ...). `key_col` must then hold these whole numbers.
#' @param items The item texts, as a character vector in the order given
#'   to [create_design()]. Only needed with `by = "item_text"` when the
#'   result no longer contains them. They replace the stored items; in a
#'   combined result they are used for every run. Default `NULL` (use the
#'   stored items).
#'
#' @return The `sim_result` with the criterion columns added to its data.
#'   Calls are dropped or kept as set by `drop_unmatched`. The names of the
#'   added columns are stored in `metadata$criterion_cols`; other
#'   functions use this list to tell criterion columns from model output.
#'   Renamed columns (see Details) are listed in
#'   `metadata$criterion_col_renames`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(
#'     prompt = "Rate {{item}}.",
#'     items = c("Apple", "Banana"),
#'     models = "llama3.1:8b",
#'     system_prompt = ""
#'   )
#'   res <- llm_simulation(design, provider = "ollama", iterations = 2,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'
#'   # Criterion: one row per item, identified by its text in column "fruit"
#'   crit <- data.frame(
#'     fruit = c("Apple", "Banana"),
#'     gold_rating = c(4.2, 3.1),
#'     category = c("tropical", "tropical"),
#'     stringsAsFactors = FALSE
#'   )
#'
#'   joined <- join_criterion(res, crit, key_col = "fruit")
#'
#'   # Join on the integer item_id index instead of the item text. This works
#'   # even when the result's items have been stripped (strip_items / remove_items).
#'   crit_id <- data.frame(
#'     item_id = 1:2,
#'     gold_rating = c(4.2, 3.1),
#'     stringsAsFactors = FALSE
#'   )
#'   joined_id <- join_criterion(res, crit_id, key_col = "item_id", by = "item_id")
#' }
join_criterion <- function(sim_result, criterion, key_col, add_cols = NULL,
                           drop_unmatched = TRUE, by = "item_text",
                           items = NULL) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertDataFrame(criterion)
  checkmate::assertCharacter(key_col, len = 1, any.missing = FALSE)
  checkmate::assertLogical(drop_unmatched, len = 1, any.missing = FALSE)
  if (!by %in% c("item_text", "item_id")) {
    stop("by must be 'item_text' or 'item_id'.", call. = FALSE)
  }
  if (!is.null(items)) {
    checkmate::assertCharacter(items, min.len = 1, any.missing = FALSE,
                               .var.name = "items")
  }

  if (!key_col %in% names(criterion)) {
    stop("key_col '", key_col, "' not found in criterion data.")
  }

  # Determine which criterion columns to carry through
  if (is.null(add_cols)) {
    add_cols <- setdiff(names(criterion), key_col)
  } else {
    checkmate::assertCharacter(add_cols, min.len = 1, any.missing = FALSE)
    missing_cols <- setdiff(add_cols, names(criterion))
    if (length(missing_cols) > 0) {
      stop("add_cols columns not found in criterion: ",
           paste(missing_cols, collapse = ", "))
    }
    if (key_col %in% add_cols) {
      warning("key_col '", key_col, "' found in add_cols and will be ignored.")
      add_cols <- setdiff(add_cols, key_col)
    }
  }

  # Select relevant criterion columns
  crit <- criterion[, c(key_col, add_cols), drop = FALSE]

  # Retrieve simulation data
  data        <- sim_result$data
  is_combined <- "simulation_id" %in% names(data)

  # Resolve the item-text vector(s). When `items` is supplied it overrides
  # the stored items (which may be NULL after strip_items / remove_items);
  # for a combined result it is applied to every run.
  resolve_items <- function() {
    if (is_combined) {
      ids <- unique(data$simulation_id)
      if (!is.null(items)) {
        return(stats::setNames(rep(list(items), length(ids)), ids))
      }
      return(._resolve_items_by_sim_id(sim_result))
    }
    # Single run
    if (!is.null(items)) {
      return(items)
    }
    stored <- sim_result[["metadata"]][["call_args"]][["items"]]
    if (is.null(stored)) {
      stop("join_criterion(by = 'item_text') needs the item text, but the ",
           "stored items vector is NULL (stripped). Supply the items via the ",
           "'items' argument, or use by = 'item_id'.", call. = FALSE)
    }
    stored
  }

  # Each item must have at most one criterion row; duplicates would copy
  # simulation rows and fake extra observations.
  dup_keys <- unique(criterion[[key_col]][duplicated(criterion[[key_col]])])
  if (length(dup_keys) > 0) {
    stop("key_col '", key_col, "' has duplicated values in the criterion data: ",
         paste(utils::head(dup_keys, 5), collapse = ", "),
         if (length(dup_keys) > 5) ", ..." else "",
         ". Keep one row per item (e.g. aggregate the criterion first).",
         call. = FALSE)
  }

  if (by == "item_id") {
    # Join on the integer item_id index. No item text is required, so this
    # works even when the items vector has been stripped from the result's
    # metadata.
    if (anyNA(data$item_id)) {
      stop("item_id contains NA values.", call. = FALSE)
    }
    key_vals <- criterion[[key_col]]
    if (anyNA(key_vals)) {
      stop("key_col '", key_col, "' contains NA values; cannot join on item_id.",
           call. = FALSE)
    }
    if (!is.numeric(key_vals) || any(key_vals %% 1 != 0) || any(key_vals < 1)) {
      stop("key_col '", key_col, "' must contain whole, positive item_id values ",
           "when by = 'item_id'.", call. = FALSE)
    }
    with_text <- data
    transient <- NULL
  } else {
    # by == "item_text": resolve the per-row item text (requires the items).
    if (is_combined) {
      # Combined result: item_id is only meaningful relative to each run's
      # own items vector, so resolve the item text per row using each run's
      # items (see ._resolve_items_by_sim_id()).
      items_by_id <- resolve_items()

      # A NULL entry means that run's items were stripped and no `items`
      # override was supplied; item_text joining cannot proceed.
      null_ids <- names(items_by_id)[vapply(items_by_id, is.null, logical(1))]
      if (length(null_ids) > 0) {
        stop("join_criterion(by = 'item_text') needs the item text, but the ",
             "stored items are NULL (stripped) for run(s): ",
             paste(null_ids, collapse = ", "), ". Supply the items via the ",
             "'items' argument, or use by = 'item_id'.", call. = FALSE)
      }

      # Per-run validation of item_id
      for (id in names(items_by_id)) {
        items_vec <- items_by_id[[id]]
        sub_idx   <- which(data$simulation_id == id)
        sub_ids   <- data$item_id[sub_idx]
        if (anyNA(sub_ids)) {
          stop("item_id contains NA values in simulation '", id, "'.")
        }
        if (any(sub_ids %% 1 != 0)) {
          stop("item_id values must be whole numbers in simulation '", id, "'.")
        }
        if (any(sub_ids < 1 | sub_ids > length(items_vec))) {
          stop("item_id values in simulation '", id, "' are out of range for ",
               "its items vector (", length(items_vec), " item(s)).")
        }
        if (anyDuplicated(items_vec)) {
          warning("Duplicate values in the items vector of simulation '", id,
                  "'; the join may produce duplicate rows.")
        }
      }

      # Per-row item text, preserving the original row order
      item_text <- character(nrow(data))
      for (id in names(items_by_id)) {
        idx <- which(data$simulation_id == id)
        item_text[idx] <- items_by_id[[id]][data$item_id[idx]]
      }

      with_text <- data
      with_text$item_text <- item_text
    } else {
      # Single-run result
      items_vec <- resolve_items()

      # Validate item_id: no NAs, and all values in range
      if (anyNA(data$item_id)) {
        stop("item_id contains NA values.")
      }
      if (any(data$item_id < 1 | data$item_id > length(items_vec))) {
        stop("item_id values in simulation data are out of range for the items vector.")
      }

      # Warn if items has duplicates — join will fan out rows
      if (anyDuplicated(items_vec)) {
        warning("Duplicate values in the items vector; the join may produce duplicate rows.")
      }

      # Build item_id -> item_text lookup table
      item_lookup <- data.frame(
        item_id   = seq_along(items_vec),
        item_text = items_vec,
        stringsAsFactors = FALSE
      )

      with_text <- dplyr::left_join(data, item_lookup, by = "item_id")
    }
    transient <- "item_text"
  }

  # Detect and rename criterion columns that clash with simulation columns.
  # key_col is excluded because it is consumed by the join and never lands in
  # the result; the transient helper column (item_text, item_text mode only)
  # is excluded for the same reason.
  result_cols    <- names(data)
  crit_payload   <- setdiff(names(crit), key_col)   # cols that will land in result
  dup_cols       <- intersect(crit_payload, c(result_cols, transient))
  rename_map     <- character(0)

  if (length(dup_cols) > 0) {
    rename_map <- stats::setNames(paste0(dup_cols, ".criterion"), dup_cols)
    colnames(crit)[colnames(crit) %in% dup_cols] <-
      rename_map[colnames(crit)[colnames(crit) %in% dup_cols]]
  }

  # Join criterion on the resolved join column (item_text or item_id) == key_col
  join_on   <- if (is.null(transient)) "item_id" else transient
  join_by_vec <- stats::setNames(key_col, join_on)
  if (drop_unmatched) {
    joined <- dplyr::inner_join(with_text, crit, by = join_by_vec)
  } else {
    joined <- dplyr::left_join(with_text, crit, by = join_by_vec)
  }

  # Drop the transient helper column (item_text mode only)
  if (!is.null(transient)) {
    joined[[transient]] <- NULL
  }

  # Criterion columns in the joined result (after renaming, key excluded)
  crit_join_cols <- setdiff(names(crit), key_col)

  # Build rename-map data frame only when renames actually occurred
  rename_df <- if (length(rename_map) > 0) {
    data.frame(
      original = names(rename_map),
      renamed  = unname(rename_map),
      stringsAsFactors = FALSE
    )
  } else {
    NULL
  }

  # Update sim_result
  sim_result$data                             <- joined
  sim_result$metadata$criterion_cols          <- crit_join_cols
  sim_result$metadata$criterion_col_renames   <- rename_df

  sim_result
}
