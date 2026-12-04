#' Confidence interval of a mean
#'
#' The mean of `x` plus or minus a t quantile with n - 1 degrees of freedom
#' times its standard error (n = number of non-missing values), as in
#' `aggregate_simulation()`. The SE is estimated from the same few values
#' (e.g. one correlation per iteration), so a normal quantile would give
#' intervals that are too narrow when n is small.
#'
#' @param x Numeric vector.
#' @param p Confidence level.
#' @param which `"both"`, `"lower"` or `"upper"`.
#'
#' @return Named numeric vector (`lower`, `upper`), or one of them; `NA`
#'   with fewer than two values.
#'
#' @noRd
._ci <- function(x, p = .95, which = "both") {
  m <- mean(x, na.rm = TRUE)
  s <- ._se(x)
  n <- sum(!is.na(x))
  q <- if (n >= 2) stats::qt(p + (1 - p) / 2, df = n - 1) else NA_real_
  r <- c(lower = m - q * s, upper = m + q * s)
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
#' @noRd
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
#' @noRd
._condition_cols <- function(sim_result) {
  factors <- ._factor_names(sim_result[["metadata"]])
  cols <- c("model", "system_prompt", "temperature", factors, "simulation_id")
  intersect(cols, names(sim_result[["data"]]))
}

#' Default grouping: model and every setting that was varied
#'
#' Used when `group_by` is `NULL`. `model` is always included; system
#' prompt, temperature and design factors only when they hold more than one
#' value in the data, so that settings held constant add no column.
#' `simulation_id` is added only when the runs of a combined result cannot be
#' pooled (`._runs_can_be_pooled()`): they then differ in a setting without a
#' column of its own (prompt, items, schema, provider, server, model
#' settings), and averaging over them would mix different studies. Runs that
#' differ only in their iterations, models, system prompts or factor levels
#' are pooled or kept apart by those columns.
#'
#' @param sim_result A sim_result object.
#'
#' @return Character vector of column names, starting with `"model"`.
#'
#' @noRd
._varied_setting_cols <- function(sim_result) {
  data <- sim_result[["data"]]
  settings <- setdiff(._condition_cols(sim_result), c("model", "simulation_id"))
  is_varied <- vapply(settings, function(col) length(unique(data[[col]])) > 1,
                      logical(1))
  cols <- c(intersect("model", names(data)), settings[is_varied])
  if ("simulation_id" %in% names(data) && !._runs_can_be_pooled(sim_result)) {
    cols <- c(cols, "simulation_id")
  }
  cols
}

#' Resolve the group_by argument of the analysis functions
#'
#' `NULL` becomes the default grouping (`._varied_setting_cols()`), and
#' `"item"` stands for the column `item_id`.
#'
#' @param group_by The `group_by` argument.
#' @param sim_result A sim_result object.
#'
#' @return Character vector of column names (or `group_by` unchanged when
#'   it is not character, so that the caller's checks report it).
#'
#' @noRd
._resolve_group_by <- function(group_by, sim_result) {
  if (is.null(group_by)) return(._varied_setting_cols(sim_result))
  ._resolve_item_alias(group_by, sim_result)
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
#' @noRd
._group_keys <- function(df, cols) {
  if (length(cols) == 0) return(rep("", nrow(df)))
  parts <- lapply(cols, function(col) {
    x <- as.character(df[[col]])
    x[is.na(x)] <- "\u0001NA"
    x
  })
  do.call(paste, c(parts, sep = "\u0002"))
}

#' The criterion and group columns of a comparison
#'
#' The checks that [evaluate_correlations()], [evaluate_errors()] and
#' [boot_correlations()] share: the criterion column must be one of the
#' criterion columns added by [join_criterion()] and must hold numbers,
#' and `group_by` must name existing columns.
#'
#' @param sim_result The result to check.
#' @param criterion_col Criterion column name.
#' @param group_by Grouping columns.
#'
#' @return `NULL`, invisibly; an error if a check fails.
#'
#' @noRd
._check_criterion_columns <- function(sim_result, criterion_col, group_by) {
  checkmate::assertCharacter(criterion_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)
  if (is.null(sim_result$metadata$criterion_cols)) {
    stop("No criterion columns found. Have you run join_criterion() yet?")
  }
  data <- sim_result[["data"]]
  ._check_columns(criterion_col, data, "criterion_col")
  if (!is.numeric(data[[criterion_col]]) && !is.logical(data[[criterion_col]])) {
    stop("criterion_col '", criterion_col, "' must hold numbers, but it is of type ",
         class(data[[criterion_col]])[1], ". Correlations and errors need numeric ",
         "values.", call. = FALSE)
  }
  if (!criterion_col %in% sim_result$metadata$criterion_cols) {
    stop("criterion_col '", criterion_col, "' is not a criterion column. ",
         "Criterion columns are: ", paste(sim_result$metadata$criterion_cols, collapse = ", "))
  }
  ._check_columns(group_by, data, "group_by")
}

#' Validate inputs for comparison functions
#' @noRd
._validate_comparison_inputs <- function(sim_result, llm_col, criterion_col, group_by) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(llm_col, len = 1, any.missing = FALSE)
  ._check_criterion_columns(sim_result, criterion_col, group_by)
  data <- sim_result[["data"]]
  ._check_columns(llm_col, data, "llm_col")
  if (!is.numeric(data[[llm_col]]) && !is.logical(data[[llm_col]])) {
    stop("llm_col '", llm_col, "' must hold numbers, but it is of type ",
         class(data[[llm_col]])[1], ". Correlations and errors need numeric ",
         "values.", call. = FALSE)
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
#' here is one combination of model, system prompt and factor levels (and
#' temperature, where it differs between the runs of a combined result),
#' plus the run (`simulation_id`) in a combined result; unlike
#' `condition_id`, it does not include the item, because the correlation
#' is computed across items. The
#' `group_by` columns are added to this split as well. Within each unit,
#' the model's ratings of all items are correlated with the criterion
#' ratings of the same items. The correlations of all units that share
#' the same `group_by` values are then averaged. With the default
#' `group_by = NULL`, every combination of model and varied settings is
#' its own group (and every run, when the runs of a combined result differ
#' in other settings), so only iterations are averaged. With
#' `group_by = "model"`, you get one correlation per model, averaged over
#' all its system prompts and factor levels.
#'
#' **Precision of the average (`se`, `ci_lower`, `ci_upper`).** `se` is
#' the standard error of `correlation`: the standard deviation of the
#' single correlations divided by the square root of their number. It
#' shows how precisely the average is estimated from the iterations you ran
#' and shrinks as you run more iterations. `ci_lower` and `ci_upper` are a
#' confidence interval for `correlation`: `correlation` plus or minus a
#' t quantile (with the number of single correlations minus one degrees
#' of freedom) times `se`, kept between `-1` and `1`.
#'
#' **Uncertainty of a single correlation (`avg_ci_lower`,
#' `avg_ci_upper`).** Each single correlation also gets its own confidence
#' interval from `stats::cor.test()`, which depends mainly on the number of
#' items. `avg_ci_lower` and `avg_ci_upper` are the averages of these
#' bounds: the typical confidence interval of the correlation of one
#' iteration, i.e. of a study that asked the model once per item. Unlike
#' `ci_lower` and `ci_upper`, they do not get narrower with more
#' iterations. `cor.test()` gives no interval for 3 or fewer items; these
#' bounds are `NA` then.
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
#' @param group_by Names of the columns to report results for, as a character
#'   vector. You get one row per combination of their values. Default `NULL`:
#'   `model` plus every setting that was varied, i.e. the factors of your
#'   design and `system_prompt` where they have more than one value in the data
#'   (`temperature` only where it differs, e.g. between the runs of a combined
#'   result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). Give e.g. `"model"` to average over all other settings, or
#'   `c("model", "style")` to keep only the factor `style` apart. `"item"` (the
#'   column `item_id`) is accepted but not useful here, because each
#'   correlation is computed across the items.
#' @param ci_level Confidence level of the intervals, a number between `0`
#'   and `1`. Default `0.95` (95 percent intervals).
#' @param min_n Smallest number of items (with both a model and a
#'   criterion value) needed to compute a correlation, a whole number of at
#'   least 3 (with two items, every correlation is -1 or 1). Default `3`.
#'
#' @return A data frame with one row per `group_by` combination and these
#'   columns (see Details):
#'   * the `group_by` columns;
#'   * `correlation`: the average correlation of single iterations with
#'     the criterion;
#'   * `se`: standard error of `correlation`;
#'   * `ci_lower`, `ci_upper`: confidence interval of `correlation`, based
#'     on `se`;
#'   * `avg_ci_lower`, `avg_ci_upper`: the confidence intervals of the
#'     single iterations' correlations, averaged (the typical uncertainty
#'     of one iteration's correlation, not an interval for `correlation`);
#'   * `n`: the largest number of items used in a single correlation.
#'
#'   [boot_correlations()] uses the same names, but its `se` and
#'   `ci_lower`/`ci_upper` describe the precision of the bootstrap, not
#'   the variation between iterations (see its Details).
#'
#' @seealso [boot_correlations()] for correlations of ratings averaged over
#'   several iterations, [evaluate_errors()] for the size of rating
#'   differences, [plot_correlations()] to plot the result.
#'
#' @export
#'
#' @examples
#' joined <- join_criterion(example_sim, example_criterion,
#'                          key_col = "item_text", add_cols = "gold_rating")
#'
#' # One average correlation per model and level of the factor `example`
#' # (the default: model and every varied setting)
#' evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating")
#'
#' # One average correlation per model, averaged over the factor levels
#' evaluate_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                      group_by = "model")
#'
evaluate_correlations <- function(sim_result,
                                 llm_col,
                                 criterion_col,
                                 group_by = NULL,
                                 ci_level = 0.95,
                                 min_n = 3) {
  ## Validate function input
  group_by <- ._resolve_group_by(group_by, sim_result)
  ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
  ._check_ci_level(ci_level)
  checkmate::assertInt(min_n, lower = 3)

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
      row[["single_lower"]] <- NA_real_
      row[["single_upper"]] <- NA_real_
      row[["n_items"]] <- n_complete
      return(row)
    }

    # Equal values in all items give no correlation; this is reported once
    # for all units after the loop instead of once per unit
    # as.numeric(): yes/no (logical) columns count as 1/0
    ct <- suppressWarnings(stats::cor.test(
      as.numeric(llm_vals[complete]), as.numeric(crit_vals[complete]),
      method = "pearson", conf.level = ci_level
    ))

    # cor.test() gives no confidence interval for 3 or fewer pairs
    ci <- if (is.null(ct$conf.int)) c(NA_real_, NA_real_) else ct$conf.int
    row <- grp[1, group_by, drop = FALSE]
    row[["correlation"]] <- as.numeric(ct$estimate)
    row[["single_lower"]] <- ci[1]
    row[["single_upper"]] <- ci[2]
    row[["n_items"]] <- n_complete
    row
  })

  raw_correlations <- dplyr::bind_rows(results)
  ._warn_constant_units(raw_correlations, min_n)

  ## Average per group_by combination. Units with too few complete pairs
  ## (correlation = NA) are left out of all averages; groups in which every
  ## unit is NA stay NA.
  raw_correlations |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarize(
      correlation_mean = if (all(is.na(correlation))) NA_real_ else mean(correlation, na.rm = TRUE),
      se = if (sum(!is.na(correlation)) < 2) NA_real_ else ._se(correlation),
      ci_lower = if (all(is.na(correlation))) NA_real_ else unname(._clip_ci(correlation, p = ci_level, which = "lower")),
      ci_upper = if (all(is.na(correlation))) NA_real_ else unname(._clip_ci(correlation, p = ci_level, which = "upper")),
      avg_ci_lower = if (all(is.na(single_lower))) NA_real_ else mean(single_lower, na.rm = TRUE),
      avg_ci_upper = if (all(is.na(single_upper))) NA_real_ else mean(single_upper, na.rm = TRUE),
      n = max(n_items),
      .groups = "drop"
    ) |>
    dplyr::rename(correlation = correlation_mean) |>
    as.data.frame()
}

#' Warn once about units without a correlation because of equal values
#'
#' A unit (one iteration of one condition) whose ratings or criterion
#' values are all the same has no correlation and is left out of the
#' averages. Units with too few items are not counted here.
#'
#' @param raw Correlations per unit, with `correlation` and `n_items`.
#' @param min_n Smallest number of items for a correlation.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_constant_units <- function(raw, min_n) {
  constant <- is.na(raw$correlation) & raw$n_items >= min_n
  if (any(constant)) {
    warning(sum(constant), " of ", nrow(raw), " units (one iteration of one ",
            "condition) have the same rating or the same criterion value for all ",
            "items, so they have no correlation and are left out of the averages.",
            call. = FALSE)
  }
  invisible(NULL)
}

#' Measure how far model ratings are from criterion values
#'
#' @description
#' This function answers how large the typical difference is between a
#' model's rating and the criterion value of the same item (e.g. a human
#' rating or the true value). A correlation (see [evaluate_correlations()])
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
#' in `group_by`. With the default `group_by = NULL`, every combination of
#' model and varied settings is its own group, so the MAE covers its
#' iterations and items. With `group_by = "model"`, the MAE of a model
#' covers all its system prompts, factor levels and iterations. Calls
#' without a model rating or without a criterion value are left out.
#'
#' @inheritParams evaluate_correlations
#' @param group_by Names of the columns to report results for, as a character
#'   vector. You get one row per combination of their values. Default `NULL`:
#'   `model` plus every setting that was varied, i.e. the factors of your
#'   design and `system_prompt` where they have more than one value in the data
#'   (`temperature` only where it differs, e.g. between the runs of a combined
#'   result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). Give e.g. `"model"` to pool all other settings, or `c("model",
#'   "item")` for the errors of each model on each item; `"item"` stands for
#'   the column `item_id`.
#'
#' @return A data frame with one row per `group_by` combination and these
#'   columns:
#'   * the `group_by` columns;
#'   * `mae`: mean absolute error;
#'   * `rmse`: root mean square error;
#'   * `n`: number of calls used (those with both a model and a criterion
#'     rating). `mae` and `rmse` are `NA` when `n` is `0`.
#'
#' @seealso [evaluate_correlations()] for agreement in the order of the
#'   items.
#'
#' @export
#'
#' @examples
#' joined <- join_criterion(example_sim, example_criterion,
#'                          key_col = "item_text", add_cols = "gold_rating")
#' evaluate_errors(joined, llm_col = "rating", criterion_col = "gold_rating")
#'
evaluate_errors <- function(sim_result,
                           llm_col,
                           criterion_col,
                           group_by = NULL) {
  group_by <- ._resolve_group_by(group_by, sim_result)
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

  as.data.frame(dplyr::bind_rows(results))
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
#' pass them to [boot_correlations()] via `boot_means_result`.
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
#' **Which ratings are drawn together.** The ratings of an item are drawn
#' only from the ratings this item received in one condition. A condition
#' is one combination of model, system prompt and the levels of the
#' design's factors (e.g. `example`), and of temperature where it differs
#' between the runs of a combined result. So ratings of different items,
#' and ratings from different conditions, are never mixed. In particular,
#' an item's mean always comes from the ratings of one model; to average
#' over models, leave `model` out of `group_by` in [boot_correlations()],
#' which then averages the correlations of the models. Columns you name in
#' `group_by` are resampled separately in the same way, even if they are
#' not part of the design (e.g. a column you added yourself).
#'
#' **What the output contains.** `boot_means()` does not average over
#' models or other conditions: each row of its output is the simulated
#' mean of one item in one condition, for one `n_iter` value and one
#' repetition. To show which condition a row belongs to, the output always
#' has the columns `model`, `system_prompt`, `temperature` and one column
#' per factor of the design, plus any further `group_by` columns. Averaging
#' over conditions happens only afterwards, in [boot_correlations()]: its
#' output has just the columns named in its `group_by`, e.g. no `model`
#' column with `group_by = "example"`.
#'
#' **Combined results.** Runs that differ only in their iterations (same
#' prompt, items, response schema, provider, server and model settings)
#' are one pool: e.g. a run with 20 iterations extended by 20 more allows
#' `n_iter` up to 40. Runs that differ in anything else are resampled
#' separately, like different conditions, and the output then has a
#' `simulation_id` column. To resample the runs separately in any case,
#' add `"simulation_id"` to `group_by`.
#'
#' **Missing ratings.** Failed calls (rating `NA`) are left out before
#' drawing, so each item is resampled from its valid ratings only.
#'
#' **Too large `n_iter` values.** Values of `n_iter` larger than the number
#' of iterations collected per item are dropped with a warning, because
#' drawing more ratings than were collected only repeats them. If no value
#' is left, the function stops with an error. The default (`n_iter =
#' NULL`) only uses values that fit. This is checked per condition: in a
#' combined result where one model has 5 iterations and another 20, the
#' values above 5 are dropped for the first model only (with a warning if
#' you set `n_iter` yourself, with a message for the default), so its
#' curve in [boot_correlations()] ends at 5.
#'
#' **Combined results.** In a result built with [combine_simulations()] or
#' [extend_simulation()], `item_id` (the position of an item in the item
#' list) is treated as the same item in every run. All runs must therefore
#' have used the same items in the same order; otherwise the function
#' stops with an error. Adding iterations with [extend_simulation()] keeps
#' the items, so it is not affected. Runs with different items have to be
#' analyzed one at a time. Unlike [aggregate_simulation()], this check
#' always runs, because resampling always happens per item.
#'
#' @inheritParams evaluate_correlations
#' @param sim_result A `sim_result` object returned by [llm_simulation()]
#'   (criterion columns are not needed).
#' @param group_by Names of columns whose values are resampled separately, as a
#'   character vector. Default `NULL`: `model` plus every setting that was
#'   varied, i.e. the factors of your design and `system_prompt` where they
#'   have more than one value in the data (`temperature` only where it differs,
#'   e.g. between the runs of a combined result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). Conditions (see Details) are
#'   always resampled separately, so this matters only for further columns,
#'   e.g. a column you added yourself. `"item"` stands for the column
#'   `item_id`.
#' @param n_iter The numbers of iterations to simulate, as a vector of
#'   whole numbers. For example, `n_iter = c(1, 10)` simulates studies that
#'   asked the model once and ten times per item. Default `NULL`: the steps
#'   1, 2, 5, 10, 20, 50, 100, ... up to the number of iterations you
#'   collected per item, plus that number itself (e.g. 1, 2, 5, 10, 20 for
#'   a run with 20 iterations).
#' @param repetitions How often the random drawing is repeated for each
#'   `n_iter` value, a whole number. Default `100`. More repetitions give
#'   more stable results but take longer.
#' @param seed A whole number that fixes the random draws, so the same
#'   call gives the same result again. The random number
#'   state of your R session is left unchanged. Default `NULL` (different
#'   draws each time).
#'
#' @return A data frame with one row per condition, `n_iter` value,
#'   repetition and item, and these columns:
#'   * the columns that define a condition: `model`, `system_prompt`,
#'     `temperature`, one column per factor of the design, any further
#'     `group_by` columns, and `simulation_id` when the runs of a combined
#'     result are resampled separately (see Details);
#'   * `n_iter`: the number of ratings drawn;
#'   * `repetition`: the number of the repetition (`1` to `repetitions`);
#'   * `item_id`: the item;
#'   * `boot_mean`: the mean of the drawn ratings.
#'
#' @export
#'
#' @examples
#' # Simulated item means for 1, 5 and 20 ratings per item
#' means <- boot_means(example_sim, llm_col = "rating",
#'                     n_iter = c(1, 5, 20), repetitions = 10)
#' head(means)
#'
boot_means <- function(sim_result,
                       llm_col,
                       group_by = NULL,
                       n_iter = NULL,
                       repetitions = 100,
                       seed = NULL) {
  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_group_by(group_by, sim_result)
  checkmate::assertCharacter(llm_col, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)
  checkmate::assertIntegerish(n_iter, min.len = 1, lower = 1, null.ok = TRUE)
  checkmate::assertInt(repetitions, lower = 1)
  checkmate::assertInt(seed, null.ok = TRUE)

  data <- sim_result[["data"]]

  ._check_columns(llm_col, data, "llm_col")
  if (!is.numeric(data[[llm_col]]) && !is.logical(data[[llm_col]])) {
    stop("llm_col '", llm_col, "' must hold numbers, but it is of type ",
         class(data[[llm_col]])[1], ". Means can only be computed from ",
         "numeric answers.", call. = FALSE)
  }
  ._check_columns(group_by, data, "group_by")

  # item_id is only meaningful within each run's own items vector: refuse
  # to pool rows of runs that used different item sets.
  ._assert_identical_item_sets(sim_result, "boot_means()")

  # Resampling happens within each condition, so ratings of different
  # conditions are never mixed in one item mean. item_id is left out here
  # because the output has one row per item anyway. Runs that differ only
  # in their iterations are one pool (e.g. a run extended with more
  # iterations), unless simulation_id is asked for in group_by.
  cond_cols <- setdiff(unique(c(group_by, ._condition_cols(sim_result))), "item_id")
  if (!"simulation_id" %in% group_by && ._runs_can_be_pooled(sim_result)) {
    cond_cols <- setdiff(cond_cols, "simulation_id")
  }

  # Sample sizes that fit the iterations collected, overall and per condition
  iterations <- ._iterations_per_condition(data, cond_cols)
  default_n_iter <- is.null(n_iter)
  if (default_n_iter) n_iter <- ._default_n_iter(max(iterations))
  n_iter <- ._drop_large_n_iter(n_iter, max(iterations))
  ._report_short_conditions(iterations, n_iter, data, cond_cols,
                            as_warning = !default_n_iter)

  # Failed calls are left out before drawing
  data <- data[!is.na(data[[llm_col]]), , drop = FALSE]
  keys <- ._group_keys(data, cond_cols)
  conditions <- split(seq_len(nrow(data)), factor(keys, levels = unique(keys)))

  # Simulated item means of one condition, with its condition columns
  resample_condition <- function(key) {
    sizes <- n_iter[n_iter <= iterations[[key]]]
    # A condition with fewer iterations than every n_iter is left out
    if (length(sizes) == 0) return(NULL)
    rows <- conditions[[key]]
    ratings <- split(data[[llm_col]][rows], data$item_id[rows])
    means <- ._resample_item_means(ratings, sizes, repetitions)
    cbind(data[rep(rows[1], nrow(means)), cond_cols, drop = FALSE], means,
          row.names = NULL)
  }
  draw <- function() dplyr::bind_rows(lapply(names(conditions), resample_condition))

  if (is.null(seed)) draw() else ._with_local_seed(seed, draw())
}

#' Number of iterations collected per condition
#'
#' Counts how often each item was called in each condition and takes the
#' largest count per condition. Failed calls are counted, since they were
#' made.
#'
#' @param data Result data.
#' @param cond_cols Columns that define a condition.
#'
#' @return Named integer vector, one value per condition, named by the
#'   condition key of `._group_keys()`.
#'
#' @noRd
._iterations_per_condition <- function(data, cond_cols) {
  calls <- table(._group_keys(data, cond_cols), data$item_id)
  apply(calls, 1, max)
}

#' Drop n_iter values above the iterations collected
#'
#' Drawing more ratings than were collected only repeats them, so such
#' values are dropped with a warning.
#'
#' @param n_iter Requested numbers of iterations.
#' @param max_iter Largest number of iterations in any condition.
#'
#' @return The values of `n_iter` that are at most `max_iter`; an error if
#'   none is left.
#'
#' @noRd
._drop_large_n_iter <- function(n_iter, max_iter) {
  too_large <- n_iter[n_iter > max_iter]
  if (length(too_large) > 0) {
    warning("n_iter value(s) ", paste(too_large, collapse = ", "),
            " exceed the ", max_iter, " iterations available per item and are dropped.",
            call. = FALSE)
  }
  n_iter <- n_iter[n_iter <= max_iter]
  if (length(n_iter) == 0) {
    stop("No n_iter value is within the available iterations (", max_iter, ").",
         call. = FALSE)
  }
  n_iter
}

#' Report conditions with fewer iterations than the largest n_iter
#'
#' Such conditions leave out the larger `n_iter` values (see
#' `boot_means()`); a condition with fewer iterations than every `n_iter`
#' is left out entirely. One warning, or one message for the default
#' `n_iter`, names the first five of them with their number of iterations.
#'
#' @param iterations Iterations per condition, from
#'   `._iterations_per_condition()`.
#' @param n_iter The `n_iter` values in use.
#' @param data,cond_cols Result data and condition columns, for the labels.
#' @param as_warning `TRUE` for a warning, `FALSE` for a message.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._report_short_conditions <- function(iterations, n_iter, data, cond_cols, as_warning) {
  largest <- max(n_iter)
  short <- names(iterations)[iterations < largest]
  if (length(short) == 0) return(invisible(NULL))

  first_rows <- match(short, ._group_keys(data, cond_cols))
  listed <- paste0(._condition_labels(data, cond_cols, first_rows),
                   " (", iterations[short], ")")
  more <- length(listed) - 5
  n_left_out <- sum(iterations[short] < min(n_iter))
  text <- paste0("Some conditions have fewer iterations than the largest n_iter (",
                 largest, "); larger n_iter values are left out for them. ",
                 if (n_left_out > 0) paste0(n_left_out, " condition(s) have fewer ",
                                            "iterations than every n_iter and are ",
                                            "left out entirely. "),
                 "Iterations per condition: ",
                 paste(utils::head(listed, 5), collapse = "; "),
                 if (more > 0) paste0("; and ", more, " more"), ".")
  if (as_warning) warning(text, call. = FALSE) else message(text)
  invisible(NULL)
}

#' Readable labels of conditions
#'
#' Builds labels such as `"model = llama3.1:8b, example = both_anchors"`
#' from the condition columns of the given rows. Columns with a single
#' value in the whole data are left out, since they do not tell conditions
#' apart.
#'
#' @param data Result data.
#' @param cols Condition columns.
#' @param rows Row numbers, one per condition to label.
#'
#' @return Character vector, one label per element of `rows`.
#'
#' @noRd
._condition_labels <- function(data, cols, rows) {
  varying <- Filter(function(col) length(unique(data[[col]])) > 1, cols)
  if (length(varying) == 0) varying <- cols
  parts <- lapply(varying, function(col) {
    paste0(col, " = ", as.character(data[[col]][rows]))
  })
  do.call(paste, c(parts, sep = ", "))
}

#' Simulated item means for several sample sizes
#'
#' For each value of `n_iter` and each repetition, draws that many ratings
#' per item with replacement and averages them.
#'
#' @param ratings List of rating vectors, one per item, named by `item_id`.
#' @param n_iter Numbers of ratings to draw.
#' @param repetitions Number of repetitions per `n_iter` value.
#'
#' @return Data frame with columns `n_iter`, `repetition`, `item_id` and
#'   `boot_mean`; for each `n_iter` value, all items of repetition 1, then
#'   of repetition 2, and so on.
#'
#' @noRd
._resample_item_means <- function(ratings, n_iter, repetitions) {
  item_ids <- as.integer(names(ratings))
  n_items <- length(ratings)
  draw_mean <- function(x, size) mean(x[sample.int(length(x), size, replace = TRUE)])

  one_size <- function(size) {
    # One column per repetition, one row per item
    means <- vapply(seq_len(repetitions),
                    function(r) vapply(ratings, draw_mean, numeric(1), size = size),
                    numeric(n_items))
    data.frame(
      n_iter     = size,
      repetition = rep(seq_len(repetitions), each = n_items),
      item_id    = rep(item_ids, times = repetitions),
      boot_mean  = as.vector(matrix(means, nrow = n_items))
    )
  }
  do.call(rbind, lapply(n_iter, one_size))
}

#' Default numbers of iterations for the resampling functions
#'
#' The steps 1, 2, 5, 10, 20, 50, 100, ... up to `max_iter`, plus `max_iter`
#' itself, so the curve always ends at the number of iterations collected.
#'
#' @param max_iter Largest number of iterations per item in the data.
#'
#' @return Sorted numeric vector (numeric like values given by the user,
#'   so the `n_iter` column has the same type either way).
#'
#' @noRd
._default_n_iter <- function(max_iter) {
  steps <- as.vector(outer(c(1, 2, 5), 10^(0:ceiling(log10(max_iter)))))
  sort(unique(c(steps[steps <= max_iter], as.numeric(max_iter))))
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
#' condition: one combination of model, system prompt and factor levels,
#' and of temperature where it differs between the runs of a combined
#' result (not including the item, because the correlation is computed
#' across items). Runs of a combined result that differ only in
#' their iterations are one pool (see [boot_means()]); other runs are
#' separate conditions. Within each repetition, the correlations of the
#' conditions in a `group_by` combination are averaged (each condition
#' counts equally). This gives one correlation per repetition and
#' `group_by` combination. With the default `group_by = NULL`, each
#' combination of model and varied settings is its own group, so nothing
#' is averaged; with `group_by = "model"` and four levels of a factor, it
#' is the average of the model's four correlations. These values
#' are then summarized over the repetitions:
#' * `correlation` is their mean.
#' * `boot_ci_lower` and `boot_ci_upper` are their middle `ci_level` share
#'   (e.g. their 2.5th and 97.5th percentile for `ci_level = 0.95`): a
#'   percentile bootstrap interval. It shows how much the value in
#'   `correlation` could vary from one study with `n_iter` iterations per
#'   item to the next. When `group_by` pools several conditions, that value
#'   is an average over conditions: the interval then refers to a study
#'   that covers all these conditions with `n_iter` iterations each and
#'   reports the average of their correlations. Such an average varies
#'   less than the correlation of a single condition, so the interval is
#'   narrower than for each condition alone; with the default
#'   `group_by = NULL`, you get the interval per condition. Only the
#'   model's answers are resampled; the
#'   items stay the same, so the interval reflects the randomness of the
#'   answers, not the choice of items. It does not get narrower with more
#'   `repetitions`.
#' * `se`, `ci_lower` and `ci_upper` describe how precisely the bootstrap
#'   has determined `correlation`: `se` is the standard deviation of the
#'   per-repetition values divided by the square root of `repetitions`, and
#'   `ci_lower`/`ci_upper` are `correlation` plus or minus a t quantile
#'   (`repetitions` minus one degrees of freedom) times `se`, kept between
#'   `-1` and `1`. They get smaller with more
#'   `repetitions` and are not the uncertainty of a study; use them only to
#'   check that `repetitions` is large enough for a smooth curve.
#'
#' **Compared with [evaluate_correlations()].** The column names are the
#' same, but `se` and `ci_lower`/`ci_upper` mean something different: there
#' they come from the variation between the iterations of the simulation,
#' i.e. the uncertainty of the mean correlation of single iterations. Here
#' they come from the variation between bootstrap repetitions. Conditions
#' are also combined differently: when `group_by` pools several
#' conditions, [evaluate_correlations()] pools all single correlations
#' (e.g. 4 conditions x 20 iterations = 80 values), while this function
#' first averages the conditions within each repetition (e.g. 4
#' correlations into 1) and then summarizes the repetitions (e.g. 100
#' values). `correlation` is the same either way when every condition has
#' the same number of iterations; otherwise [evaluate_correlations()] gives
#' a condition with more iterations more weight, while here each condition
#' counts equally.
#'
#' A correlation needs at least `min_n` items (default 3) with both a
#' simulated mean and a criterion value; with fewer, it is `NA` and left
#' out of the averages.
#'
#' **Reusing resampled values.** Resampling can take a while. You can run
#' [boot_means()] once and pass its output as `boot_means_result`. `n_iter` and
#' `repetitions` are then taken from `boot_means_result`; `n_iter`,
#' `repetitions` and `seed` given here are ignored, with a warning, and
#' `llm_col` is not needed. Conditions that are in the result but missing
#' from `boot_means_result`, and conditions of `boot_means_result` without
#' criterion values in the result (e.g. because the result was filtered
#' afterwards), are left out with a warning.
#'
#' **Combined results.** All runs must have used the same items in the
#' same order; see [boot_means()].
#'
#' @inheritParams boot_means
#' @param sim_result A `sim_result` object returned by [join_criterion()],
#'   i.e. a simulation result with criterion columns added.
#' @param llm_col Name of the column that holds the model's ratings, as a
#'   string, e.g. `"rating"`. Needed unless you supply `boot_means_result`.
#' @param criterion_col Name of the criterion column to compare with, as a
#'   string, e.g. `"gold_rating"`.
#' @param group_by Names of the columns to report results for, as a character
#'   vector. You get one curve per combination of their values. Default `NULL`:
#'   `model` plus every setting that was varied, i.e. the factors of your
#'   design and `system_prompt` where they have more than one value in the data
#'   (`temperature` only where it differs, e.g. between the runs of a combined
#'   result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). Give e.g. `"model"` to average the correlations over all other
#'   settings (see Details). `"item"` (the column `item_id`) is accepted but
#'   not useful here, because each correlation is computed across the items.
#' @param n_iter The numbers of iterations to simulate, as a vector of
#'   whole numbers, e.g. `c(1, 5, 10, 25)`. Default `NULL`: the steps 1,
#'   2, 5, 10, 20, 50, 100, ... up to the number of iterations you
#'   collected per item, plus that number itself. Values you set yourself
#'   that are too large are skipped with a warning.
#' @param repetitions How often the random drawing is repeated for each
#'   `n_iter` value, a whole number. Default `NULL`, which means `100`.
#' @param ci_level Confidence level of `ci_lower`/`ci_upper` and share of
#'   the per-repetition correlations covered by `boot_ci_lower` to
#'   `boot_ci_upper`, a number between `0` and `1`. Default `0.95`.
#' @param boot_means_result Optional output of [boot_means()] to reuse instead of
#'   resampling again. Default `NULL` (resample here).
#' @param min_n Smallest number of items needed to compute a correlation,
#'   a whole number of at least 3 (with two items, every correlation is -1
#'   or 1). Repetitions with fewer items (e.g. because of missing
#'   ratings or criterion values) give no correlation and are left out of
#'   the averages. Default `3`.
#'
#' @return A data frame with one row per `group_by` combination and
#'   `n_iter` value, and these columns:
#'   * the `group_by` columns;
#'   * `n_iter`: the number of iterations per item;
#'   * `correlation`: mean correlation with the criterion over the
#'     repetitions;
#'   * `se`: precision of `correlation` from the bootstrap (gets smaller
#'     with more `repetitions`; see Details);
#'   * `ci_lower`, `ci_upper`: `correlation` plus or minus a normal
#'     quantile times `se` (precision of the bootstrap, see Details);
#'   * `boot_ci_lower`, `boot_ci_upper`: percentile bootstrap interval:
#'     how much `correlation` could vary between studies with `n_iter`
#'     iterations per item;
#'   * `n`: number of items used for the correlations.
#'
#'   The names are those of [evaluate_correlations()], but `se` and
#'   `ci_lower`/`ci_upper` mean something different there (see Details).
#'
#' @export
#'
#' @examples
#' joined <- join_criterion(example_sim, example_criterion,
#'                          key_col = "item_text", add_cols = "gold_rating")
#'
#' # Correlation with the criterion when averaging 1, 5 or 20 ratings per item
#' boot_correlations(joined, llm_col = "rating", criterion_col = "gold_rating",
#'                   n_iter = c(1, 5, 20), repetitions = 20)
#'
boot_correlations <- function(sim_result,
                             llm_col = NULL,
                             criterion_col,
                             group_by = NULL,
                             n_iter = NULL,
                             repetitions = NULL,
                             ci_level = 0.95,
                             seed = NULL,
                             boot_means_result = NULL,
                             min_n = 3) {
  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_group_by(group_by, sim_result)
  ._check_ci_level(ci_level)
  checkmate::assertInt(min_n, lower = 3)

  from_table <- !is.null(boot_means_result)
  if (!from_table) {
    if (is.null(llm_col)) {
      stop("Set llm_col, the column with the model's answers (e.g. llm_col = \"rating\"), ",
           "or pass boot_means_result.", call. = FALSE)
    }
    if (is.null(repetitions)) {
      repetitions <- 100
    }
    checkmate::assertIntegerish(n_iter, min.len = 1, lower = 1, null.ok = TRUE)
    checkmate::assertIntegerish(repetitions, len = 1, lower = 1)

    ._validate_comparison_inputs(sim_result, llm_col, criterion_col, group_by)
    # n_iter = NULL lets boot_means() choose sizes that fit the data
    boot_means_result <- boot_means(sim_result = sim_result, llm_col = llm_col,
                          group_by = group_by, n_iter = n_iter,
                          repetitions = repetitions, seed = seed)
  } else {
    ._check_boot_means_table(
      sim_result, llm_col, criterion_col, group_by, boot_means_result,
      given = c(n_iter = !missing(n_iter), repetitions = !missing(repetitions),
                seed = !missing(seed))
    )
  }

  data <- sim_result[["data"]]
  data <- data[!is.na(data[[criterion_col]]), , drop = FALSE]

  # Correlations are computed per condition (as in boot_means()) and then
  # averaged over the conditions that are not part of group_by.
  cond_cols <- intersect(unique(c(group_by, ._condition_cols(sim_result))),
                         names(boot_means_result))

  # Criterion mean per item and condition, added to the resampled means
  crit <- ._criterion_by_condition(data, criterion_col, cond_cols)
  boot_means_result$key <- ._group_keys(boot_means_result, cond_cols)
  boot_means_result$criterion <- crit$criterion[match(paste(boot_means_result$key, boot_means_result$item_id),
                                            paste(crit$key, crit$item_id))]
  if (from_table) {
    missing_groups <- setdiff(unique(crit$key), unique(boot_means_result$key))
    if (length(missing_groups) > 0) {
      warning("boot_means_result lacks ", length(missing_groups),
              " condition(s) present in the result; they are left out.", call. = FALSE)
    }
    # Conditions of the table without criterion values in the result (e.g.
    # the result was filtered after boot_means()) cannot be correlated
    unmatched <- setdiff(unique(boot_means_result$key), unique(crit$key))
    if (length(unmatched) > 0) {
      warning("boot_means_result has ", length(unmatched), " condition(s) without ",
              "criterion values in the result (e.g. because the result was filtered ",
              "after boot_means()); they are left out.", call. = FALSE)
    }
  }

  # One correlation per condition, n_iter and repetition (across items),
  # then averaged over the conditions and the repetitions
  per_rep <- ._correlations_per_repetition(boot_means_result, cond_cols, min_n)
  as.data.frame(._summarize_repetitions(per_rep, group_by, ci_level))
}

#' Check a precomputed boot_means_result
#'
#' The checks a table passed as `boot_means_result` must pass: the
#' criterion and group columns, the resampling settings that cannot be
#' used any more, one mean per item, condition, `n_iter` and repetition.
#'
#' @param sim_result The result whose criterion values are correlated.
#' @param llm_col Model-answer column, or `NULL`; not needed for the
#'   table, but a given one must exist.
#' @param criterion_col Criterion column name.
#' @param group_by The resolved `group_by` columns.
#' @param boot_means_result The table passed to [boot_correlations()].
#' @param given Named logical vector: which of `n_iter`, `repetitions`
#'   and `seed` were supplied to [boot_correlations()].
#'
#' @return `NULL`, invisibly; an error or warning if a check fails.
#'
#' @noRd
._check_boot_means_table <- function(sim_result, llm_col, criterion_col, group_by,
                                     boot_means_result, given) {
  # The settings of the resampling belong to the boot_means() call that
  # made the table; given here, they change nothing.
  if (any(given)) {
    warning("With boot_means_result, nothing is resampled, so these arguments are ",
            "ignored: ", paste(names(given)[given], collapse = ", "),
            ". The values are taken from the table; to change them, set them in ",
            "the boot_means() call that made it.", call. = FALSE)
  }
  ._check_criterion_columns(sim_result, criterion_col, group_by)

  # item_id is only meaningful within each run's own items vector: refuse
  # to pool rows of runs that used different item sets. (The
  # boot_means_result = NULL path is covered by the check inside boot_means().)
  ._assert_identical_item_sets(sim_result, "boot_correlations()")

  # llm_col is not needed here, but a given one must exist
  ._check_columns(llm_col, sim_result[["data"]], "llm_col")

  required_boot <- c("n_iter", "repetition", "item_id", "boot_mean", group_by)
  missing_boot <- setdiff(required_boot, names(boot_means_result))
  if (length(missing_boot) > 0) {
    stop("boot_means_result missing required columns: ", paste(missing_boot, collapse = ", "))
  }

  cond_cols <- intersect(unique(c(group_by, ._condition_cols(sim_result))),
                         names(boot_means_result))
  # A table split by a further column (e.g. one added by the user and
  # passed to boot_means() as group_by) has several means per item here;
  # correlating them together would treat them as separate items.
  if (anyDuplicated(boot_means_result[, c(cond_cols, "n_iter", "repetition", "item_id"),
                                      drop = FALSE])) {
    extra <- setdiff(names(boot_means_result),
                     c(cond_cols, "n_iter", "repetition", "item_id", "boot_mean"))
    stop("boot_means_result has several means per item, condition, n_iter and repetition",
         if (length(extra) > 0) paste0(": it is split by ", paste(extra, collapse = ", "),
                                       ", which is not in group_by"),
         ". Use the group_by of the boot_means() call that made it",
         if (length(extra) > 0) paste0(", e.g. group_by = c(\"",
                                       paste(unique(c(group_by, extra)), collapse = "\", \""),
                                       "\")"),
         ".", call. = FALSE)
  }
}

#' Criterion mean per item and condition
#'
#' @param data Result data, with the rows without criterion value already
#'   removed.
#' @param criterion_col Criterion column name.
#' @param cond_cols Columns that define a condition.
#'
#' @return Data frame with `key` (the condition key of `._group_keys()`),
#'   `item_id` and the mean `criterion` of the item within the condition.
#'
#' @noRd
._criterion_by_condition <- function(data, criterion_col, cond_cols) {
  crit <- stats::aggregate(
    data[[criterion_col]],
    by = list(key = ._group_keys(data, cond_cols), item_id = data$item_id),
    FUN = mean
  )
  names(crit)[3] <- "criterion"
  crit
}

#' One correlation per condition, n_iter and repetition
#'
#' Correlates the resampled item means with the criterion values across
#' the items of one condition.
#'
#' @param boot_means_result The resampled means, with the `key` and
#'   `criterion` columns added.
#' @param cond_cols Columns that define a condition.
#' @param min_n Smallest number of items a correlation needs.
#'
#' @return Data frame (tibble) with one row per condition, `n_iter` and
#'   `repetition`, with columns `cor` and `n_items`.
#'
#' @noRd
._correlations_per_repetition <- function(boot_means_result, cond_cols, min_n) {
  dplyr::summarize(
    dplyr::group_by(boot_means_result, dplyr::across(dplyr::all_of(c(cond_cols, "n_iter", "repetition")))),
    cor = {
      ok <- stats::complete.cases(boot_mean, criterion)
      if (sum(ok) < min_n) NA_real_ else
        suppressWarnings(stats::cor(boot_mean[ok], criterion[ok]))
    },
    n_items = sum(stats::complete.cases(boot_mean, criterion)),
    .groups = "drop"
  )
}

#' Summary columns of the aggregation-to-stability curve
#'
#' Averages the correlations of `._correlations_per_repetition()` over
#' the conditions that are not part of `group_by` (per repetition), then
#' over the repetitions, and adds the interval columns.
#'
#' @param per_rep Correlations from `._correlations_per_repetition()`.
#' @param group_by Columns to keep separate.
#' @param ci_level Level of the normal-approximation interval.
#'
#' @return A tibble with one row per combination of `group_by` and
#'   `n_iter`, with `correlation`, `se`, `ci_lower`, `ci_upper`,
#'   `boot_ci_lower`, `boot_ci_upper` and `n`.
#'
#' @noRd
._summarize_repetitions <- function(per_rep, group_by, ci_level) {
  # Average over conditions outside group_by, per repetition
  per_group <- dplyr::summarize(
    dplyr::group_by(per_rep, dplyr::across(dplyr::all_of(c(group_by, "n_iter", "repetition")))),
    cor = if (all(is.na(cor))) NA_real_ else mean(cor, na.rm = TRUE),
    n_items = max(n_items),
    .groups = "drop"
  )

  alpha <- (1 - ci_level) / 2
  dplyr::summarize(
    dplyr::group_by(per_group, dplyr::across(dplyr::all_of(c(group_by, "n_iter")))),
    correlation = if (all(is.na(cor))) NA_real_ else mean(cor, na.rm = TRUE),
    se = if (sum(!is.na(cor)) < 2) NA_real_ else ._se(cor),
    ci_lower = if (sum(!is.na(cor)) < 2) NA_real_ else
      unname(._clip_ci(cor, p = ci_level, which = "lower")),
    ci_upper = if (sum(!is.na(cor)) < 2) NA_real_ else
      unname(._clip_ci(cor, p = ci_level, which = "upper")),
    boot_ci_lower = if (all(is.na(cor))) NA_real_ else
      unname(stats::quantile(cor, alpha, na.rm = TRUE)),
    boot_ci_upper = if (all(is.na(cor))) NA_real_ else
      unname(stats::quantile(cor, 1 - alpha, na.rm = TRUE)),
    n = max(n_items),
    .groups = "drop"
  )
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
#'   character vector, e.g. `c("model", "system_prompt")`. Default `NULL`:
#'   `model` plus every setting that was varied, i.e. the factors of your
#'   design and `system_prompt` where they have more than one value in the data
#'   (`temperature` only where it differs, e.g. between the runs of a combined
#'   result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). `"item"` stands for the column `item_id`.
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
#' # Missing answers per model and level of `example`
#' missingness_report(example_sim)
#'
#' # Per model only, flagging models with more than 1% missing answers
#' missingness_report(example_sim, group_by = "model", threshold = 0.01)
#'
missingness_report <- function(sim_result,
                               group_by = NULL,
                               threshold = 0.1) {

  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_group_by(group_by, sim_result)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE, any.missing = FALSE)
  checkmate::assertNumeric(threshold, lower = 0, upper = 1, len = 1)

  data <- sim_result[["data"]]

  # Identify the design's factor columns to separate them from the
  # schema-derived content columns. NA rates are computed over content columns
  # only, and the default grouping is "model" + the factor columns.
  # Criterion columns (from join_criterion()) are not model output.
  content_cols <- ._model_output_cols(data, sim_result[["metadata"]])
  if (length(content_cols) == 0) {
    stop("No schema-derived columns found in the result data.")
  }

  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE)
  ._check_columns(group_by, data, "group_by")

  # Per-row NA count across all schema-derived columns
  na_count <- rowSums(is.na(data[, content_cols, drop = FALSE]))
  # Calls with an answer rejected by a value_range (recognized through the
  # package's own failure_reason wording; counted separately from n_na)
  out_of_range <- ._out_of_range_rows(data)

  data |>
    dplyr::mutate(na_count = na_count, out_of_range = out_of_range) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::summarize(
      n = dplyr::n(),
      n_na = sum(na_count > 0),
      n_out_of_range = sum(out_of_range),
      na_rate = n_na / n,
      .groups = "drop"
    ) |>
    dplyr::mutate(flagged = na_rate > threshold) |>
    dplyr::arrange(dplyr::desc(na_rate)) |>
    as.data.frame()
}

#' Report items without a match in join_criterion()
#'
#' Items of the result without a criterion row give a warning, criterion
#' rows without an item of the result a message. Each names up to five
#' entries. Pairs that differ only in case or surrounding spaces are named
#' in the warning, as a likely cause.
#'
#' @param result_keys Item text or item number of every row of the result.
#' @param criterion_keys The `key_col` values of the criterion data.
#' @param key_col Name of the key column, for the messages.
#' @param drop_unmatched The `drop_unmatched` argument of [join_criterion()].
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._report_unmatched_items <- function(result_keys, criterion_keys, key_col,
                                     drop_unmatched) {
  result_keys <- unique(as.character(result_keys))
  criterion_keys <- unique(as.character(criterion_keys))
  no_criterion <- setdiff(result_keys, criterion_keys)
  no_item <- setdiff(criterion_keys, result_keys)

  first_five <- function(x) {
    paste0(paste0("\"", utils::head(x, 5), "\"", collapse = ", "),
           if (length(x) > 5) paste0(" and ", length(x) - 5, " more"))
  }

  if (length(no_criterion) > 0) {
    # Unmatched entries that would match after ignoring case and spaces
    simplify <- function(x) tolower(trimws(x))
    near <- no_criterion[simplify(no_criterion) %in% simplify(no_item)]
    warning(length(no_criterion), " of ", length(result_keys), " items of the result ",
            "have no row in the criterion data (", key_col, "): ",
            first_five(no_criterion), ". Their calls are ",
            if (drop_unmatched) "removed" else "kept with NA criterion values",
            " (drop_unmatched = ", drop_unmatched, ").",
            if (length(near) > 0) paste0(" These differ from a criterion entry only in ",
                                         "upper/lower case or spaces: ", first_five(near), "."),
            call. = FALSE)
  }
  if (length(no_item) > 0) {
    message(length(no_item), " of ", length(criterion_keys), " rows of the criterion ",
            "data match no item of the result and are not used: ", first_five(no_item), ".")
  }
  invisible(NULL)
}

#' Can the runs of a combined result be pooled for resampling?
#'
#' Runs are one pool when they differ only in their iterations: same
#' prompt, items, response schema, provider, server address, model
#' settings and further chat options. Models, system prompts, temperature
#' and factor levels may differ, since they are columns that keep the
#' conditions apart anyway. A single run counts as poolable.
#'
#' @param sim_result A result.
#'
#' @return `TRUE` or `FALSE`.
#'
#' @noRd
._runs_can_be_pooled <- function(sim_result) {
  runs <- ._call_args_by_run(sim_result[["metadata"]][["call_args"]])
  if (length(runs) < 2) return(TRUE)
  setup_of <- function(run) {
    list(prompt = run$prompt, items = run$items,
         response_schema = ._describe_response_schema(run$response_schema),
         provider = run$provider, host_url = run$host_url,
         ellmer_params = run$ellmer_params, chat_args = run$chat_args)
  }
  first <- setup_of(runs[[1]])
  all(vapply(runs[-1], function(run) identical(setup_of(run), first), logical(1)))
}

#' Resolve per-run items vectors in a combined sim_result
#'
#' A combined `sim_result` (from [combine_simulations()] or
#' [extend_simulation()]) stores one argument list per run in
#' `metadata$call_args` and the `simulation_id` of each run, in the same
#' order, in `metadata$simulation_ids`. This helper maps each
#' `simulation_id` in the data to the `items` vector of its own run, by
#' these IDs, so reordering or filtering the rows does not change the
#' mapping. Results without stored IDs are mapped by the names of
#' `call_args`, or else by the order in which the IDs first appear in the
#' data.
#'
#' @param sim_result A `sim_result` object whose data contains a
#'   `simulation_id` column (combined result).
#'
#' @return A named list mapping each `simulation_id` value to the character
#'   vector of items used by that run.
#'
#' @noRd
._resolve_items_by_sim_id <- function(sim_result) {
  data      <- sim_result$data
  call_args <- sim_result[["metadata"]][["call_args"]]
  run_ids   <- unlist(sim_result[["metadata"]][["simulation_ids"]])
  sim_ids   <- unique(as.character(data$simulation_id))
  cannot <- "Cannot match the runs of this combined result to their item lists: "

  if (is.null(call_args) || !is.list(call_args) || length(call_args) == 0) {
    stop(cannot, "the result does not store the arguments of its runs.", call. = FALSE)
  }

  # One run's argument list rather than a list of them: only resolvable
  # when there is exactly one simulation ID in the data. A list whose
  # entries are not all argument lists is treated the same way, so that it
  # gets the error below.
  if (._is_run_call_args(call_args) || !all(vapply(call_args, is.list, logical(1)))) {
    if (is.null(call_args$items)) {
      stop(cannot, "the stored arguments do not look like one list per run.",
           call. = FALSE)
    }
    if (length(sim_ids) != 1L) {
      stop(cannot, "the data contains ", length(sim_ids), " simulation_id values ",
           "but the metadata stores the arguments of a single run.", call. = FALSE)
    }
    return(stats::setNames(list(call_args$items), sim_ids))
  }

  # Entries whose items vector is NULL (stripped via strip_items /
  # remove_items) are returned as NULL rather than erroring; callers that
  # need the actual text (join_criterion by = "item_text") check for NULL
  # themselves.
  items_of_runs <- lapply(call_args, `[[`, "items")

  # combine_simulations() stores the simulation_id of each run in the order
  # of call_args: map by these IDs, so the order and the subset of rows in
  # the data do not matter
  if (length(run_ids) == length(call_args)) {
    unknown <- setdiff(sim_ids, run_ids)
    if (length(unknown) > 0) {
      stop(cannot, "the data contains simulation_id value(s) ",
           paste(unknown, collapse = ", "), " that the metadata does not list.",
           call. = FALSE)
    }
    return(stats::setNames(items_of_runs, run_ids)[sim_ids])
  }

  # Without stored IDs: by name, or by the order of first appearance in the
  # data (the order in which combine_simulations() bound the runs)
  if (!is.null(names(call_args)) && all(sim_ids %in% names(call_args))) {
    return(stats::setNames(items_of_runs, names(call_args))[sim_ids])
  }
  if (length(sim_ids) != length(call_args)) {
    stop(cannot, "the data has ", length(sim_ids), " simulation_id values but ",
         length(call_args), " runs are stored.", call. = FALSE)
  }
  stats::setNames(items_of_runs, sim_ids)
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
#' @noRd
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
#' This is the first step of every comparison. [evaluate_correlations()],
#' [evaluate_errors()], [boot_correlations()] and the plotting functions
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
#' own run, so with `by = "item_text"` the runs may use different items.
#' With `by = "item_id"`, item numbers are only comparable when all runs
#' used the same items in the same order; otherwise the function stops.
#'
#' **Several criteria.** `join_criterion()` can be called again to add
#' further criterion columns; the columns of earlier calls stay criterion
#' columns.
#'
#' **Items without a match.** Items of the result that have no row in
#' `criterion` give a warning naming them; their calls are removed or kept
#' with `NA` criterion values, as set by `drop_unmatched`. Rows of
#' `criterion` without an item in the result only give a message, since a
#' criterion table often covers more items than a study uses. Entries that
#' differ only in upper/lower case or in leading or trailing spaces are
#' pointed out, as they are a common reason for missing matches.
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
#' # The criterion has one row per item, identified by its text
#' head(example_criterion)
#' joined <- join_criterion(example_sim, example_criterion, key_col = "item_text")
#' head(joined$data[, c("item_id", "model", "rating", "gold_rating")])
#'
#' # Join on the integer item_id index instead of the item text. This works
#' # even when the result's items have been removed (strip_items / remove_items).
#' crit_id <- data.frame(item_id = 1:20,
#'                       gold_rating = example_criterion$gold_rating)
#' joined_id <- join_criterion(remove_items(example_sim), crit_id,
#'                             key_col = "item_id", by = "item_id")
#'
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
  ._check_columns(key_col, criterion, "key_col", where = "the criterion data")
  add_cols <- ._criterion_add_cols(criterion, key_col, add_cols)
  crit <- criterion[, c(key_col, add_cols), drop = FALSE]
  ._check_unique_keys(criterion[[key_col]], key_col)

  # Each row of the result gets the key it is matched on: its item number,
  # or its item text in a temporary column
  data <- sim_result$data
  if (by == "item_id") {
    ._check_item_id_keys(data, criterion[[key_col]], key_col)
    # Item numbers only mean the same item in every run if all runs used
    # the same items in the same order
    ._assert_identical_item_sets(sim_result, "join_criterion(by = \"item_id\")")
    with_key <- data
    join_on <- "item_id"
  } else {
    with_key <- ._add_item_text(sim_result, items)
    join_on <- "item_text"
  }

  renamed <- ._rename_clashing_columns(crit, key_col, c(names(data), join_on))
  crit <- renamed$crit
  ._report_unmatched_items(with_key[[join_on]], crit[[key_col]], key_col, drop_unmatched)
  join_by <- stats::setNames(key_col, join_on)
  joined <- if (drop_unmatched) {
    dplyr::inner_join(with_key, crit, by = join_by)
  } else {
    dplyr::left_join(with_key, crit, by = join_by)
  }
  # The temporary item text is not part of the result
  if (join_on == "item_text") joined$item_text <- NULL

  sim_result$data                           <- joined
  # Columns of an earlier join_criterion() call stay criterion columns
  meta <- sim_result$metadata
  meta$criterion_cols <- union(meta$criterion_cols, setdiff(names(crit), key_col))
  meta$criterion_col_renames <- rbind(meta$criterion_col_renames, renamed$renames)
  sim_result$metadata <- meta
  sim_result
}

#' Criterion columns to add in join_criterion()
#'
#' @param criterion The criterion data.
#' @param key_col The key column.
#' @param add_cols The `add_cols` argument: `NULL` for all columns except
#'   the key, or column names (the key is left out with a warning).
#'
#' @return Character vector of column names.
#'
#' @noRd
._criterion_add_cols <- function(criterion, key_col, add_cols) {
  if (is.null(add_cols)) return(setdiff(names(criterion), key_col))
  checkmate::assertCharacter(add_cols, min.len = 1, any.missing = FALSE)
  ._check_columns(add_cols, criterion, "add_cols", where = "the criterion data")
  if (key_col %in% add_cols) {
    warning("key_col '", key_col, "' found in add_cols and will be ignored.")
    add_cols <- setdiff(add_cols, key_col)
  }
  add_cols
}

#' Stop if an item has more than one criterion row
#'
#' Duplicates would copy rows of the result and fake extra observations.
#'
#' @param keys The key column of the criterion data.
#' @param key_col Its name, for the message.
#'
#' @return `invisible(NULL)`; an error naming up to five duplicated keys.
#'
#' @noRd
._check_unique_keys <- function(keys, key_col) {
  dup_keys <- unique(keys[duplicated(keys)])
  if (length(dup_keys) > 0) {
    stop("key_col '", key_col, "' has duplicated values in the criterion data: ",
         paste(utils::head(dup_keys, 5), collapse = ", "),
         if (length(dup_keys) > 5) ", ..." else "",
         ". Keep one row per item (e.g. aggregate the criterion first).",
         call. = FALSE)
  }
  invisible(NULL)
}

#' Check the keys for joining by item number
#'
#' @param data Result data.
#' @param keys The key column of the criterion data.
#' @param key_col Its name, for the messages.
#'
#' @return `invisible(NULL)`; an error for missing values or keys that are
#'   not whole, positive numbers.
#'
#' @noRd
._check_item_id_keys <- function(data, keys, key_col) {
  if (anyNA(data$item_id)) {
    stop("item_id contains NA values.", call. = FALSE)
  }
  if (anyNA(keys)) {
    stop("key_col '", key_col, "' contains NA values; cannot join on item_id.",
         call. = FALSE)
  }
  if (!is.numeric(keys) || any(keys %% 1 != 0) || any(keys < 1)) {
    stop("key_col '", key_col, "' must contain whole, positive item_id values ",
         "when by = 'item_id'.", call. = FALSE)
  }
  invisible(NULL)
}

#' Result data with the item text of each row
#'
#' The text is looked up from each row's `item_id` in the items of its run
#' (in a combined result, each run has its own items). `items`, if given,
#' replaces the stored items of every run, e.g. after they were removed.
#'
#' @param sim_result The result.
#' @param items The `items` argument of [join_criterion()].
#'
#' @return The result data with a column `item_text`; errors when item
#'   texts are missing or an `item_id` does not fit its items.
#'
#' @noRd
._add_item_text <- function(sim_result, items) {
  data <- sim_result$data
  if (!"simulation_id" %in% names(data)) {
    items_vec <- if (is.null(items)) sim_result[["metadata"]][["call_args"]][["items"]] else items
    if (is.null(items_vec)) {
      stop("join_criterion(by = 'item_text') needs the item text, but the ",
           "stored items vector is NULL (stripped). Supply the items via the ",
           "'items' argument, or use by = 'item_id'.", call. = FALSE)
    }
    if (anyNA(data$item_id)) {
      stop("item_id contains NA values.")
    }
    if (any(data$item_id < 1 | data$item_id > length(items_vec))) {
      stop("item_id values in simulation data are out of range for the items vector.")
    }
    if (anyDuplicated(items_vec)) {
      warning("Duplicate values in the items vector; the join may produce duplicate rows.")
    }
    lookup <- data.frame(item_id = seq_along(items_vec), item_text = items_vec,
                         stringsAsFactors = FALSE)
    return(dplyr::left_join(data, lookup, by = "item_id"))
  }

  # Combined result: the items of each run
  run_ids <- unique(data$simulation_id)
  items_by_id <- if (is.null(items)) {
    ._resolve_items_by_sim_id(sim_result)
  } else {
    stats::setNames(rep(list(items), length(run_ids)), run_ids)
  }
  stripped <- names(items_by_id)[vapply(items_by_id, is.null, logical(1))]
  if (length(stripped) > 0) {
    stop("join_criterion(by = 'item_text') needs the item text, but the ",
         "stored items are NULL (stripped) for run(s): ",
         paste(stripped, collapse = ", "), ". Supply the items via the ",
         "'items' argument, or use by = 'item_id'.", call. = FALSE)
  }
  for (id in names(items_by_id)) {
    ._check_run_item_ids(data$item_id[data$simulation_id == id], items_by_id[[id]], id)
  }

  # Text per row, in the original row order
  item_text <- character(nrow(data))
  for (id in names(items_by_id)) {
    rows <- which(data$simulation_id == id)
    item_text[rows] <- items_by_id[[id]][data$item_id[rows]]
  }
  data$item_text <- item_text
  data
}

#' Check the item numbers of one run against its items
#'
#' @param item_ids The `item_id` values of the run's rows.
#' @param items The run's items.
#' @param id The run's `simulation_id`, for the messages.
#'
#' @return `invisible(NULL)`; an error for missing, fractional or
#'   out-of-range numbers, a warning for duplicated items.
#'
#' @noRd
._check_run_item_ids <- function(item_ids, items, id) {
  if (anyNA(item_ids)) {
    stop("item_id contains NA values in simulation '", id, "'.")
  }
  if (any(item_ids %% 1 != 0)) {
    stop("item_id values must be whole numbers in simulation '", id, "'.")
  }
  if (any(item_ids < 1 | item_ids > length(items))) {
    stop("item_id values in simulation '", id, "' are out of range for ",
         "its items vector (", length(items), " item(s)).")
  }
  if (anyDuplicated(items)) {
    warning("Duplicate values in the items vector of simulation '", id,
            "'; the join may produce duplicate rows.")
  }
  invisible(NULL)
}

#' Rename criterion columns whose names exist in the result
#'
#' Such a column gets the suffix `".criterion"`, e.g. `model` becomes
#' `model.criterion`. The key column is not renamed: it is used for the
#' join and does not appear in the result.
#'
#' @param crit Criterion data (key and columns to add).
#' @param key_col The key column.
#' @param taken Column names of the result, including the temporary join
#'   column.
#'
#' @return A list with `crit` (renamed) and `renames` (a data frame with
#'   `original` and `renamed`, or `NULL` if nothing was renamed).
#'
#' @noRd
._rename_clashing_columns <- function(crit, key_col, taken) {
  clashing <- intersect(setdiff(names(crit), key_col), taken)
  if (length(clashing) == 0) return(list(crit = crit, renames = NULL))
  new_names <- paste0(clashing, ".criterion")
  names(crit)[match(clashing, names(crit))] <- new_names
  list(crit = crit,
       renames = data.frame(original = clashing, renamed = new_names,
                            stringsAsFactors = FALSE))
}
