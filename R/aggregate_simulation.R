#' Summarize ratings per item, model or condition
#'
#' @description
#' This function answers what the average rating of each item is and how
#' certain that average is. It groups the model calls, e.g. by item or by
#' model, and summarizes each answer column per group. By default it
#' reports the mean with its standard error and confidence interval.
#'
#' Use it to get one value per item (for example to compare with criterion
#' values yourself), to compare models or prompt variants, or to apply your
#' own summary such as the median.
#'
#' @details
#' **Grouping.** All calls with the same values in the `group_by` columns
#' form one group, and each group becomes one row. Everything not named in
#' `group_by` is pooled. With the default `group_by = NULL`, each item gets
#' one row per combination of model and varied settings, so only its
#' iterations are pooled. With `group_by = "item"`, the ratings of all
#' models, system prompts, factor levels and iterations are
#' pooled per item; with `group_by = c("model", "item")`, those of all
#' settings except the model.
#'
#' **Standard error and confidence interval.** The standard error (SE)
#' describes how precisely the group mean is estimated from the calls you
#' made; it gets smaller with more calls. The confidence interval is a
#' range around the mean built so that, over many repeated studies, it
#' contains the true mean in a share of `ci_level` (e.g. 95 percent) of
#' them. By default both come from the formula for the mean. With `x` the
#' non-missing values of a column in a group and `n` their number:
#' - SE = `sd(x) / sqrt(n)`, the standard error of the mean of `x`;
#' - interval = `fun(x)` plus or minus `qt((1 + ci_level) / 2, n - 1)`
#'   times SE, i.e. the t interval of a mean, centered on the result of
#'   `fun`.
#'
#' Both always describe the variability of the mean, whatever `fun` is. For
#' `fun = mean` they are the usual standard error and t interval. For any
#' other `fun` (median, a share such as `~ mean(x > 5)`, a standard
#' deviation, quantiles, ...) the precision of that statistic differs from
#' that of the mean (for a share of yes/no answers, for example, the
#' correct SE is `sqrt(p * (1 - p) / n)`, not the SE of the ratings), so the
#' formula values are not its SE and interval, and a warning says so. Use
#' `boot = TRUE` to get an SE and interval of the statistic itself.
#'
#' **Bootstrap.** With `boot = TRUE`, the values of a group are resampled
#' with replacement `repetitions` times and `fun` is applied to each resample.
#' SE is the standard deviation of these results, and the interval runs
#' from their lower to their upper percentile (e.g. 2.5th and 97.5th for
#' `ci_level = 0.95`). With `na_rm = TRUE`, missing values (failed calls) are left out before
#' resampling, so every resample has as many values as the group has valid
#' ones. Use `seed` to get the same interval each time.
#'
#' **Groups with fewer than two values** get `NA` for SE and interval.
#'
#' **Summaries that return several values.** If `fun` returns more than
#' one value per group, e.g. `~ quantile(x, c(0.25, 0.75))`, each value
#' gets its own set of columns (see Value).
#'
#' **Combined results.** When grouping by item in a result from
#' [combine_simulations()] or [extend_simulation()], all runs must have
#' used the same items in the same order, because `item_id` (the position
#' of an item in the item list) is treated as the same item in every run.
#' Otherwise the function stops with an error.
#'
#' @param sim_result A `sim_result` object returned by [llm_simulation()].
#' @param group_by Names of the columns that define the groups, as a character
#'   vector. Default `NULL`: one group per item and combination of `model` and
#'   every setting that was varied, i.e. the factors of your design and
#'   `system_prompt` where they have more than one value in the data
#'   (`temperature` only where it differs, e.g. between the runs of a combined
#'   result; `simulation_id` where the runs
#'   differ in other settings, such as the prompt). `"item"` stands for the column `item_id`, the position of an item
#'   in the `items` of the design (the item texts are in
#'   `result$metadata$call_args$items`). Examples: `"model"`, `c("model",
#'   "item")`, `c("model", "style", "item")`. `""` returns the data unchanged,
#'   one row per call.
#' @param cols Names of the columns to summarize, as a character vector,
#'   e.g. `"rating"`. Default `NULL` uses all numeric and yes/no (logical)
#'   fields of your `response_schema` (columns added by the package, factor
#'   columns and criterion columns from [join_criterion()] are skipped); for
#'   a yes/no field, the mean is the share of `TRUE`. Other columns are
#'   dropped with a warning.
#' @param fun The summary to compute per group. Default `mean`. Give a
#'   function that takes the group's values, e.g. `median`, `sd` or
#'   `function(x) mean(x > 3)`. A formula using `x` for the values works as
#'   well, e.g. `~ median(x)` or `~ quantile(x, c(0.25, 0.5, 0.75))`.
#'   Missing values are removed before `fun` is called (see `na_rm`), so
#'   `fun` does not need `na.rm = TRUE`. A formula can use the objects
#'   that exist where the formula was written.
#' @param na_rm Whether missing values (`NA`, e.g. from failed calls) are
#'   removed before `fun` is called, `TRUE` or `FALSE`. Default `TRUE`.
#'   With `FALSE`, `fun` gets the values with `NA`s and must handle them
#'   itself, e.g. `fun = function(x) sum(is.na(x))` to count them.
#' @param ci_level Confidence level of the interval, a number between `0`
#'   and `1` (exclusive). Default `0.95`. `NULL` skips SE and interval.
#' @param ci_lower_bound,ci_upper_bound Lowest and highest value the
#'   interval may reach. Three options:
#'   * `"value_range"` (default): the limits of the `value_range` of the
#'     run (see [llm_simulation()] and [apply_value_range()]), for each
#'     column separately, with a message saying which limits are used. A
#'     mean or median of values between 1 and 9 lies between 1 and 9 as
#'     well, so the interval is kept within the scale too. These limits are
#'     only used with `fun = mean` and `fun = median`; other summaries (e.g.
#'     a standard deviation or a share) can lie outside the value range, so
#'     their interval gets no limit. A column without a recorded range gets
#'     no limit either.
#'   * a number, e.g. `ci_lower_bound = 1` and `ci_upper_bound = 5` for a
#'     1-5 scale: the same limit for all columns.
#'   * `NULL`: no limit.
#' @param boot Whether SE and interval come from the bootstrap (`TRUE`) or
#'   the usual formula (`FALSE`, default). See Details.
#' @param repetitions Number of bootstrap resamples, a whole number of at least
#'   `2`. Only used with `boot = TRUE`. Default `1000`.
#' @param seed A whole number that fixes the bootstrap draws, so the same
#'   call gives the same interval again. The random
#'   number state of your R session is left unchanged. Only used with
#'   `boot = TRUE`. Default `NULL` (different draws each time).
#'
#' @return With `group_by = ""`: the result data, one row per call.
#'   Otherwise a data frame with one row per group: the `group_by`
#'   columns plus, for each summarized column `col` (e.g. `rating`):
#'   * `col_agg`: the result of `fun`, e.g. the mean rating;
#'   * `col_se`: its standard error (by the formula for the mean unless
#'     `boot = TRUE`; see Details);
#'   * `col_ci_lower`, `col_ci_upper`: the confidence interval;
#'   * `col_n`: the number of non-missing values in the group.
#'
#'   If `fun` returns several values, the columns get a suffix per value:
#'   its name (e.g. `rating_agg.25` for the 25 percent quantile; characters
#'   other than letters, digits, `.`, `_` and `-` are removed) or its
#'   position (`.1`, `.2`, ...). `col_n` appears once. The attribute
#'   `aggregate_metadata` records the settings used (grouping columns,
#'   summarized columns, `fun`, `ci_level`, bootstrap settings).
#'
#' @seealso [summary.sim_result()] for a quick printed overview of a run
#'   (failures, statistics per model and factor); `aggregate_simulation()`
#'   returns a table of values per group for further analysis.
#' @export
#'
#' @examples
#' # Mean rating per model, level of `example` and item
#' head(aggregate_simulation(example_sim))
#'
#' # Mean rating per item, pooled over models and levels of `example`
#' head(aggregate_simulation(example_sim, group_by = "item"))
#'
#' # Mean rating per model; the CI stays within the value range of the
#' # run (1 to 9). NULL removes the limits.
#' aggregate_simulation(example_sim, group_by = "model")
#' aggregate_simulation(example_sim, group_by = "model",
#'                      ci_lower_bound = NULL, ci_upper_bound = NULL)
#'
#' # Share of ratings above 5, as a one-sided formula (data is x; NAs are
#' # removed before the call), with SE and CI from the bootstrap
#' aggregate_simulation(example_sim, group_by = "model", fun = ~ mean(x > 5),
#'                      boot = TRUE, repetitions = 200)
#'
aggregate_simulation <- function(sim_result,
                                 group_by = NULL,
                                 cols = NULL,
                                 fun = mean,
                                 na_rm = TRUE,
                                 ci_level = 0.95,
                                 ci_lower_bound = "value_range",
                                 ci_upper_bound = "value_range",
                                 boot = FALSE,
                                 repetitions = 1000,
                                 seed = NULL) {

  checkmate::assertClass(sim_result, "sim_result")
  ._check_aggregate_args(na_rm, boot, repetitions, seed, ci_level,
                         ci_lower_bound, ci_upper_bound)
  # The label of fun as written in the call, e.g. "median"
  fun_label <- deparse1(substitute(fun), width.cutoff = 500L)

  data <- sim_result[["data"]]
  # No grouping: the data as it is
  if (identical(group_by, "")) {
    return(data)
  }
  # Default: one group per item and combination of varied settings
  if (is.null(group_by)) group_by <- c(._varied_setting_cols(sim_result), "item_id")
  group_by <- ._check_aggregate_groups(group_by, sim_result)
  fun <- ._ensure_function(fun)
  ._warn_formula_ci(fun, fun_label, boot, ci_level)
  content_cols <- ._content_columns(data, sim_result[["metadata"]], cols)

  bounds <- ._resolve_ci_bounds(sim_result, content_cols, ci_lower_bound,
                                ci_upper_bound, fun_label, ci_level)
  multi_info <- ._is_multi_value_fun(fun, data, content_cols, na_rm)
  ._warn_untested_multi(data, content_cols, multi_info)

  summarize_group <- function(grp) {
    row <- grp[1, group_by, drop = FALSE]
    for (col in content_cols) {
      cells <- ._summarize_column(grp[[col]], col, fun, na_rm, ci_level, boot,
                                  repetitions, bounds[[col]], multi_info)
      for (name in names(cells)) row[[name]] <- cells[[name]]
    }
    row
  }
  groups <- dplyr::group_split(data, dplyr::across(dplyr::all_of(group_by)), .keep = TRUE)
  # A seed fixes the bootstrap draws without touching the session's
  # random number state
  rows <- if (boot && !is.null(seed)) {
    ._with_local_seed(seed, lapply(groups, summarize_group))
  } else {
    lapply(groups, summarize_group)
  }

  result <- as.data.frame(dplyr::bind_rows(rows))
  attr(result, "aggregate_metadata") <- list(
    group_by       = group_by,
    cols           = content_cols,
    fun_name       = ._fun_clean_name(fun_label),
    fun_expression = fun_label,
    ci_level       = ci_level,
    ci_bounds      = bounds,
    is_multi_value = multi_info$is_multi,
    n_values       = multi_info$n_values,
    value_names    = multi_info$names,
    boot           = boot,
    repetitions    = repetitions,
    seed           = seed
  )
  result
}

#' Check the settings of aggregate_simulation()
#'
#' Checks `na_rm`, `boot`, `repetitions`, `seed`, `ci_level` and the two
#' interval bounds, and warns when `ci_level = NULL` makes `boot = TRUE`
#' pointless.
#'
#' @inheritParams aggregate_simulation
#'
#' @return `invisible(NULL)`; an error for invalid values.
#'
#' @noRd
._check_aggregate_args <- function(na_rm, boot, repetitions, seed, ci_level,
                                   ci_lower_bound, ci_upper_bound) {
  checkmate::assertFlag(na_rm)
  checkmate::assertFlag(boot)
  if (boot) checkmate::assertInt(repetitions, lower = 2)
  checkmate::assertInt(seed, null.ok = TRUE)

  if (!is.null(ci_level)) ._check_ci_level(ci_level)

  ._check_ci_bound(ci_lower_bound, "ci_lower_bound")
  ._check_ci_bound(ci_upper_bound, "ci_upper_bound")
  if (is.numeric(ci_lower_bound) && is.numeric(ci_upper_bound) &&
      ci_lower_bound >= ci_upper_bound) {
    stop("ci_lower_bound must be less than ci_upper_bound when both are specified.", call. = FALSE)
  }

  if (is.null(ci_level) && boot) {
    warning(
      "ci_level = NULL with boot = TRUE: bootstrap will be skipped ",
      "(no CI to compute). Set ci_level for a numeric value, or set boot = FALSE.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Warn that the formula SE and interval belong to the mean
#'
#' The formula (SD divided by the square root of n, interval from a t
#' quantile) describes the precision of a mean. For another `fun` it does
#' not, e.g. for the share `mean(x > 5)` it is several times too large.
#'
#' @param fun The aggregation function (after `._ensure_function()`).
#' @param fun_label `fun` as written in the call.
#' @inheritParams aggregate_simulation
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_formula_ci <- function(fun, fun_label, boot, ci_level) {
  is_mean <- identical(fun, base::mean) || grepl("^(base::)?mean$", fun_label)
  if (!boot && !is.null(ci_level) && !is_mean) {
    warning("aggregate_simulation(): the standard error and confidence interval ",
            "use the formula for the mean (SD / sqrt(n)), which does not describe ",
            "the precision of fun = ", fun_label, ". Use boot = TRUE for a ",
            "standard error and interval of this statistic.", call. = FALSE)
  }
  invisible(NULL)
}

#' Check and prepare group_by of aggregate_simulation()
#'
#' Turns `"item"` into `item_id`, removes duplicates and checks that the
#' columns exist. Grouping by item in a combined result needs the same
#' items in the same order in every run.
#'
#' @param group_by The `group_by` argument (not `NULL` or `""`, which are
#'   handled before).
#' @param sim_result The result.
#'
#' @return The prepared `group_by`.
#'
#' @noRd
._check_aggregate_groups <- function(group_by, sim_result) {
  data <- sim_result[["data"]]
  checkmate::assertCharacter(group_by, min.len = 1, any.missing = FALSE)
  group_by <- unique(._resolve_item_alias(group_by, data))
  ._check_columns(group_by, data, "group_by")
  if ("item_id" %in% group_by) {
    ._assert_identical_item_sets(sim_result, "aggregate_simulation()")
  }
  group_by
}

#' Columns to summarize in aggregate_simulation()
#'
#' Without `cols`: every numeric or logical column that is model output, i.e. not a
#' column added by the package, not a design factor, not `simulation_id`
#' and not a criterion column. With `cols`: those columns, leaving out
#' non-numeric ones with a warning.
#'
#' @param data,meta Data and metadata of the result.
#' @param cols The `cols` argument.
#'
#' @return Character vector of column names; an error if none is numeric.
#'
#' @noRd
._content_columns <- function(data, meta, cols) {
  # Yes/no (logical) fields count as 1/0, so the mean is the share of TRUE
  is_numeric_col <- function(col) is.numeric(data[[col]]) || is.logical(data[[col]])
  if (is.null(cols)) {
    factor_cols <- ._factor_names(meta)
    missing_factors <- setdiff(factor_cols, names(data))
    if (length(missing_factors) > 0) {
      warning("Factor columns from metadata not found in result data: ",
              paste(missing_factors, collapse = ", "),
              ". They will be ignored.", call. = FALSE)
    }
    content_cols <- Filter(is_numeric_col, ._model_output_cols(data, meta))
  } else {
    checkmate::assertCharacter(cols, min.len = 1, any.missing = FALSE)
    ._check_columns(cols, data, "cols")
    non_numeric <- Filter(Negate(is_numeric_col), cols)
    if (length(non_numeric) > 0) {
      warning("Non-numeric columns dropped from aggregation: ",
              paste(non_numeric, collapse = ", "))
    }
    content_cols <- Filter(is_numeric_col, cols)
  }
  if (length(content_cols) == 0) {
    stop("No numeric content columns found to aggregate.")
  }
  content_cols
}

#' Warn when no column could show whether fun returns several values
#'
#' `._is_multi_value_fun()` needs a non-missing value to try `fun` on;
#' without one it assumes a single value.
#'
#' @param data Result data.
#' @param content_cols Columns to summarize.
#' @param multi_info Output of `._is_multi_value_fun()`.
#'
#' @return `invisible(NULL)`.
#'
#' @noRd
._warn_untested_multi <- function(data, content_cols, multi_info) {
  has_values <- any(vapply(content_cols, function(col) any(!is.na(data[[col]])), logical(1)))
  if (!has_values && !multi_info$is_multi) {
    warning(
      "No column had enough non-NA values to test multi-value behavior. ",
      "Falling back to scalar aggregation.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

#' Summary of one column within one group
#'
#' Applies `fun` and adds the number of values, the standard error and the
#' interval, from the formula or the bootstrap. A `fun` that returns
#' several values gives one set of columns per value, with the value's name
#' or position as suffix (e.g. `rating_agg.25`).
#'
#' @param vals The values of the column in this group.
#' @param col The column name, used as prefix of the output columns.
#' @param bounds Lower and upper limit of the interval for this column
#'   (`NA` for none).
#' @param multi_info Output of `._is_multi_value_fun()`.
#' @inheritParams aggregate_simulation
#'
#' @return Named list of output values, in output column order:
#'   `<col>_n`, then per value `<col>_agg`, `<col>_se`, `<col>_ci_lower`,
#'   `<col>_ci_upper`.
#'
#' @noRd
._summarize_column <- function(vals, col, fun, na_rm, ci_level, boot, repetitions,
                               bounds, multi_info) {
  cells <- list()
  cells[[paste0(col, "_n")]] <- sum(!is.na(vals))
  agg_val <- ._call_fun(vals, fun, na_rm)

  if (multi_info$is_multi) {
    n_vals <- multi_info$n_values
    suffixes <- ._multi_value_suffixes(multi_info)
    # An all-NA group gives a single NA; one per value is needed
    if (length(agg_val) == 1 && is.na(agg_val)) agg_val <- rep(NA_real_, n_vals)
    value_at <- function(j) agg_val[j]
    boot_stats <- if (boot && !is.null(ci_level)) {
      ._bootstrap_statistic_multi(vals, fun, na_rm, repetitions, n_vals)
    }
  } else {
    n_vals <- 1
    suffixes <- ""
    value_at <- function(j) agg_val
    boot_stats <- NULL
  }

  for (j in seq_len(n_vals)) {
    cells[[paste0(col, "_agg", suffixes[j])]] <- value_at(j)
    if (is.null(ci_level)) next
    ci <- if (!na_rm && anyNA(vals)) {
      # With missing values kept, the summary is NA, and so are its SE and
      # interval (instead of computing them from the other values, or from
      # the resamples that happen to miss the NAs)
      list(se = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_)
    } else if (boot) {
      draws <- if (is.null(boot_stats)) {
        ._bootstrap_statistic(vals, fun, na_rm, repetitions)
      } else {
        boot_stats[, j]
      }
      ._compute_boot_ci(draws, ci_level, bounds[1], bounds[2], n_obs = sum(!is.na(vals)))
    } else {
      ._compute_analytical_ci(value_at(j), vals, ci_level, bounds[1], bounds[2])
    }
    cells[[paste0(col, "_se", suffixes[j])]]       <- ci$se
    cells[[paste0(col, "_ci_lower", suffixes[j])]] <- ci$ci_lower
    cells[[paste0(col, "_ci_upper", suffixes[j])]] <- ci$ci_upper
  }
  cells
}

#' Column suffixes for a fun that returns several values
#'
#' The names of the values (e.g. `".25%"` becomes `".25"`), or their
#' positions (`".1"`, `".2"`) when they have no names.
#'
#' @param multi_info Output of `._is_multi_value_fun()`.
#'
#' @return Character vector, one suffix per value.
#'
#' @noRd
._multi_value_suffixes <- function(multi_info) {
  raw_names <- multi_info$names
  if (!is.null(raw_names) && any(nzchar(raw_names))) {
    paste0(".", ._sanitize_name(raw_names))
  } else {
    paste0(".", seq_len(multi_info$n_values))
  }
}


#' Check a ci_lower_bound or ci_upper_bound argument
#'
#' @param x The value given: `"value_range"`, a finite number, or `NULL`.
#' @param name Argument name for the error message.
#'
#' @return `invisible(NULL)`; an error for other values.
#'
#' @noRd
._check_ci_bound <- function(x, name) {
  if (is.null(x) || identical(x, "value_range")) return(invisible(NULL))
  if (!checkmate::testNumber(x, finite = TRUE)) {
    stop("`", name, "` must be \"value_range\", a number or NULL.", call. = FALSE)
  }
  invisible(NULL)
}

#' Limits of the confidence interval per column
#'
#' Numbers apply to all columns and `NULL` means no limit. With
#' `"value_range"`, each column gets the range recorded for it in the
#' result, if `fun` is `mean` or `median`; a message names the limits used.
#'
#' @param sim_result A `sim_result` object.
#' @param cols The summarized columns.
#' @param lower,upper The `ci_lower_bound` and `ci_upper_bound` arguments.
#' @param fun_label The `fun` argument as written by the user.
#' @param ci_level The `ci_level` argument; `NULL` means no interval and
#'   no message.
#'
#' @return A named list with one `c(lower, upper)` per column, `NA` for no
#'   limit on that side.
#'
#' @noRd
._resolve_ci_bounds <- function(sim_result, cols, lower, upper, fun_label, ci_level) {
  location <- grepl("^((base::)?mean|(stats::)?median)$", fun_label)
  use_lower <- identical(lower, "value_range")
  use_upper <- identical(upper, "value_range")
  used <- character()
  bounds <- lapply(stats::setNames(cols, cols), function(col) {
    recorded <- if (location && (use_lower || use_upper)) {
      ._recorded_value_range(sim_result, col)$range
    } else {
      c(NA_real_, NA_real_)
    }
    pick <- function(arg, rec) {
      if (identical(arg, "value_range")) rec else if (is.null(arg)) NA_real_ else arg
    }
    from_range <- c(use_lower, use_upper) & !is.na(recorded)
    if (any(from_range)) {
      shown <- recorded
      shown[!from_range] <- NA_real_
      used <<- c(used, paste0(col, ": ", ._range_label(shown)))
    }
    c(pick(lower, recorded[1]), pick(upper, recorded[2]))
  })
  if (!is.null(ci_level) && length(used) > 0) {
    message("aggregate_simulation(): confidence intervals are kept within ",
            "the value range of the run (", paste(used, collapse = "; "),
            "). Set ci_lower_bound and ci_upper_bound to other numbers, or ",
            "to NULL for no limit.")
  }
  bounds
}

#' Resolve "item" alias to "item_id" column name
#'
#' The result data has no column `item` (only the index `item_id`), so
#' `"item"` in a `group_by` or similar argument is read as `"item_id"`.
#' Accepts the result data or a `sim_result`; anything else, and
#' non-character input, is returned unchanged so that the caller's own
#' checks report the problem.
#' @return `group_by` with `"item"` replaced by `"item_id"`, without
#'   duplicates.
#' @noRd
._resolve_item_alias <- function(group_by, data) {
  if (inherits(data, "sim_result")) data <- data[["data"]]
  if (!is.character(group_by) || !is.data.frame(data)) return(group_by)
  if ("item_id" %in% names(data)) {
    group_by[!is.na(group_by) & group_by == "item"] <- "item_id"
  }
  unique(group_by)
}


#' Ensure fun is a callable function (also accepts one-sided formulas)
#' @noRd
._ensure_function <- function(fun) {
  if (is.function(fun) && !inherits(fun, "formula")) return(fun)
  if (inherits(fun, "formula")) {
    if (length(fun) != 2L) {
      stop("Only one-sided formulas are supported for fun (e.g. ~ mean(x, na.rm = TRUE)).", call. = FALSE)
    }
    f <- function(x, ...) NULL
    body(f) <- fun[[2]]
    environment(f) <- environment(fun)
    return(f)
  }
  stop("fun must be a function or a one-sided formula.", call. = FALSE)
}


#' Call fun on a vector, removing NAs first when na_rm is TRUE
#'
#' When `na_rm = TRUE` and the group's values are all NA, the (NA-stripped)
#' input is empty. Many functions return `NaN`, `-Inf` or an error for a
#' zero-length vector, so `NA_real_` is returned instead and `fun` is not
#' called.
#' @noRd
._call_fun <- function(vals, fun, na_rm) {
  if (na_rm) vals <- vals[!is.na(vals)]
  if (length(vals) == 0) return(NA_real_)
  fun(vals)
}



#' Check if fun returns multiple values (vector output)
#'
#' `fun` is tried on all valid values of each column. The number of values
#' it returns decides, also when some of them are `NA` or `NaN` (e.g. the
#' mean of a subset that happens to be empty); an error counts as one value.
#' @noRd
._is_multi_value_fun <- function(fun, data, content_cols, na_rm) {
  for (col in content_cols) {
    sample_vals <- data[[col]][!is.na(data[[col]])]
    if (length(sample_vals) > 0) {
      out <- tryCatch(._call_fun(sample_vals, fun, na_rm), error = function(e) NA)
      if (length(out) > 1) {
        return(list(
          is_multi = TRUE,
          n_values = length(out),
          names    = names(out)
        ))
      }
    }
  }
  list(is_multi = FALSE, n_values = 1L, names = NULL)
}


#' Clip CI bounds to user-specified limits (NA-safe)
#' @noRd
._clip_ci_bounds <- function(ci_lower, ci_upper, lo_bound = NULL, hi_bound = NULL) {
  # NULL or NA: no limit on that side
  if (length(lo_bound) == 1 && !is.na(lo_bound)) ci_lower <- pmax(ci_lower, lo_bound)
  if (length(hi_bound) == 1 && !is.na(hi_bound)) ci_upper <- pmin(ci_upper, hi_bound)
  list(lower = ci_lower, upper = ci_upper)
}

#' Compute SE and CI from a bootstrap distribution (percentile method)
#' @noRd
._compute_boot_ci <- function(boot_stats, ci_level,
                              ci_lower_bound = NULL, ci_upper_bound = NULL,
                              n_obs = Inf) {
  valid_n <- sum(is.finite(boot_stats))
  # Resampling fewer than two observations only repeats them; the spread of
  # such a bootstrap says nothing about uncertainty.
  if (valid_n < 2 || n_obs < 2) {
    # Match ._compute_analytical_ci behavior: return NA instead of zero-width CI.
    clipped <- ._clip_ci_bounds(NA_real_, NA_real_, ci_lower_bound, ci_upper_bound)
    return(list(se = NA_real_, ci_lower = clipped$lower, ci_upper = clipped$upper))
  }
  se_val  <- stats::sd(boot_stats, na.rm = TRUE)
  alpha   <- 1 - ci_level
  boot_ci <- stats::quantile(boot_stats, probs = c(alpha / 2, 1 - alpha / 2), na.rm = TRUE)
  clipped <- ._clip_ci_bounds(boot_ci[1], boot_ci[2], ci_lower_bound, ci_upper_bound)
  list(se = se_val, ci_lower = clipped$lower, ci_upper = clipped$upper)
}

#' Compute SE and CI analytically (t-based) from raw data
#' @noRd
._compute_analytical_ci <- function(agg_val, vals, ci_level,
                                     ci_lower_bound = NULL, ci_upper_bound = NULL) {
  n_valid <- sum(!is.na(vals))
  if (n_valid >= 2) {
    se_val <- ._se(vals)
    tcrit  <- stats::qt((1 + ci_level) / 2, df = n_valid - 1)
    lo     <- agg_val - tcrit * se_val
    hi     <- agg_val + tcrit * se_val
  } else {
    se_val <- NA_real_
    lo     <- NA_real_
    hi     <- NA_real_
  }
  clipped <- ._clip_ci_bounds(lo, hi, ci_lower_bound, ci_upper_bound)
  list(se = se_val, ci_lower = clipped$lower, ci_upper = clipped$upper)
}

#' Bootstrap a statistic by resampling and applying fun
#' @noRd
._bootstrap_statistic <- function(vals, fun, na_rm, repetitions) {
  # Missing values are left out before resampling, so every resample has
  # the same number of valid values
  if (na_rm) vals <- vals[!is.na(vals)]
  n <- length(vals)
  if (n < 2) {
    return(rep(as.numeric(._call_fun(vals, fun, na_rm)), repetitions))
  }
  boot_stats <- vapply(
    seq_len(repetitions),
    function(.) ._call_fun(sample(vals, size = n, replace = TRUE), fun, na_rm),
    FUN.VALUE = numeric(1)
  )
  boot_stats
}

#' Produce a clean function name from a deparse() output
#' @noRd
._fun_clean_name <- function(fun_label) {
  # Strip ~ prefix from formula deparsing; strip "base::" qualifier.
  out <- sub("^~", "", fun_label)
  out <- sub("^base::", "", out)
  out
}

#' Sanitize a name for use as a column suffix
#' @noRd
._sanitize_name <- function(x) gsub("[^a-zA-Z0-9._-]", "", x)

#' Bootstrap a multi-value statistic, returning an repetitions x n_values matrix
#' @noRd
._bootstrap_statistic_multi <- function(vals, fun, na_rm, repetitions, n_values) {
  if (na_rm) vals <- vals[!is.na(vals)]
  n <- length(vals)
  if (n < 2) {
    single <- ._call_fun(vals, fun, na_rm)
    return(matrix(single, nrow = repetitions, ncol = n_values, byrow = TRUE))
  }
  boot_matrix <- matrix(NA_real_, nrow = repetitions, ncol = n_values)
  for (b in seq_len(repetitions)) {
    sampled       <- sample(vals, size = n, replace = TRUE)
    boot_matrix[b, ] <- ._call_fun(sampled, fun, na_rm)
  }
  boot_matrix
}
