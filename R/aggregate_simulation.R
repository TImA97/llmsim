#' Aggregate Simulation Results
#'
#' Extract and aggregate schema-derived columns from a `sim_result` object
#' at any granularity. Groups by the specified columns, then computes an
#' aggregation function (default: mean) with standard error and confidence
#' interval for each numeric content column.
#'
#' @param sim_result A `sim_result` object.
#' @param group_by Character vector of column names to group by.
#'   Default `c("item")` which resolves to the `"item_id"` column.
#'   Accepts `"item"` as an alias for `"item_id"`. When `NULL` or `""`,
#'   returns the raw result data frame without aggregation (passthrough).
#'   When grouping by `item`/`item_id` on a combined result, all runs must
#'   have used identical items in identical order (otherwise an error is
#'   raised, since `item_id` is only meaningful relative to each run's own
#'   items vector).
#' @param cols Character vector of content columns to aggregate.
#'   Default `NULL` which uses all numeric schema-derived columns.
#' @param fun A function applied to each group (default `mean`). It is called
#'   as `fun(x)`, where `x` is the group's values. When `na_rm = TRUE` (the
#'   default) `NA`s are removed from `x` before the call, so `fun` can be a
#'   plain one-argument function such as `mean`, `sd`, or
#'   `function(x) median(x)`. A one-sided formula is also accepted (e.g.
#'   `~ median(x)` or `~ quantile(x, probs = c(0.25, 0.5, 0.75))`). When using
#'   a formula, `x` is the sole argument passed to the body; bare names like
#'   `mean`, `sd` resolve through R's lexical scope (parent frames), so local
#'   variables defined inside the function that calls \code{aggregate_simulation}
#'   are not accessible.
#'   When \code{na_rm = TRUE}, NAs are stripped before evaluation, so any
#'   \code{na.rm} argument inside the formula is unnecessary (the values arrive
#'   clean). If `fun` returns a single value per group, SE and CI are also computed.
#'   If it returns a vector (multi-value), separate columns are created per value
#'   position; SE/CI are computed per position (analytically by default, or
#'   via bootstrap when \code{boot = TRUE}).
#' @param na_rm Logical. When `TRUE` (default), `NA` values are removed from
#'   each column before `fun` is called, so `fun` can ignore `NA`s (e.g.
#'   `mean`, `sd`, `function(x) median(x)`). When `FALSE`, `fun` receives the
#'   raw values including `NA`s and must handle them itself — for example to
#'   compute an `na_count` or to apply `na.rm` inside the function.
#' @param ci_level Numeric strictly in `(0, 1)`. Confidence level for the
#'   confidence interval. Default `0.95`. Set to `NULL` to skip CI computation.
#' @param ci_lower_bound Numeric scalar or `NULL` (default). If set, CI lower
#'   bounds are clipped to be no smaller than this value. Useful for bounded
#'   scales (e.g. `1` for a 1-5 rating scale).
#' @param ci_upper_bound Numeric scalar or `NULL` (default). If set, CI upper
#'   bounds are clipped to be no larger than this value. Useful for bounded
#'   scales (e.g. `5` for a 1-5 rating scale).
#' @param boot Logical. When `FALSE` (default), SE and CI use the standard
#'   analytical formula on the raw data (`agg_val ± t * se`, where `t` is the
#'   critical value from a `t` distribution with `df = n - 1`). Note: the SE is
#'   based on the raw values, so this is only correct for `fun = mean`. For
#'   other functions (e.g. `sd`, `median`), set `boot = TRUE` to bootstrap the
#'   statistic and get a consistent SE/CI (a warning is issued when
#'   `boot = FALSE` with a non-mean `fun`). When `TRUE`, bootstrap the statistic
#'   and use the percentile method (quantiles of the bootstrap distribution).
#' @param n_boot Integer >= 2. Number of bootstrap resamples. Default `1000`.
#'
#' @return A data.frame. When `group_by` is `NULL` or `""`, returns the raw
#'   result data. Otherwise, returns a data.frame with the `group_by` columns
#'   plus per-column results. For scalar aggregation functions: `{col}_agg`,
#'   `{col}_se`, `{col}_ci_lower`, `{col}_ci_upper`, `{col}_n`. For multi-value
#'   aggregation functions (e.g.\ `quantile`), separate columns are created per
#'   value position: `{col}_agg.{pos}`, `{col}_se.{pos}`, `{col}_ci_lower.{pos}`,
#'   `{col}_ci_upper.{pos}`, and `{col}_n`, where `{pos}` is the value name
#'   (sanitized) or a 1-based index. An attribute
#'   `aggregate_metadata` contains the grouping columns, aggregated columns,
#'   function name, CI level, and observation counts.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   design <- create_design(
#'     prompt = "Rate {{item}} in a {{style}} tone.",
#'     items = c("A", "B", "C"),
#'     factors = list(style = c("formal", "casual")),
#'     models = "llama3.1:8b",
#'     system_prompt = ""
#'   )
#'   res <- llm_simulation(design, provider = "ollama", iterations = 5,
#'     response_schema = ellmer::type_object(rating = ellmer::type_integer()))
#'
#'   # Per-item mean ratings
#'   aggregate_simulation(res)
#'
#'   # Per model-item breakdown
#'   aggregate_simulation(res, group_by = c("model", "item"))
#'
#'   # Median instead of mean
#'   aggregate_simulation(res, fun = median)
#'
#'   # One-sided formula (data is x; NAs are removed before the call)
#'   aggregate_simulation(res, fun = ~ median(x))
#'
#'   # Clip CIs to a bounded 1-5 rating scale
#'   aggregate_simulation(res, ci_lower_bound = 1, ci_upper_bound = 5)
#'
#'   # Raw data (no aggregation)
#'   aggregate_simulation(res, group_by = NULL)
#' }
aggregate_simulation <- function(sim_result,
                                 group_by = c("item"),
                                 cols = NULL,
                                 fun = mean,
                                 na_rm = TRUE,
                                 ci_level = 0.95,
                                 ci_lower_bound = NULL,
                                 ci_upper_bound = NULL,
                                 boot = FALSE,
                                 n_boot = 1000) {

  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertLogical(na_rm, len = 1)
  checkmate::assertLogical(boot, len = 1)
  if (boot) checkmate::assertInt(n_boot, lower = 2)

  if (!is.null(ci_level)) {
    checkmate::assertNumeric(ci_level, len = 1, lower = 0, upper = 1)
    if (ci_level <= 0 || ci_level >= 1) {
      stop("ci_level must be strictly between 0 and 1.", call. = FALSE)
    }
  }

  if (!is.null(ci_lower_bound)) checkmate::assertNumber(ci_lower_bound, finite = TRUE, .var.name = "ci_lower_bound")
  if (!is.null(ci_upper_bound)) checkmate::assertNumber(ci_upper_bound, finite = TRUE, .var.name = "ci_upper_bound")
  if (!is.null(ci_lower_bound) && !is.null(ci_upper_bound) && ci_lower_bound >= ci_upper_bound) {
    stop("ci_lower_bound must be less than ci_upper_bound when both are specified.", call. = FALSE)
  }

  # Catch contradictory flag combination before running bootstrap work that produces no output.
  if (is.null(ci_level) && boot) {
    warning(
      "ci_level = NULL with boot = TRUE: bootstrap will be skipped ",
      "(no CI to compute). Set ci_level for a numeric value, or set boot = FALSE.",
      call. = FALSE
    )
  }

  # Capture the original expression label before ._ensure_function converts it
  fun_label <- deparse1(substitute(fun), width.cutoff = 500L)

  # Warn if analytical SE/CI is used with a non-mean function
  if (!boot && !is.null(ci_level) && !grepl("^(base::)?mean$", fun_label, ignore.case = TRUE)) {
    warning(
      "Analytical SE/CI assumes fun = mean. For other functions the ",
      "reported SE/CI is an approximation. Consider boot = TRUE for ",
      "a bootstrap-based estimate.",
      call. = FALSE
    )
  }

  data <- sim_result[["data"]]
  meta <- sim_result[["metadata"]]

  # return raw data when no grouping
  if (is.null(group_by) || identical(group_by, "")) {
    return(data)
  }

  # Validate group_by is a character vector
  checkmate::assertCharacter(group_by, min.len = 1, any.missing = FALSE)

  # Resolve "item" -> "item_id" alias and deduplicate
  group_by <- ._resolve_item_alias(group_by, data)
  group_by <- unique(group_by)

  # Validate group_by columns exist
  missing_grp <- setdiff(group_by, names(data))
  if (length(missing_grp) > 0) {
    stop("group_by columns not found in result data: ",
         paste(missing_grp, collapse = ", "))
  }

  # Grouping by item on a combined result pools item_id across runs; only
  # valid when every run used identical items in identical order.
  if ("item_id" %in% group_by) {
    ._assert_identical_item_sets(sim_result, "aggregate_simulation()")
  }

  # Validate fun is a function or formula
  fun <- ._ensure_function(fun)

  # Identify content columns
  if (is.null(cols)) {
    factor_col_names <- ._get_factor_col_names(meta, data)
    # Validate that metadata-reported factor names actually exist in the data.
    # The helper uses a heuristic to detect combined-sim structure; this guards
    # against silent mismatches where returned names don't match actual columns.
    missing_factors <- setdiff(factor_col_names, names(data))
    if (length(missing_factors) > 0) {
      warning("Factor columns from metadata not found in result data: ",
              paste(missing_factors, collapse = ", "),
              ". They will be ignored.", call. = FALSE)
      factor_col_names <- intersect(factor_col_names, names(data))
    }
    # Criterion columns (from join_criterion()) are not model output.
    content_cols <- setdiff(names(data), c(._result_meta_cols, factor_col_names,
                                           "simulation_id", meta[["criterion_cols"]]))
    content_cols <- content_cols[vapply(content_cols, function(col) is.numeric(data[[col]]), logical(1))]
  } else {
    checkmate::assertCharacter(cols, min.len = 1, any.missing = FALSE)
    missing_cols <- setdiff(cols, names(data))
    if (length(missing_cols) > 0) {
      stop("cols not found in result data: ", paste(missing_cols, collapse = ", "))
    }
    non_numeric <- cols[!vapply(cols, function(col) is.numeric(data[[col]]), logical(1))]
    if (length(non_numeric) > 0) {
      warning("Non-numeric columns dropped from aggregation: ",
              paste(non_numeric, collapse = ", "))
    }
    content_cols <- cols[vapply(cols, function(col) is.numeric(data[[col]]), logical(1))]
  }

  if (length(content_cols) == 0) {
    stop("No numeric content columns found to aggregate.")
  }

  # Validate that every selected content column actually exists in the data.
  missing_content <- setdiff(content_cols, names(data))
  if (length(missing_content) > 0) {
    stop("Content columns not found in sim_result data: ",
         paste(missing_content, collapse = ", "))
  }

  # Test fun on a sample to determine if it returns scalar or vector
  multi_info <- ._is_multi_value_fun(fun, data, content_cols, na_rm)
  is_multi   <- multi_info$is_multi

  # Warn if no column had enough observations to test multi-value behavior.
  # The helper silently falls back to scalar in that case; surface the decision.
  has_tested <- FALSE
  for (col in content_cols) {
    if (any(!is.na(data[[col]]))) {
      has_tested <- TRUE
      break
    }
  }
  if (!has_tested && !multi_info$is_multi) {
    warning(
      "No column had enough non-NA values to test multi-value behavior. ",
      "Falling back to scalar aggregation.",
      call. = FALSE
    )
  }

  # Split data by groups
  split_list <- dplyr::group_split(
    data,
    dplyr::across(dplyr::all_of(group_by)),
    .keep = TRUE
  )

  # Compute aggregation per group
  results <- lapply(split_list, function(grp) {
    row <- grp[1, group_by, drop = FALSE]
    for (col in content_cols) {
      vals    <- grp[[col]]
      agg_val <- ._call_fun(vals, fun, na_rm)
      row[[paste0(col, "_n")]] <- sum(!is.na(vals))

      if (is_multi) {
        n_vals    <- multi_info$n_values
        raw_names <- multi_info$names
        suffixes <- if (!is.null(raw_names) && any(nzchar(raw_names))) {
          paste0(".", ._sanitize_name(raw_names))
        } else {
          paste0(".", seq_len(n_vals))
        }

        # All-NA group: ._call_fun() returns a scalar NA; expand it to one
        # value per position so the per-position indexing below does not
        # warn on out-of-bounds subscripts.
        if (length(agg_val) == 1 && is.na(agg_val)) {
          agg_val <- rep(NA_real_, n_vals)
        }

        boot_matrix <- if (boot && !is.null(ci_level)) {
          ._bootstrap_statistic_multi(vals, fun, na_rm, n_boot, n_vals)
        } else {
          NULL
        }

        for (j in seq_len(n_vals)) {
          row[[paste0(col, "_agg", suffixes[j])]] <- agg_val[j]
          if (!is.null(ci_level)) {
            ci <- if (boot) {
              ._compute_boot_ci(boot_matrix[, j], ci_level, ci_lower_bound, ci_upper_bound,
                                n_obs = sum(!is.na(vals)))
            } else {
              ._compute_analytical_ci(agg_val[j], vals, ci_level, ci_lower_bound, ci_upper_bound)
            }
            row[[paste0(col, "_se", suffixes[j])]]       <- ci$se
            row[[paste0(col, "_ci_lower", suffixes[j])]] <- ci$ci_lower
            row[[paste0(col, "_ci_upper", suffixes[j])]] <- ci$ci_upper
          }
        }
      } else {
        row[[paste0(col, "_agg")]] <- agg_val
        if (!is.null(ci_level)) {
          ci <- if (boot) {
            ._compute_boot_ci(
              ._bootstrap_statistic(vals, fun, na_rm, n_boot),
              ci_level, ci_lower_bound, ci_upper_bound,
              n_obs = sum(!is.na(vals))
            )
          } else {
            ._compute_analytical_ci(agg_val, vals, ci_level, ci_lower_bound, ci_upper_bound)
          }
          row[[paste0(col, "_se")]]       <- ci$se
          row[[paste0(col, "_ci_lower")]] <- ci$ci_lower
          row[[paste0(col, "_ci_upper")]] <- ci$ci_upper
        }
      }
    }
    row
  })

  result <- as.data.frame(dplyr::bind_rows(results))

  # Attach metadata
  attr(result, "aggregate_metadata") <- list(
    group_by       = group_by,
    cols           = content_cols,
    fun_name       = ._fun_clean_name(fun_label),
    fun_expression = fun_label,
    ci_level       = ci_level,
    is_multi_value = multi_info$is_multi,
    n_values       = multi_info$n_values,
    value_names    = multi_info$names,
    boot           = boot,
    n_boot         = n_boot
  )

  result
}


#' Resolve "item" alias to "item_id" column name
#' @keywords internal
._resolve_item_alias <- function(group_by, data) {
  ._resolved <- group_by
  for (i in seq_along(._resolved)) {
    if (._resolved[i] == "item" && "item_id" %in% names(data)) {
      ._resolved[i] <- "item_id"
    }
  }
  ._resolved
}


#' Ensure fun is a callable function (also accepts one-sided formulas)
#' @keywords internal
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
#' input is empty. Calling `fun` on a zero-length vector would return `NaN`
#' (plus a warning) on R >= 4.4, so return `NA_real_` instead and skip the
#' call.
#' @keywords internal
._call_fun <- function(vals, fun, na_rm) {
  if (na_rm) vals <- vals[!is.na(vals)]
  if (length(vals) == 0) return(NA_real_)
  fun(vals)
}


#' Get factor column names from metadata (works for single and combined sim_result)
#' @keywords internal
._get_factor_col_names <- function(meta, data) {
  call_args <- meta$call_args
  if (is.null(call_args)) return(character())
  # Single sim: call_args has 'items' at the top level.
  # Combined sim_result has call_args as a flat list of call objects (see ._flatten_call_args).
  if (is.list(call_args) && "items" %in% names(call_args)) {
    if (!is.null(call_args$factors)) return(names(call_args$factors))
    return(character())
  }
  # Combined sim: collect factor names from each call object.
  if (is.list(call_args) && length(call_args) > 0 && is.list(call_args[[1]])) {
    all_factors <- lapply(call_args, function(ca) {
      if (!is.null(ca$factors)) return(names(ca$factors))
      character()
    })
    return(unique(unlist(all_factors)))
  }
  character()
}


#' Check if fun returns multiple values (vector output)
#' @keywords internal
._is_multi_value_fun <- function(fun, data, content_cols, na_rm) {
  for (col in content_cols) {
    sample_vals <- utils::head(data[[col]][!is.na(data[[col]])], 5)
    if (length(sample_vals) > 0) {
      out <- tryCatch(._call_fun(sample_vals, fun, na_rm), error = function(e) NA)
      if (length(out) > 1 && !any(is.na(out))) {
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
#' @keywords internal
._clip_ci_bounds <- function(ci_lower, ci_upper, lo_bound = NULL, hi_bound = NULL) {
  if (!is.null(lo_bound)) ci_lower <- pmax(ci_lower, lo_bound)
  if (!is.null(hi_bound)) ci_upper <- pmin(ci_upper, hi_bound)
  list(lower = ci_lower, upper = ci_upper)
}

#' Compute SE and CI from a bootstrap distribution (percentile method)
#' @keywords internal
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
#' @keywords internal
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
#' @keywords internal
._bootstrap_statistic <- function(vals, fun, na_rm, n_boot) {
  n <- length(vals)
  if (n < 2) {
    return(rep(as.numeric(._call_fun(vals, fun, na_rm)), n_boot))
  }
  boot_stats <- vapply(
    seq_len(n_boot),
    function(.) ._call_fun(sample(vals, size = n, replace = TRUE), fun, na_rm),
    FUN.VALUE = numeric(1)
  )
  boot_stats
}

#' Produce a clean function name from a deparse() output
#' @keywords internal
._fun_clean_name <- function(fun_label) {
  # Strip ~ prefix from formula deparsing; strip "base::" qualifier.
  out <- sub("^~", "", fun_label)
  out <- sub("^base::", "", out)
  out
}

#' Sanitize a name for use as a column suffix
#' @keywords internal
._sanitize_name <- function(x) gsub("[^a-zA-Z0-9._-]", "", x)

#' Bootstrap a multi-value statistic, returning an n_boot x n_values matrix
#' @keywords internal
._bootstrap_statistic_multi <- function(vals, fun, na_rm, n_boot, n_values) {
  n <- length(vals)
  if (n < 2) {
    single <- ._call_fun(vals, fun, na_rm)
    return(matrix(single, nrow = n_boot, ncol = n_values, byrow = TRUE))
  }
  boot_matrix <- matrix(NA_real_, nrow = n_boot, ncol = n_values)
  for (b in seq_len(n_boot)) {
    sampled       <- sample(vals, size = n, replace = TRUE)
    boot_matrix[b, ] <- ._call_fun(sampled, fun, na_rm)
  }
  boot_matrix
}
