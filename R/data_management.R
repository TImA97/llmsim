#' Join Simulation Results with Criterion Data
#'
#' Matches rows of a criterion data frame against the items stored in a
#' `sim_result` object, returning the simulation data with criterion
#' columns appended. The join is performed on the item text;
#' the user specifies which column of the criterion data corresponds
#' to the item text.
#'
#' @param sim_result A `sim_result` object.
#' @param criterion A data frame containing criterion / reference data.
#'   Must contain a column matching `key_col` whose values correspond
#'   to the item text from the simulation.
#' @param key_col Character scalar naming the column in `criterion` that
#'   holds the item identifier for joining (e.g. the text column that
#'   matches the `items` vector used in the simulation).
#' @param add_cols Character vector of column names to include from the
#'   criterion data. If `NULL` (default), all columns except `key_col`
#'   are added. Use this to exclude large / irrelevant columns.
#' @param drop_unmatched Logical. If `TRUE` (default), drop simulation
#'   rows that have no matching criterion row (inner-join behavior).
#'   If `FALSE`, keep all simulation rows and fill criterion columns
#'   with `NA` for unmatched items (left-join behavior).
#'
#' @return A `sim_result` object (same class as the input) with the
#'   joined data in the `\code{data}` slot. When `drop_unmatched = TRUE`,
#'   rows where the criterion key does not match are dropped. When
#'   `drop_unmatched = FALSE`, all simulation rows are kept and
#'   criterion columns are `NA` for unmatched items. The
#'   `\code{metadata}` gains a single `\code{criterion_cols}` entry
#'   listing which columns originated from the criterion data frame.
#'   Duplicate column names (other than the join key) are suffixed
#'   with `".criterion"` to disambiguate.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(
#'     prompt = "Rate {{item}}",
#'     items = c("Apple", "Banana"),
#'     factors = list(style = c("formal")),
#'     models = "llama3",
#'     provider = "ollama",
#'     n_iter = 2
#'   )
#'
#'   crit <- data.frame(
#'     fruit = c("Apple", "Banana"),
#'     gold_rating = c(4.2, 3.1),
#'     category = c("tropical", "tropical"),
#'     stringsAsFactors = FALSE
#'   )
#'
#'   joined <- join_criterion(res, crit, key_col = "fruit")
#' }
join_criterion <- function(sim_result, criterion, key_col, add_cols = NULL,
                           drop_unmatched = TRUE) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertDataFrame(criterion)
  checkmate::assertCharacter(key_col, len = 1, any.missing = FALSE)
  checkmate::assertLogical(drop_unmatched, len = 1, any.missing = FALSE)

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

  # Retrieve simulation data and items vector
  data  <- sim_result$data
  items <- sim_result$metadata$call_args$items

  # Validate item_id: no NAs, and all values in range
  if (anyNA(data$item_id)) {
    stop("item_id contains NA values.")
  }
  if (any(data$item_id < 1 | data$item_id > length(items))) {
    stop("item_id values in simulation data are out of range for the items vector.")
  }

  # Warn if items has duplicates — join will fan out rows
  if (anyDuplicated(items)) {
    warning("Duplicate values in the items vector; the join may produce duplicate rows.")
  }

  # Build item_id -> item_text lookup table
  item_lookup <- data.frame(
    item_id   = seq_along(items),
    item_text = items,
    stringsAsFactors = FALSE
  )

  # Detect and rename criterion columns that clash with simulation columns.
  # key_col is excluded because it is consumed by the join and never lands in
  # the result; item_text is excluded because it is a transient helper column.
  result_cols    <- names(data)
  crit_payload   <- setdiff(names(crit), key_col)   # cols that will land in result
  dup_cols       <- intersect(crit_payload, c(result_cols, "item_text"))
  rename_map     <- character(0)

  if (length(dup_cols) > 0) {
    rename_map <- stats::setNames(paste0(dup_cols, ".criterion"), dup_cols)
    colnames(crit)[colnames(crit) %in% dup_cols] <-
      rename_map[colnames(crit)[colnames(crit) %in% dup_cols]]
  }

  # Step 1: attach item_text to the simulation data
  with_text <- dplyr::left_join(data, item_lookup, by = "item_id")

  # Step 2: join criterion on item_text == key_col
  join_by_vec <- stats::setNames(key_col, "item_text")
  if (drop_unmatched) {
    joined <- dplyr::inner_join(with_text, crit, by = join_by_vec)
  } else {
    joined <- dplyr::left_join(with_text, crit, by = join_by_vec)
  }

  # Drop the transient helper column
  joined$item_text <- NULL

  # Criterion columns now present in the result (post-rename, key excluded)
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

#' Cost Summary for Simulation Results
#'
#' Computes a per-group cost and resource usage summary from a `sim_result`
#' object. For each group (default: per model), it reports call counts, token
#' usage, costs, and durations. An extrapolation table shows projected costs
#' for increased iteration counts.
#'
#' @param sim_result A `sim_result` object.
#' @param group_by Character vector of column names to group by.
#'   Default: `"model"`.
#' @param extrapolate Numeric vector of multipliers for cost extrapolation.
#'   Each multiplier shows the projected total costs if the simulation were
#'   run with that many times the iterations. Default: `c(2, 5, 10)`.
#'   Set to `NULL` to skip extrapolation.
#'
#' @return A `cost_summary` list with elements:
#'   \itemize{
#'     \item `summary` — data frame with one row per group plus a Total row,
#'       columns: `n`, `n_with_cost`, `total_tokens_in`, `total_tokens_out`,
#'       `total_cost_usd`, `mean_cost_usd`, `total_duration_s`,
#'       `mean_duration_s`.
#'     \item `extrapolation` — data frame with one row per extrapolation
#'       factor, same cost/time columns scaled by the factor. Omitted if
#'       `extrapolate = NULL`.
#'   }
#'
#' @export
#'
#' @examples
#' \dontrun{
#'   res <- llm_simulation(prompt = "Rate {{item}}", items = c("A", "B"),
#'                         factors = list(style = c("formal")),
#'                         models = "llama3", provider = "ollama", n_iter = 2)
#'   cost_summary(res)
#'   cost_summary(res, extrapolate = c(3, 10, 20))
#' }
cost_summary <- function(sim_result,
                         group_by = "model",
                         extrapolate = c(2, 5, 10)) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE)
  if (!is.null(extrapolate)) {
    checkmate::assertNumeric(extrapolate, lower = 0, any.missing = FALSE)
  }

  data <- sim_result[["data"]]
  meta <- sim_result[["metadata"]]

  # Validate group_by columns exist
  if (!all(group_by %in% names(data))) {
    stop("group_by columns must exist in the result data: ",
         paste(setdiff(group_by, names(data)), collapse = ", "))
  }

  # Helper: safe sum — returns NA if all values are NA, else sum
  safe_sum <- function(x) {
    if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }

  safe_mean <- function(x) {
    if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }

  # Get unique groups
  groups <- unique(data[, group_by, drop = FALSE])
  group_labels <- apply(groups, 1, function(row) {
    paste(as.character(row), collapse = " / ")
  })

  # Build summary table
  summary_list <- lapply(seq_len(nrow(groups)), function(i) {
    grp <- groups[i, ]
    mask <- mapply(function(col, val) {
      data[[col]] == val
    }, group_by, grp, SIMPLIFY = FALSE)
    mask <- Reduce(`&`, mask)
    sub <- data[mask, , drop = FALSE]

    # For group label column
    grp_label <- group_labels[i]

    n_calls <- nrow(sub)
    n_cost <- sum(!is.na(sub$cost_usd))
    t_tokens_in <- safe_sum(sub$tokens_in)
    t_tokens_out <- safe_sum(sub$tokens_out)
    t_cost <- safe_sum(sub$cost_usd)
    m_cost <- safe_mean(sub$cost_usd)
    t_dur_ms <- safe_sum(sub$duration_ms)
    m_dur_ms <- safe_mean(sub$duration_ms)

    data.frame(
      group = grp_label,
      n = n_calls,
      n_with_cost = n_cost,
      total_tokens_in = t_tokens_in,
      total_tokens_out = t_tokens_out,
      total_cost_usd = t_cost,
      mean_cost_usd = m_cost,
      total_duration_s = if (!is.na(t_dur_ms)) t_dur_ms / 1000 else NA_real_,
      mean_duration_s = if (!is.na(m_dur_ms)) m_dur_ms / 1000 else NA_real_,
      stringsAsFactors = FALSE
    )
  })

  summary_df <- do.call(rbind, summary_list)

  # Add total row
  total_row <- data.frame(
    group = "Total",
    n = nrow(data),
    n_with_cost = sum(!is.na(data$cost_usd)),
    total_tokens_in = safe_sum(data$tokens_in),
    total_tokens_out = safe_sum(data$tokens_out),
    total_cost_usd = safe_sum(data$cost_usd),
    mean_cost_usd = safe_mean(data$cost_usd),
    total_duration_s = safe_sum(data$duration_ms) / 1000,
    mean_duration_s = safe_mean(data$duration_ms) / 1000,
    stringsAsFactors = FALSE
  )

  summary_df <- rbind(summary_df, total_row)

  # Build result list
  result <- list(summary = summary_df)

  # Build extrapolation table
  if (!is.null(extrapolate)) {
    extrap_list <- lapply(extrapolate, function(fac) {
      data.frame(
        group = paste0(fac, "x"),
        n = total_row$n * fac,
        n_with_cost = if (!is.na(total_row$n_with_cost)) total_row$n_with_cost * fac else NA_real_,
        total_tokens_in = if (!is.na(total_row$total_tokens_in)) total_row$total_tokens_in * fac else NA_real_,
        total_tokens_out = if (!is.na(total_row$total_tokens_out)) total_row$total_tokens_out * fac else NA_real_,
        total_cost_usd = if (!is.na(total_row$total_cost_usd)) total_row$total_cost_usd * fac else NA_real_,
        mean_cost_usd = total_row$mean_cost_usd,
        total_duration_s = if (!is.na(total_row$total_duration_s)) total_row$total_duration_s * fac else NA_real_,
        mean_duration_s = total_row$mean_duration_s,
        stringsAsFactors = FALSE
      )
    })
    result$extrapolation <- do.call(rbind, extrap_list)
  }

  # Attach metadata for print method
  result$wall_clock <- meta$total_seconds
  class(result) <- "cost_summary"

  invisible(result)
}

#' Print a cost_summary object
#'
#' @param x A cost_summary object
#' @param ... Unused
#'
#' @return The object (invisibly)
#'
#' @export
print.cost_summary <- function(x, ...) {
  fmt_num <- scales::number_format()

  fmt <- "  %-20s  %7d  %11d  %12s  %12s  %10s  %10s  %8s  %8s"
  hdr <- "  %-20s  %7s  %11s  %12s  %12s  %10s  %10s  %8s  %8s"
  sep_line <- strrep("-", 103)

  format_row <- function(df) {
    lines <- character(nrow(df))
    for (i in seq_len(nrow(df))) {
      r <- df[i, ]
      t_in <- if (is.na(r$total_tokens_in)) "NA" else fmt_num(r$total_tokens_in)
      t_out <- if (is.na(r$total_tokens_out)) "NA" else fmt_num(r$total_tokens_out)
      t_cost <- if (is.na(r$total_cost_usd)) "NA" else sprintf("$%.4f", r$total_cost_usd)
      m_cost <- if (is.na(r$mean_cost_usd)) "NA" else sprintf("$%.4f", r$mean_cost_usd)
      t_dur <- if (is.na(r$total_duration_s)) "NA" else sprintf("%.1fs", r$total_duration_s)
      m_dur <- if (is.na(r$mean_duration_s)) "NA" else sprintf("%.1fs", r$mean_duration_s)
      lines[i] <- sprintf(fmt,
                          r$group, r$n, r$n_with_cost,
                          t_in, t_out, t_cost, m_cost, t_dur, m_dur)
    }
    lines
  }

  cat("Cost summary\n")
  cat(sep_line, "\n", sep = "")
  cat(sprintf(hdr,
              "group", "n_calls", "n_with_cost", "tokens_in", "tokens_out",
              "total_cost", "mean_cost", "total_dur", "mean_dur"), "\n")
  cat(sep_line, "\n", sep = "")
  cat(format_row(x$summary), sep = "\n")
  cat("\n")

  if (!is.null(x$extrapolation)) {
    cat("Extrapolated costs (Total x factor)\n")
    cat(sep_line, "\n", sep = "")
    cat(sprintf(hdr,
                "factor", "n_calls", "n_with_cost", "tokens_in", "tokens_out",
                "total_cost", "mean_cost", "total_dur", "mean_dur"), "\n")
    cat(sep_line, "\n", sep = "")
    cat(format_row(x$extrapolation), sep = "\n")
    cat("\n")
  }

  # Wall-clock footer
  wc <- x$wall_clock
  if (is.list(wc)) {
    cat(sprintf("Wall-clock time: %s seconds\n",
                paste(sprintf("%.1f", wc), collapse = ", ")))
  } else {
    cat(sprintf("Wall-clock time: %.1f seconds\n", wc))
  }

  invisible(x)
}
