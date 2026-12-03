#' Summarize cost, tokens, time and energy of a run
#'
#' Shows what a run used: number of calls, tokens, money, time and energy,
#' per model (or per any other grouping) and in total. It also estimates
#' what a larger run would use. Use this after a small test run to decide
#' how many iterations you can afford.
#'
#' **Tokens** are the pieces of text a model reads and writes; providers
#' charge by them. `tokens_in` counts the prompt, `tokens_out` the answer.
#' Both are the counts the provider reports. How tokens are counted may change
#' with Ollama versions, for example.
#'
#' **Cost** in US dollars is the price that `ellmer` reports for each call.
#' It is often missing (`NA`), e.g. for local models (Ollama, LM Studio) or
#' models without a known price. `n_with_cost` tells you how many calls
#' have a cost.
#'
#' **Energy** in kilowatt hours is available only when energy was measured
#' during the run (see `track_energy` in [llm_simulation()]); otherwise it is
#' `NA`.
#'
#' **Extrapolation** means estimating a larger run from this one. The
#' extrapolation table multiplies the totals by each factor in
#' `extrapolate`: factor `5` shows the expected use of a run with five times
#' as many calls, e.g. 50 instead of 10 iterations.
#'
#' @details
#' Projected costs are computed per model: the mean cost of the model's
#' calls that have a cost, times its projected number of calls. A model's
#' calls without a reported cost therefore count as its average calls, and
#' models without any cost (e.g. local models, which are free) add
#' nothing. Tokens, duration and energy are the observed totals times the
#' factor.
#'
#' @param sim_result A result from [llm_simulation()] (a `sim_result`
#'   object).
#' @param group_by Names of the data columns to group by, as a character
#'   vector. One table row is made per combination of their values. Default
#'   `"model"`; e.g. `c("model", "example")` splits further by the factor
#'   `example`.
#'   `"item"` stands for the column `item_id`.
#' @param extrapolate Numbers to multiply the totals with for the
#'   extrapolation table (see above). Default `c(2, 5, 10)`. Use `NULL` to
#'   leave the table out.
#'
#' @return A `cost_summary` object, which prints as tables. It is a list
#'   with these elements:
#'   \itemize{
#'     \item `summary`: a data frame with one row per group plus a `"Total"`
#'       row, with columns `group`, `n` (number of calls), `n_with_cost`,
#'       `total_tokens_in`, `total_tokens_out`, `total_cost_usd`,
#'       `mean_cost_usd`, `total_energy_kwh` (divide by `n` for the energy
#'       per call), `total_duration_s` and `mean_duration_s` (seconds the calls took).
#'     \item `extrapolation`: a data frame with one row per factor in
#'       `extrapolate` (labeled e.g. `"5x"`) and the same columns. Left
#'       out when `extrapolate = NULL`.
#'     \item `wall_clock`: the total run time in seconds, from start to end
#'       of the run (one value per run for a combined result).
#'   }
#'
#' @export
#'
#' @examples
#' cost_summary(example_sim)
#' cost_summary(example_sim, group_by = c("model", "example"), extrapolate = NULL)
#'
cost_summary <- function(sim_result,
                         group_by = "model",
                         extrapolate = c(2, 5, 10)) {
  checkmate::assertClass(sim_result, "sim_result")
  group_by <- ._resolve_item_alias(group_by, sim_result)
  checkmate::assertCharacter(group_by, min.len = 1, unique = TRUE)
  if (!is.null(extrapolate)) {
    checkmate::assertNumeric(extrapolate, lower = 0, any.missing = FALSE)
  }
  data <- sim_result[["data"]]
  ._check_columns(group_by, data, "group_by")

  # One row per group, labeled "level / level", then the Total row
  groups <- unique(data[, group_by, drop = FALSE])
  labels <- do.call(paste, c(lapply(groups, as.character), sep = " / "))
  group_rows <- lapply(seq_len(nrow(groups)), function(i) {
    ._cost_row(labels[i], data[._group_mask(data, group_by, groups[i, ]), , drop = FALSE])
  })
  total_row <- ._cost_row("Total", data)

  result <- list(summary = do.call(rbind, c(group_rows, list(total_row))))
  if (!is.null(extrapolate)) {
    result$extrapolation <- ._extrapolate_costs(total_row, extrapolate,
                                                ._projected_cost(data))
  }
  result$wall_clock <- sim_result[["metadata"]]$total_seconds
  class(result) <- "cost_summary"
  result
}

#' Rows of the data that belong to one group
#'
#' The mask has no `NA`: a group whose key is `NA` matches the rows with
#' `NA` in that column, and rows with `NA` never match a group with a
#' value. (Comparing with `==` would give `NA`, and subsetting with an `NA`
#' in the mask adds rows of `NA`, so the counts per group would no longer
#' add up to the total.)
#'
#' @param data Result data.
#' @param group_by Grouping columns.
#' @param group One row of the distinct `group_by` values.
#'
#' @return Logical vector, one value per row of `data`.
#'
#' @noRd
._group_mask <- function(data, group_by, group) {
  matches <- mapply(function(col, val) {
    x <- data[[col]]
    if (is.na(val)) is.na(x) else !is.na(x) & (x == val)
  }, group_by, group, SIMPLIFY = FALSE)
  Reduce(`&`, matches)
}

#' One row of the cost table
#'
#' Calls, tokens, cost, energy and duration of a set of calls. Sums and
#' means are `NA` when every value is missing (e.g. a provider that reports
#' no cost), not zero.
#'
#' @param label Name of the row, e.g. a group or `"Total"`.
#' @param rows The calls (rows of the result data).
#'
#' @return One-row data frame.
#'
#' @noRd
._cost_row <- function(label, rows) {
  sum_or_na <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  mean_or_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  seconds <- function(ms) if (is.na(ms)) NA_real_ else ms / 1000
  data.frame(
    group = label,
    n = nrow(rows),
    n_with_cost = sum(!is.na(rows$cost_usd)),
    total_tokens_in = sum_or_na(rows$tokens_in),
    total_tokens_out = sum_or_na(rows$tokens_out),
    total_cost_usd = sum_or_na(rows$cost_usd),
    mean_cost_usd = mean_or_na(rows$cost_usd),
    total_energy_kwh = sum_or_na(._energy_values(rows)),
    total_duration_s = seconds(sum_or_na(rows$duration_ms)),
    mean_duration_s = seconds(mean_or_na(rows$duration_ms)),
    stringsAsFactors = FALSE
  )
}

#' Costs of a run that is a multiple of the given one
#'
#' Scales the Total row by each factor; the cost is `cost_base` (see
#' `._projected_cost()`) times the factor. Means stay as they are.
#'
#' @param total_row The Total row from `._cost_row()`.
#' @param factors Multiples, e.g. `c(2, 5, 10)`.
#' @param cost_base Projected cost of a run of the given size.
#'
#' @return Data frame with one row per factor, named e.g. `"2x"`.
#'
#' @noRd
._extrapolate_costs <- function(total_row, factors, cost_base = total_row$mean_cost_usd * total_row$n) {
  rows <- lapply(factors, function(fac) {
    scaled <- function(x) if (!is.na(x)) x * fac else NA_real_
    data.frame(
      group = paste0(fac, "x"),
      n = total_row$n * fac,
      n_with_cost = scaled(total_row$n_with_cost),
      total_tokens_in = scaled(total_row$total_tokens_in),
      total_tokens_out = scaled(total_row$total_tokens_out),
      total_cost_usd = scaled(cost_base),
      mean_cost_usd = total_row$mean_cost_usd,
      total_energy_kwh = scaled(total_row$total_energy_kwh),
      total_duration_s = scaled(total_row$total_duration_s),
      mean_duration_s = total_row$mean_duration_s,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Format costs or energy for the tables
#'
#' Four decimals, as long as that shows the value: amounts below 0.001
#' (e.g. the cost of one call of a cheap model, about 0.00002 USD) are
#' given with three significant digits instead of as `0.0000`.
#'
#' @param x Numeric vector.
#' @param prefix,suffix Text put before or after each value, e.g. `"$"`.
#'
#' @return Character vector; `"NA"` for missing values.
#'
#' @noRd
._fmt_amount <- function(x, prefix = "", suffix = "") {
  vapply(x, function(v) {
    if (is.na(v)) return("NA")
    num <- if (v == 0 || abs(v) >= 0.001) sprintf("%.4f", v) else
      format(signif(v, 3), scientific = FALSE, trim = TRUE)
    paste0(prefix, num, suffix)
  }, character(1), USE.NAMES = FALSE)
}

#' Cost of a run of the given size, with missing costs filled in per model
#'
#' Per model, the mean cost of its calls with a cost times its number of
#' calls: calls without a reported cost count as the model's average call.
#' Models without any cost (e.g. local models, which are free) add nothing.
#'
#' @param data Result data with `model` and `cost_usd`.
#'
#' @return Numeric scalar; `NA` if no call has a cost.
#'
#' @noRd
._projected_cost <- function(data) {
  if (!"cost_usd" %in% names(data) || all(is.na(data$cost_usd))) return(NA_real_)
  model <- if ("model" %in% names(data)) as.character(data$model) else rep("all", nrow(data))
  per_model <- vapply(split(data$cost_usd, model), function(cost) {
    if (all(is.na(cost))) 0 else mean(cost, na.rm = TRUE) * length(cost)
  }, numeric(1))
  sum(per_model)
}

#' Render a data frame as an aligned fixed-width text table
#'
#' The first column is treated as a label column: its display width is
#' clamped to `[min_label_width, max_label_width]`, and values longer than
#' `max_label_width` are truncated with a trailing `...`. All other
#' columns are sized to their widest entry (header or value) and
#' right-aligned; the label column is left-aligned.
#'
#' @param x A data frame whose first column holds the row labels.
#' @param header Character vector of column headers (defaults to `names(x)`).
#' @param min_label_width Minimum display width of the label column.
#' @param max_label_width Maximum display width of the label column (longer
#'   values are truncated with an ellipsis).
#'
#' @return Character vector of table lines: header, separator, one line per
#'   row, separator.
#'
#' @noRd
._render_table <- function(x, header = NULL,
                           min_label_width = 20, max_label_width = 30) {
  x <- as.data.frame(x, stringsAsFactors = FALSE)
  if (ncol(x) < 1) stop("._render_table() requires at least one column", call. = FALSE)
  if (is.null(header)) header <- names(x)
  if (length(header) != ncol(x)) {
    stop("header length must match the number of columns", call. = FALSE)
  }

  # Truncate row labels so they fit the cap (the "..." counts toward it;
  # ASCII, so the table stays aligned outside UTF-8 locales)
  lab <- as.character(x[[1]])
  lab[is.na(lab)] <- "NA"
  long <- nchar(lab) > max_label_width
  if (any(long)) {
    lab[long] <- paste0(substr(lab[long], 1, max_label_width - 3), "...")
  }

  widths <- pmax(nchar(header),
                 vapply(x, function(col) max(nchar(as.character(col), keepNA = FALSE), 0L), 0L))
  widths[1] <- pmin(pmax(widths[1], min_label_width), max_label_width)

  pad <- function(v, w, left) {
    v <- as.character(v)
    v[is.na(v)] <- "NA"
    if (left) formatC(v, width = w, flag = "-") else formatC(v, width = w)
  }

  rest <- seq_len(ncol(x))[-1]
  fmt_row <- function(vals) {
    line <- pad(vals[[1]], widths[1], TRUE)
    if (length(rest)) {
      line <- paste0(line, "  ",
                     paste(vapply(rest, function(j) pad(vals[[j]], widths[j], FALSE),
                               character(1)),
                           collapse = "  "))
    }
    paste0("  ", line)
  }

  header_vals <- as.list(as.character(header))
  body <- lapply(seq_len(nrow(x)), function(i) {
    vals <- as.list(x[i, , drop = FALSE])
    vals[[1]] <- lab[i]
    fmt_row(vals)
  })

  total_width <- 2L + sum(widths) + 2L * (ncol(x) - 1L)
  sep_line <- strrep("-", total_width)
  c(fmt_row(header_vals), sep_line, unlist(body, use.names = FALSE), sep_line)
}

#' Print a cost summary
#'
#' Prints the tables made by [cost_summary()]: usage per group and in total,
#' the extrapolation table (if any), and the total run time. Costs are shown
#' in US dollars, energy in kilowatt hours (`kWh`) and durations in seconds.
#' Missing values are shown as `NA`. Group names longer than 30 characters
#' are shortened.
#'
#' @param x A `cost_summary` object from [cost_summary()].
#' @param ... Not used.
#'
#' @return `x`, unchanged and invisibly.
#'
#' @examples
#' cs <- cost_summary(example_sim, extrapolate = NULL)
#' print(cs)
#'
#' @export
print.cost_summary <- function(x, ...) {
  # Counts with a comma between thousands, e.g. 38,400
  fmt_count <- function(v) {
    ifelse(is.na(v), "NA", formatC(v, format = "f", digits = 0, big.mark = ","))
  }

  header <- c("group", "n_calls", "n_with_cost", "tokens_in", "tokens_out",
              "total_cost", "mean_cost", "total_energy",
              "total_dur", "mean_dur")

  display_df <- function(df, label_col) {
    data.frame(
      label = as.character(df[[label_col]]),
      n_calls = fmt_count(df$n),
      n_with_cost = fmt_count(df$n_with_cost),
      tokens_in = fmt_count(df$total_tokens_in),
      tokens_out = fmt_count(df$total_tokens_out),
      total_cost = ._fmt_amount(df$total_cost_usd, prefix = "$"),
      mean_cost = ._fmt_amount(df$mean_cost_usd, prefix = "$"),
      total_energy = ._fmt_amount(df$total_energy_kwh, suffix = "kWh"),
      total_dur = ifelse(is.na(df$total_duration_s), "NA", sprintf("%.1fs", df$total_duration_s)),
      mean_dur = ifelse(is.na(df$mean_duration_s), "NA", sprintf("%.1fs", df$mean_duration_s)),
      stringsAsFactors = FALSE
    )
  }

  cat("Cost summary\n")
  cat(._render_table(display_df(x$summary, "group"), header), sep = "\n")
  cat("\n")

  if (!is.null(x$extrapolation)) {
    cat("Extrapolated costs (Total x factor)\n")
    extr_header <- header
    extr_header[1] <- "factor"
    cat(._render_table(display_df(x$extrapolation, "group"), extr_header), sep = "\n")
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
