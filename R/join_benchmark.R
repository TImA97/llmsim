#' Join Simulation Results with Benchmark Data
#'
#' Matches rows of a benchmark data frame against the items stored in a
#' `sim_result` object, returning the simulation data with benchmark
#' columns appended. The join is performed on the item text;
#' the user specifies which column of the benchmark data corresponds
#' to the item text.
#'
#' @param sim_result A `sim_result` object.
#' @param benchmark A data frame containing benchmark / reference data.
#'   Must contain a column matching `key_col` whose values correspond
#'   to the item text from the simulation.
#' @param key_col Character scalar naming the column in `benchmark` that
#'   holds the item identifier for joining (e.g. the text column that
#'   matches the `items` vector used in the simulation).
#' @param add_cols Character vector of column names to include from the
#'   benchmark data. If `NULL` (default), all columns except `key_col`
#'   are added. Use this to exclude large / irrelevant columns.
#' @param drop_unmatched Logical. If `TRUE` (default), drop simulation
#'   rows that have no matching benchmark row (inner-join behavior).
#'   If `FALSE`, keep all simulation rows and fill benchmark columns
#'   with `NA` for unmatched items (left-join behavior).
#'
#' @return A `sim_result` object (same class as the input) with the
#'   joined data in the `\code{data}` slot. When `drop_unmatched = TRUE`,
#'   rows where the benchmark key does not match are dropped. When
#'   `drop_unmatched = FALSE`, all simulation rows are kept and
#'   benchmark columns are `NA` for unmatched items. The
#'   `\code{metadata}` gains a single `\code{benchmark_cols}` entry
#'   listing which columns originated from the benchmark data frame.
#'   Duplicate column names (other than the join key) are suffixed
#'   with `".bench"` to disambiguate.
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
#'   bench <- data.frame(
#'     fruit = c("Apple", "Banana"),
#'     gold_rating = c(4.2, 3.1),
#'     category = c("tropical", "tropical"),
#'     stringsAsFactors = FALSE
#'   )
#'
#'   joined <- join_benchmark(res, bench, key_col = "fruit")
#' }
join_benchmark <- function(sim_result, benchmark, key_col, add_cols = NULL,
                           drop_unmatched = TRUE) {
  checkmate::assertClass(sim_result, "sim_result")
  checkmate::assertDataFrame(benchmark)
  checkmate::assertCharacter(key_col, len = 1, any.missing = FALSE)
  checkmate::assertLogical(drop_unmatched, len = 1, any.missing = FALSE)

  if (!key_col %in% names(benchmark)) {
    stop("key_col '", key_col, "' not found in benchmark data.")
  }

  # Determine which benchmark columns to carry through
  if (is.null(add_cols)) {
    add_cols <- setdiff(names(benchmark), key_col)
  } else {
    checkmate::assertCharacter(add_cols, min.len = 1, any.missing = FALSE)
    missing_cols <- setdiff(add_cols, names(benchmark))
    if (length(missing_cols) > 0) {
      stop("add_cols columns not found in benchmark: ",
           paste(missing_cols, collapse = ", "))
    }
    if (key_col %in% add_cols) {
      warning("key_col '", key_col, "' found in add_cols and will be ignored.")
      add_cols <- setdiff(add_cols, key_col)
    }
  }

  # Select relevant benchmark columns
  bench <- benchmark[, c(key_col, add_cols), drop = FALSE]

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

  # Detect and rename benchmark columns that clash with simulation columns.
  # key_col is excluded because it is consumed by the join and never lands in
  # the result; item_text is excluded because it is a transient helper column.
  result_cols    <- names(data)
  bench_payload  <- setdiff(names(bench), key_col)   # cols that will land in result
  dup_cols       <- intersect(bench_payload, c(result_cols, "item_text"))
  rename_map     <- character(0)

  if (length(dup_cols) > 0) {
    rename_map <- setNames(paste0(dup_cols, ".bench"), dup_cols)
    colnames(bench)[colnames(bench) %in% dup_cols] <-
      rename_map[colnames(bench)[colnames(bench) %in% dup_cols]]
  }

  # Step 1: attach item_text to the simulation data
  with_text <- dplyr::left_join(data, item_lookup, by = "item_id")

  # Step 2: join benchmark on item_text == key_col
  join_spec <- dplyr::join_by(item_text == !!rlang::sym(key_col))
  if (drop_unmatched) {
    joined <- dplyr::inner_join(with_text, bench, by = join_spec)
  } else {
    joined <- dplyr::left_join(with_text, bench, by = join_spec)
  }

  # Drop the transient helper column
  joined$item_text <- NULL

  # Benchmark columns now present in the result (post-rename, key excluded)
  bench_join_cols <- setdiff(names(bench), key_col)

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
  sim_result$metadata$benchmark_cols          <- bench_join_cols
  sim_result$metadata$benchmark_col_renames   <- rename_df

  sim_result
}
