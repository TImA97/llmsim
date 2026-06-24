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
