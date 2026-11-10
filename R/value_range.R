# ------------------------------------------------------------------
# Value-range checking for numeric schema fields
# ------------------------------------------------------------------

# Fixed wording of the range-rejection messages. The message builder
# (._range_problem_text) and the report detectors (._out_of_range_rows)
# both use these phrases, so the wording lives in one place.
._value_range_phrases <- c(
  outside = "is outside the value range",
  below   = "is below the minimum",
  above   = "is above the maximum"
)

#' Format a number for a value-range message
#'
#' @param x Numeric scalar.
#'
#' @return Character scalar without scientific notation or padding.
#'
#' @keywords internal
._fmt_value_num <- function(x) {
  format(x, trim = TRUE, scientific = FALSE)
}

#' Check the structure of a value_range argument
#'
#' Rejects anything that is not a named list of `c(minimum, maximum)`
#' pairs: names must be unique and non-empty, each entry must be exactly
#' two numbers (each `NA` or finite, not both `NA`, minimum <= maximum).
#' Entries are converted to plain doubles so `c(1, 9)` and `c(1L, 9L)`
#' describe the same rule.
#'
#' @param value_range A named list, or `NULL`. An empty list (`list()`)
#'   means "no check", like `NULL`.
#'
#' @return The normalized list, or `NULL` if there is nothing to check.
#'
#' @keywords internal
._validate_value_range_structure <- function(value_range) {
  if (is.null(value_range)) return(NULL)
  if (is.list(value_range) && length(value_range) == 0) return(NULL)
  if (!is.list(value_range) ||
      is.null(names(value_range)) || any(!nzchar(names(value_range))) ||
      anyDuplicated(names(value_range))) {
    stop("value_range must be NULL or a named list of ranges, one ",
         "c(minimum, maximum) entry per schema field, e.g. ",
         "list(rating = c(1, 9), confidence = c(0, NA)).", call. = FALSE)
  }
  for (field in names(value_range)) {
    rng <- value_range[[field]]
    # c(NA, NA) is a logical vector; treat it as numeric so the clearer
    # "at least one bound" error below applies.
    if (is.logical(rng) && all(is.na(rng))) rng <- as.numeric(rng)
    if (!is.numeric(rng) || length(rng) != 2 ||
        any(!is.na(rng) & !is.finite(rng))) {
      stop("value_range$`", field, "` must be exactly two numbers, ",
           "c(minimum, maximum); got: ",
           paste(format(rng), collapse = ", "),
           ". Use NA for an open end, e.g. c(0, NA) for 'at least 0'.",
           call. = FALSE)
    }
    if (all(is.na(rng))) {
      stop("value_range$`", field, "` must not be c(NA, NA): at least one ",
           "bound is needed.", call. = FALSE)
    }
    if (!is.na(rng[1]) && !is.na(rng[2]) && rng[1] > rng[2]) {
      stop("value_range$`", field, "`: the minimum (", ._fmt_value_num(rng[1]),
           ") is larger than the maximum (", ._fmt_value_num(rng[2]), ").",
           call. = FALSE)
    }
    value_range[[field]] <- as.numeric(rng)
  }
  value_range
}

#' Validate a value_range against a response schema
#'
#' Every name must be a field of the schema, and the field must be
#' declared with `ellmer::type_integer()` or `ellmer::type_number()`.
#' Text and enum fields are refused with a pointer to `ellmer::type_enum()`,
#' which restricts text answers instead.
#'
#' @param value_range A named list (see [llm_simulation()]), or `NULL`.
#' @param response_schema An ellmer `type_object`.
#'
#' @return The normalized list, or `NULL`. Raises an error on invalid input.
#'
#' @keywords internal
._validate_value_range <- function(value_range, response_schema) {
  value_range <- ._validate_value_range_structure(value_range)
  if (is.null(value_range)) return(NULL)

  if (is.null(response_schema) || !inherits(response_schema, "ellmer::TypeObject")) {
    stop("value_range needs a response_schema built with ellmer::type_object(): ",
         "each entry names a field of the schema.", call. = FALSE)
  }
  props <- response_schema@properties
  unknown <- setdiff(names(value_range), names(props))
  if (length(unknown) > 0) {
    stop("value_range contains unknown field(s): ", paste(unknown, collapse = ", "),
         ". The response_schema defines: ", paste(names(props), collapse = ", "), ".",
         call. = FALSE)
  }
  for (field in names(value_range)) {
    ._check_value_range_field_type(field, props[[field]])
  }
  value_range
}

#' Check that a schema field is numeric enough for a value_range entry
#'
#' @param field Field name (used in the error message).
#' @param type The ellmer type declared for the field.
#' @param context Optional character scalar naming the run (for combined
#'   results).
#'
#' @return `invisible(NULL)`; raises an error for non-numeric fields.
#'
#' @keywords internal
._check_value_range_field_type <- function(field, type, context = NULL) {
  rtype <- ._schema_r_type(type)
  if (rtype %in% c("integer", "double")) return(invisible(NULL))
  where <- if (is.null(context)) "" else paste0(" (", context, ")")
  if (rtype == "character") {
    stop("value_range entry '", field, "' names a text field", where, ". ",
         "Use ellmer::type_enum() to restrict text answers; value_range only ",
         "checks numeric fields declared with type_integer() or type_number().",
         call. = FALSE)
  }
  stop("value_range entry '", field, "' names a field", where, " that is not ",
       "a number. value_range only checks fields declared with ",
       "ellmer::type_integer() or ellmer::type_number().", call. = FALSE)
}

#' Build the problem text for one out-of-range value
#'
#' @param field Schema field name.
#' @param value The rejected value.
#' @param range `c(minimum, maximum)` with `NA` for an open end.
#'
#' @return A character scalar, e.g.
#'   `Field 'rating': 12 is outside the value range 1 to 9`.
#'
#' @keywords internal
._range_problem_text <- function(field, value, range) {
  tail <- if (!is.na(range[1]) && !is.na(range[2])) {
    paste(._value_range_phrases[["outside"]],
          ._fmt_value_num(range[1]), "to", ._fmt_value_num(range[2]))
  } else if (!is.na(range[1])) {
    paste(._value_range_phrases[["below"]], ._fmt_value_num(range[1]))
  } else {
    paste(._value_range_phrases[["above"]], ._fmt_value_num(range[2]))
  }
  sprintf("Field '%s': %s %s", field, ._fmt_value_num(value), tail)
}

#' Which values of a column lie outside a range
#'
#' Bounds are inclusive; `NA` bounds are open ends and never reject.
#' `NA` values are not out of range (they are already missing).
#'
#' @param x A vector of values.
#' @param range `c(minimum, maximum)`.
#'
#' @return Logical vector, `TRUE` for out-of-range values.
#'
#' @keywords internal
._value_out_of_range <- function(x, range) {
  val <- suppressWarnings(as.numeric(x))
  out <- (val < range[1]) | (val > range[2])
  out[is.na(x) | is.na(out)] <- FALSE
  out
}

#' Reject out-of-range fields of one extracted result row
#'
#' Runs right after [._extract_schema_fields()]: every non-`NA` field
#' value outside its declared range becomes `NA` and gets a problem text
#' in the style of the type/enum problems, so the caller can append it to
#' `failure_reason` (which also keeps `failure_response`).
#'
#' @param schema_fields The one-row data frame from [._extract_schema_fields()].
#' @param value_range The normalized named list from [._validate_value_range()].
#'
#' @return A list with `fields` (the checked data frame) and `problems`
#'   (character vector, possibly empty).
#'
#' @keywords internal
._check_value_range <- function(schema_fields, value_range) {
  problems <- character(0)
  for (field in names(value_range)) {
    if (!(field %in% names(schema_fields))) next
    val <- schema_fields[[field]]
    if (length(val) != 1 || is.na(val)) next
    if (._value_out_of_range(val, value_range[[field]])) {
      problems <- c(problems, ._range_problem_text(field, val, value_range[[field]]))
      schema_fields[[field]][1] <- NA
    }
  }
  list(fields = schema_fields, problems = problems)
}

#' Which result rows had a value rejected by a value range
#'
#' Matches the package's own `failure_reason` wording (see
#' `._value_range_phrases` and [._range_problem_text()]), so rows rejected
#' during a run and rows rejected later by [apply_value_range()] are both
#' found. Only the full pattern `Field '<name>': <value> <phrase>` counts,
#' so error messages from a provider that happen to contain a phrase such
#' as "is above the maximum" are not mistaken for rejected values.
#'
#' @param data The `data` element of a `sim_result`.
#'
#' @return Logical vector with one value per row.
#'
#' @keywords internal
._out_of_range_rows <- function(data) {
  fr <- data[["failure_reason"]]
  if (is.null(fr)) return(rep(FALSE, nrow(data)))
  pattern <- paste0("Field '[^']*': [^ ;]+ (",
                    paste(._value_range_phrases, collapse = "|"), ")")
  grepl(pattern, as.character(fr))
}

#' Combine two value ranges into the rule that is in force after both
#'
#' Each check only rejects values, so after two checks a value is valid
#' only if it lies in both ranges: the higher minimum and the lower
#' maximum apply. Fields checked by only one of the two keep their range.
#'
#' @param old,new Named lists of `c(minimum, maximum)` ranges, or `NULL`.
#'
#' @return The combined named list, or `NULL` if both are `NULL`.
#'
#' @keywords internal
._merge_value_ranges <- function(old, new) {
  if (length(old) == 0) return(new)
  if (length(new) == 0) return(old)
  out <- old
  for (field in names(new)) {
    if (is.null(out[[field]])) {
      out[[field]] <- new[[field]]
      next
    }
    lo <- c(out[[field]][1], new[[field]][1])
    hi <- c(out[[field]][2], new[[field]][2])
    out[[field]] <- c(if (all(is.na(lo))) NA_real_ else max(lo, na.rm = TRUE),
                      if (all(is.na(hi))) NA_real_ else min(hi, na.rm = TRUE))
  }
  out
}

#' Prepare a value range for config.json
#'
#' `jsonlite` writes a numeric `NA` as the string `"NA"`; an open end is
#' written as `null` instead, e.g. `{"confidence": [0, null]}`.
#'
#' @param value_range A named list of ranges, or `NULL`.
#'
#' @return A list that `jsonlite::write_json()` turns into the form above.
#'
#' @keywords internal
._value_range_json <- function(value_range) {
  lapply(value_range, function(r) lapply(r, function(v) if (is.na(v)) NA else v))
}

#' Re-check the value range of an existing result
#'
#' Applies a `value_range` (same syntax as in [llm_simulation()]) to a
#' result you already have. Out-of-range values become `NA` and the reason
#' is appended to `failure_reason`, exactly as if the range had been set
#' during the run. Use this when you decided on a range after the run, or
#' want a stricter one than the run used.
#'
#' **Only stricter, never more lenient.** A value that is already `NA`
#' (no answer, an answer that did not fit the schema, or a value rejected
#' by the run's own `value_range`) stays `NA`: a wider range cannot bring
#' a rejected value back. The rejected value itself is in `failure_reason`.
#'
#' **`failure_response` is not touched.** The model's answer is no longer
#' available after the run, so values rejected by this function keep
#' `failure_response` as it is (usually `NA`); only `failure_reason` records
#' what the value was.
#'
#' **What is recorded.** `result$metadata$value_range` holds the rule that
#' is in force after all checks: the range set during the run combined
#' with every range applied afterwards (the higher minimum and the lower
#' maximum count). For a combined result (from [combine_simulations()] or
#' [extend_simulation()]) it is a list with one such rule per run, and
#' each entry is checked in every run whose schema has that field.
#' [extend_simulation()] uses this rule for the new calls, so a range
#' applied here also applies to calls added later.
#'
#' @param sim_result The result to check: a `sim_result` object from
#'   [llm_simulation()], [extend_simulation()] or [combine_simulations()].
#' @param value_range Named list of ranges, one `c(minimum, maximum)`
#'   entry per schema field to check; bounds inclusive, `NA` leaves an
#'   end open (see `value_range` in [llm_simulation()]).
#'
#' @return A copy of `sim_result` with the out-of-range values set to `NA`
#'   and the reasons appended to `failure_reason`. The object you pass in
#'   is not changed, so assign the return value
#'   (`res <- apply_value_range(res, list(rating = c(1, 9)))`).
#'
#' @examples
#' # The example run used c(1, 9); reject the scale ends as well
#' res <- apply_value_range(example_sim, list(rating = c(2, 8)))
#' missingness_report(res, group_by = "model")
#' res$metadata$value_range
#'
#' @seealso The `value_range` argument of [llm_simulation()] to check
#'   during the run; [missingness_report()] for the `n_out_of_range` column.
#' @export
apply_value_range <- function(sim_result, value_range) {
  checkmate::assertClass(sim_result, "sim_result")
  value_range <- ._validate_value_range_structure(value_range)
  if (is.null(value_range)) {
    stop("apply_value_range() needs a value_range, e.g. ",
         "list(rating = c(1, 9)).", call. = FALSE)
  }

  data <- sim_result[["data"]]
  call_args <- sim_result[["metadata"]][["call_args"]]
  if (is.null(call_args)) {
    stop("apply_value_range() needs the response_schema stored in the result ",
         "metadata, but none is stored.", call. = FALSE)
  }

  # One argument list per simulated run (a combined result stores a list
  # of argument lists; a call object is recognised by its prompt key).
  single <- is.list(call_args) && "prompt" %in% names(call_args)
  runs <- if (single) list(call_args) else call_args
  schemas <- lapply(runs, function(run) {
    if (is.list(run)) run[["response_schema"]] else NULL
  })
  known_fields <- unique(unlist(lapply(schemas, function(s) {
    if (inherits(s, "ellmer::TypeObject")) names(s@properties) else character()
  })))

  unknown <- setdiff(names(value_range), known_fields)
  if (length(unknown) > 0) {
    stop("value_range contains unknown field(s): ", paste(unknown, collapse = ", "),
         ". The stored response schema(s) define: ",
         paste(known_fields, collapse = ", "), ".", call. = FALSE)
  }

  for (field in names(value_range)) {
    for (i in seq_along(schemas)) {
      s <- schemas[[i]]
      if (inherits(s, "ellmer::TypeObject") && field %in% names(s@properties)) {
        ctx <- if (length(schemas) > 1) paste0("run ", i) else NULL
        ._check_value_range_field_type(field, s@properties[[field]], context = ctx)
      }
    }
    if (field %in% names(data) && !is.numeric(data[[field]])) {
      stop("Column '", field, "' is not a numeric column in this result; ",
           "apply_value_range() can only check fields declared with ",
           "ellmer::type_integer() or ellmer::type_number().", call. = FALSE)
    }
  }

  has_fr <- "failure_reason" %in% names(data)
  fr <- if (has_fr) as.character(data[["failure_reason"]]) else rep(NA_character_, nrow(data))
  n_rejected <- 0L

  # All runs are checked with the same ranges; a run without the field has
  # NA in that column (see combine_simulations()) and is not affected.
  for (field in names(value_range)) {
    if (!(field %in% names(data))) next
    bad <- which(._value_out_of_range(data[[field]], value_range[[field]]))
    if (length(bad) == 0) next
    texts <- vapply(bad,
                    function(r) ._range_problem_text(field, data[[field]][r],
                                                     value_range[[field]]),
                    character(1))
    data[[field]][bad] <- NA
    fr[bad] <- ifelse(is.na(fr[bad]), texts, paste(fr[bad], texts, sep = "; "))
    n_rejected <- n_rejected + length(bad)
  }

  if (n_rejected > 0) {
    data[["failure_reason"]] <- fr
    message("apply_value_range(): ", n_rejected,
            if (n_rejected == 1) " value is" else " values are",
            " outside the value range; set to NA, with the original value ",
            "recorded in failure_reason.")
  }

  sim_result[["data"]] <- data
  # Record the rule now in force, per run for a combined result; each run
  # only gets the entries for fields its schema has.
  recorded <- ._value_range_by_run(sim_result[["metadata"]], length(runs))
  for (i in seq_along(runs)) {
    s <- schemas[[i]]
    fields <- if (inherits(s, "ellmer::TypeObject")) {
      intersect(names(value_range), names(s@properties))
    } else {
      character()
    }
    if (length(fields) > 0) {
      recorded[i] <- list(._merge_value_ranges(recorded[[i]], value_range[fields]))
    }
  }
  sim_result[["metadata"]][["value_range"]] <- if (single) recorded[[1]] else recorded
  sim_result
}

#' The recorded value-range rule of each run of a result
#'
#' `metadata$value_range` is a named list of ranges for a single run, and
#' a list with one entry (a named list or `NULL`) per run for a combined
#' result.
#'
#' @param metadata The `metadata` element of a `sim_result`.
#' @param n_runs Number of runs stored in the result.
#'
#' @return A list of length `n_runs`; each entry is a named list of ranges
#'   or `NULL`.
#'
#' @keywords internal
._value_range_by_run <- function(metadata, n_runs) {
  vr <- metadata[["value_range"]]
  if (is.null(vr)) return(vector("list", n_runs))
  if (!is.null(names(vr))) return(c(list(vr), vector("list", n_runs - 1L)))
  if (length(vr) != n_runs) {
    stop("metadata$value_range holds ", length(vr), " entries for ", n_runs,
         " runs.", call. = FALSE)
  }
  vr
}

#' The value range recorded for one column of a result
#'
#' Collects the ranges recorded in `metadata$value_range` for `col` over
#' all runs whose response schema has the field. A combined result gets
#' the widest range (lowest minimum, highest maximum). A bound is `NA` if
#' a run has no range for the field or leaves that end open, because the
#' values of that run are then not limited on that side.
#'
#' @param sim_result A `sim_result` object.
#' @param col Name of a schema field.
#'
#' @return A list with `range` (`c(minimum, maximum)`, `NA` for no bound)
#'   and `integer` (`TRUE` if every run declares the field with
#'   `ellmer::type_integer()`).
#'
#' @keywords internal
._recorded_value_range <- function(sim_result, col) {
  none <- list(range = c(NA_real_, NA_real_), integer = FALSE)
  call_args <- sim_result[["metadata"]][["call_args"]]
  if (is.null(call_args)) return(none)
  single <- is.list(call_args) && "prompt" %in% names(call_args)
  runs <- if (single) list(call_args) else call_args
  ranges <- tryCatch(._value_range_by_run(sim_result[["metadata"]], length(runs)),
                     error = function(e) NULL)
  if (is.null(ranges)) return(none)

  lows <- highs <- numeric()
  is_int <- logical()
  for (i in seq_along(runs)) {
    s <- if (is.list(runs[[i]])) runs[[i]][["response_schema"]] else NULL
    if (!inherits(s, "ellmer::TypeObject") || !col %in% names(s@properties)) next
    is_int <- c(is_int, identical(._schema_r_type(s@properties[[col]]), "integer"))
    r <- ranges[[i]][[col]]
    if (is.null(r)) r <- c(NA_real_, NA_real_)
    lows <- c(lows, r[1])
    highs <- c(highs, r[2])
  }
  if (length(lows) == 0) return(none)
  list(range = c(if (anyNA(lows)) NA_real_ else min(lows),
                 if (anyNA(highs)) NA_real_ else max(highs)),
       integer = all(is_int))
}

#' Text for a value range in a message
#'
#' @param range `c(minimum, maximum)` with `NA` for an open end.
#'
#' @return E.g. `"1 to 9"`, `"at least 0"` or `"at most 100"`.
#'
#' @keywords internal
._range_label <- function(range) {
  if (!is.na(range[1]) && !is.na(range[2])) {
    paste(._fmt_value_num(range[1]), "to", ._fmt_value_num(range[2]))
  } else if (!is.na(range[1])) {
    paste("at least", ._fmt_value_num(range[1]))
  } else {
    paste("at most", ._fmt_value_num(range[2]))
  }
}

#' Point out value-range bounds the model is not told about
#'
#' The range check does not reach the model. A bound that appears neither
#' in the prompt texts nor in the description of its field is probably
#' unknown to the model; a message names such bounds. A number counts as
#' stated if it appears on its own, not as part of a longer number (`9`
#' is found in "1 to 9" and "9.0", not in "19" or "0.9").
#'
#' @param value_range The validated `value_range` (or `NULL`).
#' @param response_schema The `ellmer::type_object()` schema.
#' @param texts Prompt template, factor levels and system prompts.
#'
#' @return `invisible(NULL)`.
#'
#' @keywords internal
._note_unstated_range <- function(value_range, response_schema, texts) {
  if (is.null(value_range)) return(invisible(NULL))
  texts <- as.character(texts)
  missing <- character()
  for (field in names(value_range)) {
    desc <- tryCatch(response_schema@properties[[field]]@description,
                     error = function(e) NULL)
    pool <- paste(c(texts, desc), collapse = "\n")
    for (b in value_range[[field]]) {
      if (is.na(b)) next
      num <- ._fmt_value_num(b)
      pattern <- paste0("(?<![0-9.])", gsub(".", "\\.", num, fixed = TRUE),
                        "(\\.0+)?(?![0-9]|\\.[0-9])")
      if (!grepl(pattern, pool, perl = TRUE)) {
        missing <- c(missing, paste0(field, ": ", num))
      }
    }
  }
  if (length(missing) > 0) {
    message("value_range: ", paste(missing, collapse = ", "),
            if (length(missing) == 1) " does" else " do",
            " not appear in the prompt or the field description. The range ",
            "check does not tell the model about the range, so state it in ",
            "the prompt or in the schema, e.g. type_integer(\"Rating from 1 to 9\").")
  }
  invisible(NULL)
}
