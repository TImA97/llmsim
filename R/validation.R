#' Check whether ellmer_params is a per-model list
#'
#' Per-model params are a named list whose values are themselves lists
#' (one sub-list per model). Global params are a flat list of scalar/vector
#' key-value pairs. This helper distinguishes the two.
#'
#' @param ellmer_params A list (or `NULL`).
#'
#' @return `TRUE` if the list looks like per-model params, `FALSE` otherwise.
#'
#' @keywords internal
._is_per_model_params <- function(ellmer_params) {
  if (is.null(ellmer_params)) return(FALSE)
  has_names <- !is.null(names(ellmer_params)) && all(nzchar(names(ellmer_params)))
  values_are_lists <- any(vapply(ellmer_params, is.list, logical(1)))
  has_names && values_are_lists
}

#' Validate inputs to llm_simulation()
#'
#' Performs type checking, reserved-key clash detection, placeholder
#' coverage validation, and ellmer_params checking before the simulation
#' loop starts. Parameters are extracted from the sim_design object by
#' [llm_simulation()] and passed individually. Note: the prompt template
#' is already resolved by the caller; this function receives the plain-text
#' template string.
#'
#' @param template A resolved prompt template (character scalar).
#' @param items,factors,models,provider,host_url,system_prompt,
#'   n_iter,temperature,response_schema,seeds,ellmer_params See [llm_simulation()].
#'
#' @return `invisible(NULL)` on success; raises an error on invalid input.
#'
#' @keywords internal
._validate_simulation_inputs <- function(template,
                                         items,
                                         factors,
                                         models,
                                         provider,
                                         host_url,
                                         system_prompt,
                                         n_iter,
                                         temperature,
                                         response_schema = NULL,
                                         seeds = NULL,
                                         ellmer_params = NULL,
                                         delay = 0) {
  # --- type / value checks ---
  checkmate::assertCharacter(template, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(items, min.len = 1, any.missing = FALSE)
  checkmate::assertList(factors, min.len = 0, names = "named")
  checkmate::assertCharacter(models, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(provider, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(host_url, len = 1, any.missing = FALSE)
  checkmate::assertCharacter(system_prompt, min.len = 1, any.missing = FALSE)
  checkmate::assertInt(n_iter, lower = 1)
  checkmate::assertNumeric(temperature, len = 1, lower = 0, upper = 2, any.missing = FALSE)
  checkmate::assertNumeric(delay, len = 1, lower = 0, any.missing = FALSE)

  # response_schema: NULL or ellmer type_object
  if (!is.null(response_schema) && !inherits(response_schema, "ellmer::TypeObject")) {
    stop("response_schema must be NULL or an ellmer type_object.", call. = FALSE)
  }

  # seeds: NULL or numeric vector
  if (!is.null(seeds)) {
    checkmate::assertNumeric(seeds, any.missing = FALSE)
  }

  # Reserved keys that are automatically provided by the simulation framework
  reserved <- c("item", "model", "system_prompt", "temperature")

  # Factor names must not clash with reserved keys
  clashes <- intersect(names(factors), reserved)
  if (length(clashes) > 0) {
    stop("Factor names conflict with reserved keys: ",
         paste(clashes, collapse = ", "), call. = FALSE)
  }

  # Every placeholder in the prompt must be reserved or defined in factors
  placeholders <- ._extract_placeholders(template)
  unknown <- setdiff(placeholders, c(reserved, names(factors)))
  if (length(unknown) > 0) {
    stop("Prompt contains placeholders not defined in factors: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }

  # Validate ellmer_params
  if (!is.null(ellmer_params)) {
    if (!is.list(ellmer_params)) {
      stop("ellmer_params must be NULL, a named list, or an unnamed list.", call. = FALSE)
    }
    if (length(ellmer_params) > 0) {
      if (._is_per_model_params(ellmer_params)) {
        unknown <- setdiff(names(ellmer_params), models)
        if (length(unknown) > 0) {
          stop("ellmer_params contains unknown model name(s): ",
               paste(unknown, collapse = ", "), call. = FALSE)
        }
      }
      has_temp_or_seed <- any(c("temperature", "seed") %in% names(ellmer_params))
      if (._is_per_model_params(ellmer_params)) {
        has_temp_or_seed <- has_temp_or_seed || any(vapply(
          ellmer_params, function(pl) any(c("temperature", "seed") %in% names(pl)),
          logical(1)
        ))
      }
      if (has_temp_or_seed) {
        message("Note: ellmer_params contains 'temperature' or 'seed' which will be ",
                "overridden by the condition grid and per-call seed generation.")
      }
    }
  }

  invisible(NULL)
}

#' Validate an LLM response
#'
#' Checks that a parsed response is not `NULL` (i.e., the LLM call
#' succeeded and `chat_structured` returned a result). Schema-level
#' validation is handled by `chat_structured` itself; this function
#' only checks for a non-`NULL` return.
#'
#' @param value The value returned by the LLM after parsing.
#'
#' @return A logical value: `TRUE` if the response is non-`NULL`,
#'   `FALSE` otherwise.
#'
#' @keywords internal
._validate_response <- function(value) {
  !is.null(value)
}

#' Extract all schema-defined fields from a parsed LLM response
#'
#' Converts the parsed response (list or data frame) into a one-row
#' data frame with one column per field in the schema. If the response
#' is NULL or invalid, returns a one-row data frame with all-NA values.
#'
#' @param parsed The parsed response from `chat_structured`.
#'
#' @return A one-row data frame with column names matching the schema fields.
#'
#' @keywords internal
._extract_schema_fields <- function(parsed, response_schema = NULL) {
  if (is.null(parsed)) {
    if (!is.null(response_schema)) {
      field_names <- names(response_schema@properties)
      fields <- matrix(NA, nrow = 1, ncol = length(field_names))
      colnames(fields) <- field_names
      return(as.data.frame(fields, stringsAsFactors = FALSE))
    }
    return(data.frame(stringsAsFactors = FALSE))
  }

  # chat_structured with type_object returns a list or one-row data.frame
  if (is.data.frame(parsed)) {
    one_row <- parsed[1, , drop = FALSE]
    if (nrow(parsed) > 1) {
      warning("LLM output consists of more than one row in a data frame - only the first row is used")
    }
  } else if (is.list(parsed)) {
    one_row <- as.data.frame(as.list(parsed), stringsAsFactors = FALSE)
  } else {
    # Scalar fallback
    one_row <- data.frame(response = as.character(parsed), stringsAsFactors = FALSE)
  }

  # Ensure all columns are simple vectors (flatten any list-columns)
  for (col in names(one_row)) {
    val <- one_row[[col]]
    if (is.list(val)) {
      one_row[[col]] <- sapply(val, function(x) {
        if (is.data.frame(x)) paste(unlist(x), collapse = "; ")
        else as.character(x)
      })
    }
  }

  as.data.frame(one_row, stringsAsFactors = FALSE)
}
