#' Check the response_schema argument before the run starts
#'
#' A schema must be an ellmer `type_object` (or `NULL`, which is replaced
#' by `._default_response_schema()`), define at least one field, and no
#' field name may repeat a built-in result column or a factor name, since
#' every field becomes a result column.
#'
#' @param response_schema The `response_schema` argument of
#'   [llm_simulation()], or `NULL`.
#' @param factors A named list of factor vectors, as in [create_design()].
#'
#' @return `invisible(NULL)` on success; raises an error on invalid input.
#'
#' @noRd
._check_response_schema <- function(response_schema, factors) {
  # response_schema: NULL or ellmer type_object
  if (!is.null(response_schema) && !inherits(response_schema, "ellmer::TypeObject")) {
    stop("response_schema must be NULL or an ellmer type_object.", call. = FALSE)
  }

  # Each schema field becomes a result column, so its name must not repeat
  # a built-in column or a factor column.
  if (!is.null(response_schema) && length(response_schema@properties) == 0) {
    stop("response_schema has no fields; define at least one, e.g. ",
         "type_object(rating = type_integer()).", call. = FALSE)
  }
  if (!is.null(response_schema)) {
    field_names <- names(response_schema@properties)
    clashes <- intersect(field_names, c(._reserved_keys, names(factors)))
    if (length(clashes) > 0) {
      stop("response_schema field name(s) ", paste(clashes, collapse = ", "),
           " clash with built-in result columns or factor names. ",
           "Rename these schema fields.", call. = FALSE)
    }
  }
  invisible(NULL)
}

#' The response schema used when none is supplied
#'
#' `llm_simulation()` defaults to a single whole-number rating and warns
#' about it.
#'
#' @return An ellmer `type_object` with one integer field `rating`.
#'
#' @noRd
._default_response_schema <- function() {
  warning("No response schema specified -- defaulting to a single integer rating")
  ellmer::type_object(
    rating = ellmer::type_integer("Rating")
  )
}

#' Extract schema fields from an LLM response
#'
#' Builds a one-row data frame with one column per field of the response
#' schema, so that every LLM call contributes exactly one result row and
#' every column keeps the same type across rows:
#' - scalar fields are converted to the type declared in the schema
#'   (`type_integer()` -> integer, `type_number()` -> double,
#'   `type_boolean()` -> logical, `type_string()` / `type_enum()` -> character);
#' - missing fields (failed call, or an optional field the model left out)
#'   become `NA` of the declared type;
#' - array and object fields are stored as a JSON string, e.g. `["a","b"]`.
#'
#' A value that cannot be converted to its declared type (e.g. `"seven"` for
#' an integer field) is stored as `NA`, and a description of the problem is
#' attached as the `"problems"` attribute so the caller can record it in
#' `failure_reason`.
#'
#' @param parsed A list of parsed response fields, or `NULL` on failure.
#' @param response_schema An ellmer `type_object` defining the expected
#'   response structure.
#'
#' @return A one-row data frame with columns matching the schema fields.
#'
#' @noRd
._extract_schema_fields <- function(parsed, response_schema = NULL) {
  if (is.data.frame(parsed)) {
    if (nrow(parsed) > 1) {
      warning("LLM output consists of more than one row in a data frame - only the first row is used")
    }
    parsed <- if (nrow(parsed) == 0) NULL else as.list(parsed[1, , drop = FALSE])
  }

  # Without a schema there is nothing to align to; keep whatever came back.
  if (is.null(response_schema)) {
    if (is.null(parsed)) return(data.frame())
    if (!is.list(parsed)) {
      return(data.frame(response = as.character(parsed), stringsAsFactors = FALSE))
    }
    fields <- lapply(parsed, function(v) ._field_to_scalar(v, NULL)$value)
    return(as.data.frame(fields, stringsAsFactors = FALSE))
  }

  props <- response_schema@properties
  values <- vector("list", length(props))
  names(values) <- names(props)
  problems <- character(0)

  for (field in names(props)) {
    raw <- if (is.list(parsed)) parsed[[field]] else NULL
    converted <- ._field_to_scalar(raw, props[[field]])
    values[[field]] <- converted$value
    if (!is.null(converted$problem)) {
      problems <- c(problems, sprintf("Field '%s': %s", field, converted$problem))
    }
  }

  out <- as.data.frame(values, stringsAsFactors = FALSE, optional = TRUE)
  names(out) <- names(props)
  if (length(problems) > 0) attr(out, "problems") <- problems
  out
}

#' Convert one parsed response field to a length-one value
#'
#' @param value The parsed value for the field (may be `NULL`).
#' @param type The ellmer type declared for the field, or `NULL` if unknown.
#'
#' @return A list with `value` (length-one atomic vector) and `problem`
#'   (`NULL`, or a character description of a failed conversion).
#'
#' @noRd
._field_to_scalar <- function(value, type) {
  target <- ._schema_r_type(type)

  # Arrays and nested objects: keep the full content as JSON text.
  if (target == "json" ||
      (is.null(type) && (is.list(value) || length(value) > 1))) {
    if (is.null(value)) return(list(value = NA_character_, problem = NULL))
    json <- as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null",
                                          na = "null", digits = NA))
    return(list(value = json, problem = NULL))
  }

  na_value <- switch(target,
                     integer = NA_integer_, double = NA_real_,
                     logical = NA, NA_character_)
  if (is.null(value) || length(value) == 0) {
    return(list(value = na_value, problem = NULL))
  }
  # A one-element list (e.g. list(5)) holds a single value
  if (is.list(value) && length(value) == 1 && is.atomic(value[[1]])) {
    value <- value[[1]]
  }
  if (is.list(value) || length(value) > 1) {
    return(list(value = na_value,
                problem = sprintf("expected a single value, got %d values", length(value))))
  }
  if (is.na(value)) {
    return(list(value = na_value, problem = NULL))
  }

  invalid <- function(what) {
    list(value = na_value,
         problem = sprintf("could not convert '%s' to %s", as.character(value), what))
  }
  # TRUE/FALSE are not numbers, and only 0/1 count as booleans
  if (target %in% c("integer", "double") && is.logical(value)) return(invalid(target))
  if (target == "logical" && is.numeric(value) && !value %in% c(0, 1)) {
    return(invalid(target))
  }

  converted <- suppressWarnings(switch(target,
    integer   = {
      num <- as.numeric(value)
      if (!is.na(num) && num == round(num) && abs(num) <= .Machine$integer.max) {
        as.integer(num)
      } else {
        NA_integer_
      }
    },
    double    = as.numeric(value),
    logical   = as.logical(value),
    character = as.character(value),
    value
  ))
  if (is.na(converted)) return(invalid(target))

  if (inherits(type, "ellmer::TypeEnum") && !converted %in% type@values) {
    return(list(value = na_value,
                problem = sprintf("'%s' is not one of the allowed values (%s)",
                                  converted, paste(type@values, collapse = ", "))))
  }
  list(value = converted, problem = NULL)
}

#' Map an ellmer type to the R type used for its result column
#'
#' @param type An ellmer type (S7 object) or `NULL`.
#'
#' @return One of `"integer"`, `"double"`, `"logical"`, `"character"`,
#'   `"json"` (arrays and objects), or `"unknown"`.
#'
#' @noRd
._schema_r_type <- function(type) {
  if (is.null(type)) return("unknown")
  if (inherits(type, "ellmer::TypeBasic")) {
    return(switch(type@type,
                  integer = "integer", number = "double",
                  boolean = "logical", string = "character",
                  "unknown"))
  }
  if (inherits(type, "ellmer::TypeEnum")) return("character")
  if (inherits(type, "ellmer::TypeArray") ||
      inherits(type, "ellmer::TypeObject")) return("json")
  "unknown"
}

#' Extract a JSON-serializable description of an ellmer type_object
#'
#' @param schema An ellmer `type_object` (S7 object).
#'
#' @return A named list with `fields` (named list of field names, types,
#'   descriptions) and `required` / `additional_properties` flags.
#'
#' @noRd
._describe_response_schema <- function(schema) {
  if (is.null(schema)) {
    return(NULL)
  }

  # Missing `required` / `additional_properties` properties (deprecated
  # arguments of ellmer::type_object()) are described with ellmer's
  # defaults, TRUE and FALSE.
  list(
    fields = lapply(schema@properties, ._describe_type),
    required = tryCatch(schema@required, error = function(e) TRUE),
    additional_properties = tryCatch(schema@additional_properties,
                                     error = function(e) FALSE)
  )
}

#' Describe a single ellmer type as a plain list
#'
#' Basic types are described by their `type` string. Enums also list their
#' allowed values, arrays describe their element type, and objects describe
#' their fields, so that any change to the schema changes the description
#' (and therefore the checkpoint hash).
#'
#' @param type An ellmer type (S7 object).
#'
#' @return A named list.
#'
#' @noRd
._describe_type <- function(type) {
  # A missing `required` property is described as TRUE
  base <- list(description = type@description,
               required = tryCatch(type@required, error = function(e) TRUE))

  if (inherits(type, "ellmer::TypeBasic")) {
    c(list(type = type@type), base)
  } else if (inherits(type, "ellmer::TypeEnum")) {
    c(list(type = "enum", values = type@values), base)
  } else if (inherits(type, "ellmer::TypeArray")) {
    c(list(type = "array", items = ._describe_type(type@items)), base)
  } else if (inherits(type, "ellmer::TypeObject")) {
    c(list(type = "object",
           fields = lapply(type@properties, ._describe_type)), base)
  } else {
    c(list(type = class(type)[1]), base)
  }
}
