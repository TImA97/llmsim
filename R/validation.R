# Factor names must not collide with any built-in grid or result column:
# a collision would make expand.grid()/bind_rows() silently overwrite or
# rename managed columns (e.g. a factor named `item_id` destroys the
# integer item index column, `condition_id` disappears, and `iteration` /
# `seed` / `number_of_retries` get dplyr `...N` suffixes). `._result_meta_cols`
# is defined in simulation_result.R and lists all managed result columns.
._reserved_keys <- unique(c("item", "simulation_id", "condition_id",
                            ._result_meta_cols))

#' Check for reserved-key clashes in factor names
#'
#' Rejects factor names that collide with any built-in condition-grid or
#' result column (`item`, `condition_id`, `simulation_id`, and every
#' column in [._result_meta_cols]).
#'
#' @param factors A named list of factor vectors.
#'
#' @return `invisible(NULL)` on success; raises an error on clash.
#'
#' @keywords internal
._check_reserved_keys <- function(factors) {
  clashes <- intersect(names(factors), ._reserved_keys)
  if (length(clashes) > 0) {
    stop("Factor name(s) ", paste(clashes, collapse = ", "),
         " conflict with reserved (built-in) column name(s). ",
         "Factor names cannot be: ",
         paste(._reserved_keys, collapse = ", "), ".", call. = FALSE)
  }
  invisible(NULL)
}

#' Check that all prompt placeholders are covered by factors or built-in keys
#'
#' @param template A resolved prompt template string.
#' @param factors A named list of factor vectors.
#'
#' @return `invisible(NULL)` on success; raises an error on unknown placeholders.
#'
#' @keywords internal
._check_placeholders <- function(template, factors) {
  placeholders <- ._extract_placeholders(template)

  # Braces containing only whitespace (e.g. "{{ }}") are not valid.
  if (any(!nzchar(placeholders))) {
    stop("Prompt contains an empty placeholder (e.g. '{{ }}'). ",
         "Every {{...}} marker needs a placeholder name.", call. = FALSE)
  }

  fillable_keys <- c("item", "model", "system_prompt")
  unknown <- setdiff(placeholders, c(fillable_keys, names(factors)))

  # Reserved but not fillable (e.g. temperature): give a targeted error
  # instead of the generic "not defined in factors" message.
  reserved_unknown <- intersect(unknown, setdiff(._reserved_keys, fillable_keys))
  if (length(reserved_unknown) > 0) {
    stop("Prompt placeholder(s) ", paste(reserved_unknown, collapse = ", "),
         " use reserved names. These are result columns managed by the ",
         "simulation and cannot be filled from factors.", call. = FALSE)
  }
  unknown <- setdiff(unknown, reserved_unknown)
  if (length(unknown) > 0) {
    stop("Prompt contains placeholders not defined in factors: ",
         paste(unknown, collapse = ", "), call. = FALSE)
  }
  invisible(NULL)
}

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

#' Validate temperature value(s) in ellmer_params
#'
#' `temperature` is accepted in `ellmer_params` (globally or per model);
#' it must be a single numeric value in `[0, 2]`. A vector of length > 1
#' is an error, since it would recycle into the result row and corrupt the
#' data. A scalar outside this range only triggers a warning — the value is
#' passed through to the backend, which may clamp or reject it.
#'
#' @param ellmer_params A list (or `NULL`) of ellmer parameters.
#'
#' @return `invisible(NULL)`; errors if a temperature is a vector of
#'   length > 1, warns if a scalar temperature is outside `[0, 2]`.
#'
#' @keywords internal
._validate_ellmer_params_temperature <- function(ellmer_params) {
  if (is.null(ellmer_params) || !is.list(ellmer_params)) {
    return(invisible(NULL))
  }
  if (._is_per_model_params(ellmer_params)) {
    for (pl in ellmer_params) {
      ._check_temperature_range(pl, "ellmer_params (per-model)")
    }
  } else {
    ._check_temperature_range(ellmer_params, "ellmer_params")
  }
  invisible(NULL)
}

#' Validate that a temperature parameter, if present, is a scalar in `[0, 2]`
#'
#' `temperature` must be a single value: a vector recycles into the result
#' row and silently duplicates columns, so a vector of length > 1 errors.
#' The range `[0, 2]` covers most backends, but some accept a wider range,
#' so an out-of-range scalar warns instead of erroring.
#'
#' @param params A named list of ellmer parameters.
#' @param context A character scalar describing where the params came from
#'   (used in the warning message).
#'
#' @return `invisible(NULL)`; warns if a temperature value is outside `[0, 2]`.
#'
#' @keywords internal
._check_temperature_range <- function(params, context) {
  if (is.null(params) || !is.list(params) || !("temperature" %in% names(params))) {
    return(invisible(NULL))
  }
  temp <- params[["temperature"]]
  # temperature must be a scalar: a vector recycles into the result row and
  # silently duplicates/corrupts columns, so reject it outright.
  if (length(temp) > 1) {
    stop("temperature in ", context, " must be a single numeric value; got a ",
         length(temp), "-element vector (", paste(temp, collapse = ", "), "). ",
         "Supply one temperature per call, or set per-model temperatures ",
         "via per-model ellmer_params.",
         call. = FALSE)
  }
  if (!is.numeric(temp) || any(is.na(temp)) || any(temp < 0) || any(temp > 2)) {
    warning("temperature in ", context, " should be numeric and in [0, 2]; got: ",
            paste(temp, collapse = ", "),
            ". This value may be clamped or rejected by the backend.",
            call. = FALSE)
  }
  invisible(NULL)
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
#'   iterations,response_schema,seeds,ellmer_params See [llm_simulation()].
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
                                         iterations,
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
  if (!is.null(host_url)) {
    checkmate::assertCharacter(host_url, len = 1, any.missing = FALSE)
  }
  checkmate::assertCharacter(system_prompt, min.len = 1, any.missing = FALSE)
  checkmate::assertInt(iterations, lower = 1)
  checkmate::assertNumeric(delay, len = 1, lower = 0, any.missing = FALSE)

  # response_schema: NULL or ellmer type_object
  if (!is.null(response_schema) && !inherits(response_schema, "ellmer::TypeObject")) {
    stop("response_schema must be NULL or an ellmer type_object.", call. = FALSE)
  }

  # seeds: NULL or numeric vector
  if (!is.null(seeds)) {
    checkmate::assertNumeric(seeds, any.missing = FALSE)
  }

  # Reserved-key clash detection
  ._check_reserved_keys(factors)

  # Placeholder coverage
  ._check_placeholders(template, factors)

  # Validate ellmer_params
  if (!is.null(ellmer_params)) {
    if (!is.list(ellmer_params)) {
      stop("ellmer_params must be NULL, a named list, or an unnamed list.", call. = FALSE)
    }
    if (length(ellmer_params) > 0) {
      is_per_model <- ._is_per_model_params(ellmer_params)
      if (is_per_model) {
        unknown <- setdiff(names(ellmer_params), models)
        if (length(unknown) > 0) {
          stop("ellmer_params contains unknown model name(s): ",
               paste(unknown, collapse = ", "), call. = FALSE)
        }
      }
      # temperature is accepted (globally or per model); out-of-range values only warn
      ._validate_ellmer_params_temperature(ellmer_params)

      # seed is always overridden by per-call seed generation -- warn
      has_seed <- "seed" %in% names(ellmer_params)
      if (is_per_model) {
        has_seed <- has_seed || any(vapply(
          ellmer_params, function(pl) "seed" %in% names(pl),
          logical(1)
        ))
      }
      if (has_seed) {
        message("Note: ellmer_params contains 'seed' which will be ",
                "overridden by per-call seed generation.")
      }
    }
  }

  invisible(NULL)
}

