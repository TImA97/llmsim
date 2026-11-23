# Factor names must not collide with any built-in grid or result column:
# a collision would make expand.grid()/bind_rows() silently overwrite or
# rename managed columns (e.g. a factor named `item_id` destroys the
# integer item index column, `condition_id` disappears, and `iteration` /
# `seed` / `number_of_retries` get dplyr `...N` suffixes). `._result_meta_cols`
# is defined in simulation_result.R and lists all managed result columns.
._reserved_keys <- unique(c("item", "simulation_id", "condition_id",
                            # columns added by expand_design() and join_criterion()
                            "item_text", "filled_prompt",
                            ._result_meta_cols))

#' Check for reserved-key clashes in factor names
#'
#' Rejects factor names that collide with any built-in condition-grid or
#' result column (`item`, `condition_id`, `simulation_id`, and every
#' column in `._result_meta_cols`).
#'
#' @param factors A named list of factor vectors.
#'
#' @return `invisible(NULL)` on success; raises an error on clash.
#'
#' @noRd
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
#' @noRd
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

#' Resolve the ellmer parameters that apply to one model
#'
#' Global entries apply to every model; a per-model entry adds to them and
#' overrides global values of the same name.
#'
#' @param ellmer_params A list (or `NULL`), see [llm_simulation()].
#' @param model Character scalar model name.
#'
#' @return A named list of parameters, or `NULL` if none apply.
#'
#' @noRd
._model_params <- function(ellmer_params, model) {
  if (is.null(ellmer_params) || length(ellmer_params) == 0) return(NULL)
  is_entry <- vapply(ellmer_params, is.list, logical(1))
  params <- ellmer_params[!is_entry]
  if (model %in% names(ellmer_params)[is_entry]) {
    params <- utils::modifyList(params, ellmer_params[[model]])
  }
  if (length(params) == 0) NULL else params
}

#' Validate ellmer_params
#'
#' Checks that every entry is named, that per-model entries name models of
#' the design, and that parameter names are known to `ellmer::params()`.
#' Names within two edits of a known parameter (likely typos such as
#' `tempreature`) are an error; other unknown names are allowed, since
#' ellmer passes them to the provider as extra request fields, but are
#' reported in a message.
#'
#' @param ellmer_params A list (or `NULL`).
#' @param models Character vector of model names in the design.
#'
#' @return `invisible(NULL)`; raises an error on invalid input.
#'
#' @noRd
._validate_ellmer_params <- function(ellmer_params, models) {
  if (is.null(ellmer_params)) return(invisible(NULL))
  if (!is.list(ellmer_params)) {
    stop("ellmer_params must be NULL or a named list.", call. = FALSE)
  }
  if (length(ellmer_params) == 0) return(invisible(NULL))

  check_named <- function(x, what) {
    if (is.null(names(x)) || any(!nzchar(names(x)))) {
      stop(what, " must be a named list, e.g. list(temperature = 0.7).",
           call. = FALSE)
    }
  }
  check_named(ellmer_params, "ellmer_params")

  is_entry <- vapply(ellmer_params, is.list, logical(1))
  unknown_models <- setdiff(names(ellmer_params)[is_entry], models)
  if (length(unknown_models) > 0) {
    stop("ellmer_params contains unknown model name(s): ",
         paste(unknown_models, collapse = ", "),
         ". Per-model entries must be named exactly like the models in the design (",
         paste(models, collapse = ", "), ").", call. = FALSE)
  }

  param_sets <- c(list(global = ellmer_params[!is_entry]), ellmer_params[is_entry])
  known <- setdiff(names(formals(ellmer::params)), "...")
  extra <- character(0)
  for (i in seq_along(param_sets)) {
    set <- param_sets[[i]]
    if (length(set) == 0) next
    context <- if (i == 1) "ellmer_params" else
      paste0("ellmer_params$`", names(param_sets)[i], "`")
    check_named(set, context)
    if (i > 1 && any(vapply(set, is.list, logical(1)))) {
      stop(context, " must contain parameter values, not further lists.",
           call. = FALSE)
    }
    for (nm in setdiff(names(set), known)) {
      dists <- utils::adist(nm, known)
      if (min(dists) <= 2) {
        # Could be a typo, but some providers have such parameters (e.g.
        # OpenRouter's top_a), so this only warns.
        warning(context, " contains '", nm, "', which is not an ellmer parameter ",
                "and is sent to the provider as is. Did you mean '",
                known[which.min(dists)], "'?", call. = FALSE)
      } else {
        extra <- c(extra, nm)
      }
    }
    ._check_temperature_range(set, context)
  }
  if (length(extra) > 0) {
    message("ellmer_params: '", paste(unique(extra), collapse = "', '"),
            "' is not a standard ellmer parameter and is sent to the provider ",
            "as an extra request field.")
  }

  has_seed <- any(vapply(param_sets, function(set) "seed" %in% names(set), logical(1)))
  if (has_seed) {
    message("Note: ellmer_params contains 'seed' which will be ",
            "overridden by per-call seed generation.")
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
#' @noRd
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
  if (!is.numeric(temp) || anyNA(temp)) {
    stop("temperature in ", context, " must be a number; got: ",
         paste(temp, collapse = ", "), ".", call. = FALSE)
  }
  if (any(temp < 0) || any(temp > 2)) {
    warning("temperature in ", context, " should be in [0, 2]; got: ",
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
#' @noRd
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
  checkmate::assertList(factors, min.len = 0, names = "unique")
  checkmate::assertCharacter(models, min.len = 1, any.missing = FALSE)
  checkmate::assertCharacter(provider, len = 1, any.missing = FALSE)
  if (!is.null(host_url)) {
    checkmate::assertCharacter(host_url, min.len = 1, any.missing = FALSE)
    # More than one URL must be named by model, so each URL has a clear target.
    if (is.null(names(host_url))) {
      if (length(host_url) > 1) {
        stop("host_url must be a single URL, or a vector of URLs named by ",
             "model (e.g. c(\"llama3.1:8b\" = \"http://server:11434\")).",
             call. = FALSE)
      }
    } else {
      checkmate::assertNames(names(host_url), type = "unique",
                             .var.name = "names(host_url)")
      unknown <- setdiff(names(host_url), models)
      if (length(unknown) > 0) {
        stop("host_url contains unknown model name(s): ",
             paste(unknown, collapse = ", "),
             ". Names must match the models in the design.", call. = FALSE)
      }
    }
  }
  checkmate::assertCharacter(system_prompt, min.len = 1, any.missing = FALSE)
  checkmate::assertInt(iterations, lower = 1)
  checkmate::assertNumeric(delay, len = 1, lower = 0, any.missing = FALSE)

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

  # seeds: NULL or whole numbers (providers reject fractional seeds)
  if (!is.null(seeds)) {
    checkmate::assertIntegerish(seeds, any.missing = FALSE, .var.name = "seeds")
  }

  # Reserved-key clash detection
  ._check_reserved_keys(factors)

  # Placeholder coverage
  ._check_placeholders(template, factors)

  ._validate_ellmer_params(ellmer_params, models)

  invisible(NULL)
}


#' Check that columns named in an argument exist
#'
#' One error for all functions that take column names (`group_by`,
#' `llm_col`, `criterion_col`, ...): it names the argument, the missing
#' columns and the columns that are available, so a typo is easy to spot.
#'
#' @param cols Column names given by the user.
#' @param data The data frame that should contain them.
#' @param arg Name of the argument, for the message, e.g. `"group_by"`.
#' @param where What `data` is, for the message. Default `"the result data"`.
#' @param hint Optional sentence added at the end of the message.
#'
#' @return `invisible(NULL)`; an error if a column is missing.
#'
#' @noRd
._check_columns <- function(cols, data, arg, where = "the result data", hint = NULL) {
  missing <- setdiff(cols, names(data))
  if (length(missing) == 0) return(invisible(NULL))
  stop(arg, ": ", if (length(missing) == 1) "column " else "columns ",
       paste0("'", missing, "'", collapse = ", "), " not found in ", where,
       ". Available columns: ", paste(names(data), collapse = ", "), ".",
       if (!is.null(hint)) paste0(" ", hint),
       call. = FALSE)
}


#' Check a ci_level argument
#'
#' A confidence level must be a single number strictly between 0 and 1: 0
#' would give an interval of width zero, 1 an interval over all values.
#'
#' @param ci_level The value given.
#'
#' @return `invisible(NULL)`; an error otherwise.
#'
#' @noRd
._check_ci_level <- function(ci_level) {
  checkmate::assertNumber(ci_level, finite = TRUE)
  if (ci_level <= 0 || ci_level >= 1) {
    stop("ci_level must be strictly between 0 and 1, e.g. 0.95.", call. = FALSE)
  }
  invisible(NULL)
}
